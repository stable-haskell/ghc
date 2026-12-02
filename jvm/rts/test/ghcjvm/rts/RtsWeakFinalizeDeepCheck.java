// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.List;

/**
 * Deep finalize-drain triad for the Goal 0005 lane audit (INV-QUAL-007).
 *
 * <p>Covers the invalid-finalizer fail-closed drain (regression), ordered
 * multi-weak delivery with newest-first C backing (positive), and the
 * refusal gates around the drain (negative). Complements {@link
 * RtsWeakFinalizerLitmusCheck} (reachability shapes) by pinning the commit
 * phase: batch pre-validation, claim-once delivery, holder clearing, and
 * stable-pointer root retention.
 *
 * <p>Note [Weak Finalize Drain Shapes]
 * <p>Every leg below freezes one explicit root set through {@link
 * RootSnapshot.Builder} and runs {@link WeakTrace#runPass} from a BLOCKED
 * parked fiber at a semantic safe point. No {@code java.lang.ref} mechanism
 * is consulted anywhere (INV-HEAP-003): liveness is decided only by the RTS
 * semantic pass, and the Weak registry itself is NON-semantic administrative
 * storage (INV-HEAP-002). A C finalizer admitted at attach time under {@code
 * ghcjvm.allowUserFfi} can fail validation at pass time after a flag drift;
 * the pass must abort fail-closed (zero deaths, weak stays LIVE, bookkeeping
 * runs) instead of throwing past {@code notePass}, keeping the owed-pass
 * bookkeeping and the hard-cap arm consistent.
 */
public final class RtsWeakFinalizeDeepCheck {
  private static int failures;

  private RtsWeakFinalizeDeepCheck() {}

  private static void check(String leg, boolean cond, String detail) {
    if (cond) {
      System.out.println("ok " + leg);
    } else {
      failures++;
      System.out.println("NOT OK " + leg + ": " + detail);
    }
  }

  private static final Info BOX_INFO =
      Info.constructor("WeakFinalizeDeep.Box", 1, new byte[] {Abi.REP_REF});

  private static Con box(Object payload) {
    return new Con.R1(BOX_INFO, payload);
  }

  private static final class FailCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during weak-finalize-deep check");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static final FailCode ACT_BODY = new FailCode();

  private static Pap act() {
    return Pap.ofFunction(
        Info.blockWithFormal(ACT_BODY, 0, Abi.FUNCTION, "weak-deep-act", 0, 0, 1, 0, 0));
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

  // ------------------- Regression: invalid-finalizer drain abort
  //
  // Exercises Weak.validateCFinalizers through the pass batch pre-check,
  // the claim-time validation, and the explicit-path pre-claim staging.

  private static void invalidFinalizerDrainAbort() throws Exception {
    Weak.resetForTest();
    String prev = System.getProperty("ghcjvm.allowUserFfi");
    NativeSegment seg = new NativeSegment(16);
    try {
      System.setProperty("ghcjvm.allowUserFfi", "true");
      Fiber mut = fresh();
      Object k = box("drift-k");
      Object v = box("drift-v");
      Object action = act();
      Weak.mk(mut, k, v, action);
      Weak w = (Weak) mut.r[0];
      Addr fp = seg.addr(0);
      int attached = Weak.addC(mut, fp, Addr.nullAddr(), 1L, Addr.nullAddr(), w);
      check("drain.drift-attached-under-ffi",
          attached == Abi.RETURN && mut.w[0] == 1, "status=" + attached);
      // Drift the admission predicate: the flag-1 NATIVE finalizer was
      // admitted under FFI but no longer validates without it.
      if (prev == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prev);
      }
      // Claim-time validation degrades to a lost claim, never a throw.
      boolean claimNull = false;
      String claimDetail = "";
      try {
        claimNull = Weak.claimPassDeath(w) == null;
      } catch (Throwable t) {
        claimDetail = String.valueOf(t);
      }
      check("drain.invalid-claim-returns-null",
          claimNull && w.stateAcquire() == Weak.LIVE,
          "claim threw or claimed: " + claimDetail);
      // The explicit path keeps its pre-claim throw with the weak left LIVE.
      boolean threw = false;
      try {
        Weak.finalizeExplicit(fresh(), w);
      } catch (IllegalStateException e) {
        threw = e.getMessage() != null && e.getMessage().contains("REFUSED");
      }
      check("drain.drifted-explicit-finalize-refuses-live",
          threw && w.stateAcquire() == Weak.LIVE && w.action() == action,
          "threw=" + threw + " state=" + w.stateAcquire());
      // The pass path converts the same refusal into a fail-closed abort.
      MVar gate = new MVar();
      Fiber parked = parkOn(gate);
      RootSnapshot snap = new RootSnapshot.Builder().addFiber(parked).build();
      WeakTrace.PassResult r = null;
      boolean escaped = false;
      String escapeDetail = "";
      try {
        r = WeakTrace.runPass(parked, snap);
      } catch (Throwable t) {
        escaped = true;
        escapeDetail = String.valueOf(t);
      }
      check("drain.invalid-finalizer-aborts-pass",
          !escaped && r != null && r.aborted && r.deaths == 0
              && r.abortReason != null && r.abortReason.contains("REFUSED"),
          "escaped=" + escaped + " detail=" + escapeDetail);
      check("drain.weak-stays-live-after-abort",
          w.key() == k && w.value() == v && w.action() == action,
          "triple=" + w.key() + "," + w.value());
      Fiber probe = fresh();
      check("drain.live-deref-after-abort",
          Weak.deRef(probe, w) == Abi.RETURN && probe.w[0] == 1 && probe.r[0] == v,
          "w0=" + probe.w[0]);
      check("drain.bookkeeping-consistent-after-abort",
          Weak.lastPassFailed() && !Weak.isPendingPass() && Weak.registrySize() == 1,
          "failed=" + Weak.lastPassFailed() + " pending=" + Weak.isPendingPass()
              + " size=" + Weak.registrySize());
      // A retry aborts deterministically: the invalid entry is never
      // committed, however often the coordinator re-runs the owed pass.
      Fiber parked2 = parkOn(gate);
      RootSnapshot snap2 = new RootSnapshot.Builder().addFiber(parked2).build();
      WeakTrace.PassResult retry = null;
      boolean retryEscaped = false;
      try {
        retry = WeakTrace.runPass(parked2, snap2);
      } catch (Throwable t) {
        retryEscaped = true;
      }
      check("drain.retry-aborts-again",
          !retryEscaped && retry != null && retry.aborted && retry.deaths == 0
              && Weak.registrySize() == 1,
          "escaped=" + retryEscaped);
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prev);
      }
      seg.close();
      Weak.resetForTest();
    }
  }

  // ------------------- Positive: ordered delivery and clearing

  private static void orderedDeliveryAndClearing() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);
    Addr rel = LibdwDisabled.poolReleaseAddress();
    Addr free = LibdwDisabled.backtraceFreeAddress();

    Object k1 = box("ok-k1");
    Object v1 = box("ok-v1");
    Object a1 = act();
    Weak.mk(mut, k1, v1, a1);
    Weak w1 = (Weak) mut.r[0];
    Weak.addC(mut, rel, Addr.nullAddr(), 0L, Addr.nullAddr(), w1);
    Weak.addC(mut, free, Addr.nullAddr(), 0L, Addr.nullAddr(), w1);
    check("drain.newest-first-attach-order",
        Weak.peekCFinalizers(w1).size() == 2
            && Weak.peekCFinalizers(w1).get(0).fp == free
            && Weak.peekCFinalizers(w1).get(1).fp == rel,
        "order=" + Weak.peekCFinalizers(w1).size());
    // Takeover: the first take drains, the second observes empty.
    List<Weak.CFinalizer> taken = Weak.takeCFinalizers(w1);
    check("drain.take-empties-once",
        taken.size() == 2 && Weak.takeCFinalizers(w1).isEmpty(),
        "taken=" + taken.size());
    // Re-attach for the pass: newest-first must survive into the record.
    Weak.addC(mut, rel, Addr.nullAddr(), 0L, Addr.nullAddr(), w1);
    Weak.addC(mut, free, Addr.nullAddr(), 0L, Addr.nullAddr(), w1);

    Object k2 = box("ok-k2");
    Object v2 = box("ok-v2");
    Weak.mkNoFinalizer(mut, k2, v2);
    Weak w2 = (Weak) mut.r[0];

    RootSnapshot snap = new RootSnapshot.Builder().addFiber(parked).build();
    WeakTrace.PassResult r = WeakTrace.runPass(parked, snap);
    boolean orderOk = !r.aborted && r.deaths == 2 && r.deathRecords.size() == 2
        && r.deathRecords.get(0).weak == w1 && r.deathRecords.get(1).weak == w2
        && r.deathRecords.get(0).action == a1
        && r.deathRecords.get(0).cFinalizers.size() == 2
        && r.deathRecords.get(0).cFinalizers.get(0).fp == free;
    check("drain.valid-batch-drains-in-order", orderOk,
        "aborted=" + r.aborted + " deaths=" + r.deaths);
    check("drain.no-finalizer-death-empty-backing",
        r.deathRecords.get(1).action == null
            && r.deathRecords.get(1).cFinalizers.isEmpty(),
        "records=" + r.deathRecords.size());
    check("drain.holders-cleared-no-raw-leak",
        w1.key() == null && w1.value() == null && w1.action() == null
            && w2.key() == null && w2.value() == null,
        "w1=" + w1.key());
    check("drain.batch-swept", Weak.registrySize() == 0,
        "size=" + Weak.registrySize());

    // Explicit finalize publishes the action, clears, and sweeps.
    Weak.resetForTest();
    Object ek = box("ex-k");
    Object ev = box("ex-v");
    Object ea = act();
    Weak.mk(mut, ek, ev, ea);
    Weak ew = (Weak) mut.r[0];
    Fiber fin = fresh();
    int st = Weak.finalizeExplicit(fin, ew);
    check("drain.explicit-finalize-publishes-then-sweeps",
        st == Abi.RETURN && fin.w[0] == 1 && fin.r[0] == ea
            && ew.key() == null && ew.value() == null && ew.action() == null
            && Weak.registrySize() == 0,
        "status=" + st + " w0=" + fin.w[0] + " size=" + Weak.registrySize());
    // Action-free explicit finalize reports the miss shape, never a bare null.
    Weak.mkNoFinalizer(mut, box("na-k"), box("na-v"));
    Weak nw = (Weak) mut.r[0];
    Fiber fin2 = fresh();
    int st2 = Weak.finalizeExplicit(fin2, nw);
    check("drain.explicit-no-action-misses",
        st2 == Abi.RETURN && fin2.w[0] == 0 && fin2.r[0] == Weak.DUMMY,
        "status=" + st2 + " w0=" + fin2.w[0]);
    Weak.resetForTest();
  }

  // ------------------- Positive: stable-pointer roots are semantic

  private static void stablePtrRootRetains() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);
    Object k = box("sp-k");
    Object v = box("sp-v");
    Weak.mk(mut, k, v, act());
    Weak w = (Weak) mut.r[0];
    StableTable.StablePtr sp = StableTable.RUNTIME.mkPtr(k);
    try {
      RootSnapshot rooted = new RootSnapshot.Builder()
          .addFiber(parked).stablePtrs(List.of(sp)).build();
      WeakTrace.PassResult live = WeakTrace.runPass(parked, rooted);
      Fiber probe = fresh();
      check("drain.stableptr-key-root-lives",
          !live.aborted && live.deaths == 0
              && Weak.deRef(probe, w) == Abi.RETURN && probe.w[0] == 1,
          "aborted=" + live.aborted + " deaths=" + live.deaths);
      Fiber coldParked = parkOn(gate);
      RootSnapshot cold = new RootSnapshot.Builder().addFiber(coldParked).build();
      WeakTrace.PassResult dead = WeakTrace.runPass(coldParked, cold);
      check("drain.unrooted-key-dies",
          !dead.aborted && dead.deaths == 1 && dead.deathRecords.get(0).key == k,
          "aborted=" + dead.aborted + " deaths=" + dead.deaths);
    } finally {
      StableTable.RUNTIME.free(sp.id);
      Weak.resetForTest();
    }
  }

  // ------------------- Negative: refusal gates around the drain

  private static void refusalGates() {
    Weak.resetForTest();
    Fiber mut = fresh();
    int sizeBefore = Weak.registrySize();
    int badKey = Weak.mk(mut, "not-a-heap-value", box("v"), act());
    check("drain.non-heap-key-refuses",
        badKey == Abi.FAULT && Weak.registrySize() == sizeBefore,
        "status=" + badKey);
    Object dataAction = box("data-is-not-callable");
    int badAction = Weak.mk(mut, box("k"), box("v"), dataAction);
    check("drain.data-action-refuses",
        badAction == Abi.FAULT && Weak.registrySize() == sizeBefore,
        "status=" + badAction);
    int nullLane = Weak.mk(mut, null, box("v"), act());
    check("drain.null-lane-refuses",
        nullLane == Abi.FAULT && Weak.registrySize() == sizeBefore,
        "status=" + nullLane);

    // Double finalization: the second claim loses and reports the miss shape.
    Weak.mk(mut, box("dk"), box("dv"), act());
    Weak w = (Weak) mut.r[0];
    Fiber fin = fresh();
    Weak.finalizeExplicit(fin, w);
    Fiber fin2 = fresh();
    int second = Weak.finalizeExplicit(fin2, w);
    check("drain.double-finalize-second-misses",
        second == Abi.RETURN && fin2.w[0] == 0 && fin2.r[0] == Weak.DUMMY,
        "status=" + second + " w0=" + fin2.w[0]);
    // Dead-weak attach reports zero without touching the registry.
    Fiber att = fresh();
    int addDead = Weak.addC(att, LibdwDisabled.poolReleaseAddress(),
        Addr.nullAddr(), 0L, Addr.nullAddr(), w);
    check("drain.dead-addc-zero",
        addDead == Abi.RETURN && att.w[0] == 0, "status=" + addDead);
    // Post-death dereference is the sentinel, never a bare null or the value.
    Fiber probe = fresh();
    int dst = Weak.deRef(probe, w);
    check("drain.stale-deref-sentinel",
        dst == Abi.RETURN && probe.w[0] == 0 && probe.r[0] == Weak.DUMMY
            && probe.r[0] != null,
        "status=" + dst + " w0=" + probe.w[0]);
    // Non-Weak lanes refuse loudly.
    Fiber misc = fresh();
    check("drain.non-weak-lanes-refuse",
        Weak.deRef(misc, box("x")) == Abi.FAULT
            && Weak.finalizeExplicit(misc, box("x")) == Abi.FAULT
            && Weak.addC(misc, Addr.nullAddr(), Addr.nullAddr(), 0L,
                Addr.nullAddr(), box("x")) == Abi.FAULT,
        "fault=" + misc.faultMessage());
    Weak.resetForTest();
  }

  public static void main(String[] args) throws Exception {
    failures = 0;
    String mode = System.getProperty("ghcjvm.fastRuntime", "unset");
    System.out.println("weak-finalize-deep mode=ghcjvm.fastRuntime:" + mode);
    invalidFinalizerDrainAbort();
    orderedDeliveryAndClearing();
    stablePtrRootRetains();
    refusalGates();
    if (failures != 0) {
      System.out.println("rts-weak-finalize-deep-cases FAILED: " + failures);
      System.exit(1);
    }
    System.out.println("rts-weak-finalize-deep-cases ok");
  }
}
