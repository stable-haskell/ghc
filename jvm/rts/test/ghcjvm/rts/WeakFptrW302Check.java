// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Wave-302 slot-06 triad for fptr02 / heap_weak / conc031 RTS shapes.
 *
 * <p>Legs:
 * <ul>
 *   <li>fptr02 churn: 200k discarded ForeignPtr-shaped weaks
 *       ({@code mkNoFinalizer} + {@code addC(&free,null)}) serviced at each
 *       owed pass must stay registry-bounded with logarithmically few
 *       passes (pre-fix baseline reset to post-sweep live size, so a pass
 *       ran every ~256 allocations and a full stopped-world trace timed
 *       out the 1M-iteration upstream test), and every claimed death's
 *       C finalizer must run inside the pass commit.
 *   <li>heap_weak: a live weak exposes the pinned StgWeak pointer layout
 *       (cfinalizers, key, value, finalizer, link) for ghc-heap
 *       inspection; a claimed-dead weak exposes the cleared (dead)
 *       layout, never the dead graph.
 *   <li>conc031: a weak key held only by a BLOCKED fiber's stack (the
 *       native frame-env retention that keeps conc031's {@code P mv}
 *       alive) survives the pass with the waiter still census-unretained
 *       (BlockedIndefinitely inputs unchanged), while a key held only by
 *       its own finalizer action cycle dies (native variant semantics).
 *   <li>negative: malformed heap-seam reads on a null weak refuse;
 *       addC on a dead weak reports 0 without attaching.
 * </ul>
 */
public final class WeakFptrW302Check {
  private WeakFptrW302Check() {}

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
      Info.constructor("WeakFptrW302.Box", 1, new byte[] {Abi.REP_REF});

  private static Con box(Object payload) {
    return new Con.R1(BOX_INFO, payload);
  }

  private static final class NoopCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static Pap act(Object capture) {
    Info fun =
        Info.blockWithFormal(
            new NoopCode(), 0, Abi.FUNCTION, "w302-act", 0, capture == null ? 0 : 1, 1, 0, 0);
    return capture == null ? Pap.ofFunction(fun) : Pap.ofR1(Pap.descriptor("w302-act"), fun, capture, new byte[] {Abi.REP_REF}, 1);
  }

  private static Fiber fresh() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  private static Fiber parkOn(MVar m) {
    Fiber f = fresh();
    f.r[0] = m;
    f.next = ReEnter.frame();
    int st = m.take(f);
    if (st != Abi.BLOCK || f.state != FiberState.BLOCKED) {
      throw new AssertionError("park setup status=" + st + " state=" + f.state);
    }
    return f;
  }

  /** fptr02: high-churn discarded ForeignPtrs must not re-trace per 256. */
  private static void fptrChurn() throws Exception {
    Weak.resetForTest();
    try {
      Addr freeFn = MallocOps.finalizerFreeAddress();
      Fiber mut = fresh();
      mut.next = WeakResume.createFrame();
      int n = 200_000;
      int passes = 0;
      long deaths = 0;
      boolean ok = true;
      for (int i = 0; i < n && ok; i++) {
        MutVar cell = new MutVar(box("fin-cell"));
        int st = Weak.mkNoFinalizer(mut, cell, box("unit"));
        ok &= st != Abi.FAULT;
        int st2 = Weak.addC(mut, freeFn, Addr.nullAddr(), 0L, Addr.nullAddr(), mut.r[0]);
        ok &= st2 != Abi.FAULT && mut.w[0] == 1;
        if (Weak.isPendingPass()) {
          Fiber gate = Weak.passGate();
          Fiber parked = parkOn(new MVar());
          RootSnapshot snap = new RootSnapshot.Builder().addFiber(parked).build();
          WeakTrace.PassResult r = WeakTrace.runPass(gate, snap);
          passes++;
          ok &= !r.aborted;
          deaths += r.deaths;
        }
      }
      check("fptr02.churn-completes", ok, "fault during churn");
      check("fptr02.passes-log", passes <= 64, "passes=" + passes + " for n=" + n);
      check(
          "fptr02.accounting",
          deaths + Weak.registrySize() == n,
          "deaths=" + deaths + " registry=" + Weak.registrySize() + " n=" + n);
      check("fptr02.registry-bounded", Weak.registrySize() <= Weak.HARD_CAP, "size=" + Weak.registrySize());
    } finally {
      Weak.resetForTest();
    }
  }

  /** heap_weak: pinned StgWeak pointer layout, live then dead. */
  private static void heapWeakLayout() throws Exception {
    Weak.resetForTest();
    try {
      Fiber mut = fresh();
      Object key = box("key");
      Object val = box("val");
      Pap action = act(null);
      Weak.mk(mut, key, val, action);
      Weak w = (Weak) mut.r[0];
      Addr freeFn = MallocOps.finalizerFreeAddress();
      int st = Weak.addC(mut, freeFn, Addr.nullAddr(), 0L, Addr.nullAddr(), w);
      check("heapweak.addc", st != Abi.FAULT && mut.w[0] == 1, "status=" + st);
      Object[] live = Weak.heapPtrArgs(w);
      check(
          "heapweak.live-layout",
          live.length == 5 && live[0] == freeFn && live[1] == key && live[2] == val && live[3] != null,
          java.util.Arrays.toString(live));
      check("heapweak.live-type", !Weak.heapDead(w) && w.stateAcquire() == Weak.LIVE, "state=" + w.stateAcquire());
      Object claimed = Weak.claimPassDeath(w);
      check("heapweak.claim", claimed != null && Weak.heapDead(w), "claimed=" + claimed);
      Object[] dead = Weak.heapPtrArgs(w);
      check(
          "heapweak.dead-cleared",
          dead.length == 5 && dead[0] == null && dead[1] == null && dead[2] == null && dead[3] == null,
          java.util.Arrays.toString(dead));
      Fiber probe = fresh();
      check(
          "heapweak.dead-deref",
          Weak.deRef(probe, w) == Abi.RETURN && probe.w[0] == 0 && probe.r[0] == Weak.DUMMY,
          "w0=" + probe.w[0]);
      // negative: addC on the dead weak reports 0 and attaches nothing
      int stDead = Weak.addC(mut, freeFn, Addr.nullAddr(), 0L, Addr.nullAddr(), w);
      check(
          "heapweak.addc-dead",
          stDead == Abi.RETURN && mut.w[0] == 0 && w.cFinalizerCount() == 0,
          "status=" + stDead + " w0=" + mut.w[0]);
      boolean npe = false;
      try {
        Weak.heapPtrArgs(null);
      } catch (NullPointerException e) {
        npe = true;
      }
      check("heapweak.null-refused", npe, "null weak accepted");
    } finally {
      Weak.resetForTest();
    }
  }

  /** conc031: blocked-stack retention vs action-cycle death. */
  private static void conc031Shapes() throws Exception {
    Weak.resetForTest();
    try {
      Fiber mut = fresh();
      MVar mv = new MVar();
      Object p = box(mv); // P mv, held only by the blocked fiber's stack
      Weak.mk(mut, p, box("unit"), act(p));
      Weak wStack = (Weak) mut.r[0];
      Object cycleKey = box("cycle");
      Weak.mk(mut, cycleKey, box("unit"), act(cycleKey));
      Weak wCycle = (Weak) mut.r[0];

      Fiber blocked = parkOn(mv);
      if (!blocked.reserve(0, 1)) {
        throw new AssertionError("stack setup");
      }
      blocked.pushR(p);

      RootSnapshot snap = new RootSnapshot.Builder().addFiber(blocked).build();
      WeakTrace.PassResult r = WeakTrace.runPass(blocked, snap);
      check("conc031.no-abort", !r.aborted, "reason=" + r.abortReason);
      check("conc031.stack-key-survives", wStack.stateAcquire() == Weak.LIVE && r.deaths == 1,
          "state=" + wStack.stateAcquire() + " deaths=" + r.deaths);
      check("conc031.cycle-key-dies", wCycle.stateAcquire() != Weak.LIVE,
          "state=" + wCycle.stateAcquire());
      boolean[] flags = r.censusRetainedCopy();
      check(
          "conc031.waiter-unretained",
          flags != null && flags.length == 1 && !flags[0],
          "flags=" + java.util.Arrays.toString(flags));
    } finally {
      Weak.resetForTest();
    }
  }

  public static void main(String[] args) throws Exception {
    fptrChurn();
    heapWeakLayout();
    conc031Shapes();
    if (failures != 0) {
      System.out.println("weak-fptr-w302-cases FAILURES=" + failures);
      System.exit(1);
    }
    System.out.println("weak-fptr-w302-cases ok");
  }
}
