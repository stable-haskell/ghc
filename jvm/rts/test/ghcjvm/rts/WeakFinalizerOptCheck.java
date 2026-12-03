// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * Lane {@code wt-perf-weak-finalizer-opt-p0} triad: the single-finalizer
 * drain synchronous elision (See Note [ForeignPtr single-finalizer
 * synchronous elision] in {@link ForeignPtrOps}) and the monitor-held claim
 * store (See Note [Weak monitor-held claim store] in {@link Weak}).
 *
 * <p>Complete {@code +} / {@code -} / regression triad over the owned path:
 *
 * <ul>
 *   <li>{@code +}: a single-head drain with a direct-capable head publishes
 *       the canonical unit, runs the head exactly once, leaves the fiber
 *       stack neutral and the registry empty, without arming a pass; the
 *       elision fires deterministically whenever the drain gate is open
 *       (direct {@code $direct} entry answers {@code RETURN} synchronously)
 *       and the resume path answers identically when it is closed; bulk
 *       rounds elide once each with exact LIFO-per-weak order; concurrent
 *       {@code finalizeExplicit} racers agree on exactly one winner;
 *       {@code claimDead} and {@code claimPassDeath} keep their exact
 *       single-winner parity.</li>
 *   <li>{@code -}: a closed drain gate (checking fiber) keeps the pushed
 *       resume (no elision); a lost single-resume environment faults closed;
 *       explicit finalization of a non-{@code Weak} faults; null fibers
 *       throw. Suspended (thunk) heads stay exact either way: synchronous
 *       inline forcing elides, suspending keeps the resume.</li>
 *   <li>regression: the pre-slice tree answers single-head drains only
 *       through {@code DRAIN_SINGLE_RESUME}; this tree keeps that resume
 *       intact (directly driven, it publishes the unit with no elision
 *       counted) while the synchronous shape elides. Old drain labels are
 *       stable.</li>
 * </ul>
 *
 * <p>Run with {@code --enable-native-access=ALL-UNNAMED} like the other RTS
 * checks. Output contract: every line printed by {@link #run} starts with
 * {@code ok } on success; a failure prints {@code FAIL ...} and {@link #run}
 * returns nonzero.
 */
public final class WeakFinalizerOptCheck {
  private WeakFinalizerOptCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " + name : "FAIL " + name + (ok ? "" : ": " + detail)));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  /** Runs every section; returns the failure count. */
  public static int run() {
    FAILURES.clear();
    passed = 0;
    try {
      syncElision();
    } catch (Throwable t) {
      check("wfo-pos-elide-ran", false, t.toString());
    }
    try {
      noElisionShapes();
    } catch (Throwable t) {
      check("wfo-shapes-ran", false, t.toString());
    }
    try {
      claimRaces();
    } catch (Throwable t) {
      check("wfo-claim-ran", false, t.toString());
    }
    try {
      resumeIntact();
    } catch (Throwable t) {
      check("wfo-reg-resume-ran", false, t.toString());
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    System.out.println("wfo-finalize-cases " + passed);
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  // ---------------------------------------------------------- fixtures

  private static final Info PLAIN_INFO =
      Info.constructor("<opt-PlainForeignPtr>", 3, new byte[] {Abi.REP_REF});
  private static final Info MALLOC_INFO =
      Info.constructor("<opt-MallocPtr>", 4, new byte[] {Abi.REP_REF, Abi.REP_REF});
  private static final Info HASK_INFO =
      Info.constructor("<opt-HaskellFinalizers>", 5, new byte[] {Abi.REP_REF});
  private static final Info NOFIN_INFO = Info.constructor("<opt-NoFinalizers>", 6, new byte[0]);
  private static final Info CFIN_INFO =
      Info.constructor("<opt-CFinalizers>", 7, new byte[] {Abi.REP_REF});
  private static final Info CONS_INFO =
      Info.constructor("<opt-:>", 8, new byte[] {Abi.REP_REF, Abi.REP_REF});
  private static final Info FP_INFO =
      Info.constructor("<opt-ForeignPtr>", 9, new byte[] {Abi.REP_REF, Abi.REP_REF});
  private static final Info UNIT_INFO = Info.constructor("<opt-()>", 11, new byte[0]);
  private static final Info NIL_INFO = Info.constructor("<opt-[]>", 12, new byte[0]);

  private static final Con NIL = new Con.C0(NIL_INFO);
  private static final Con NOFIN = new Con.C0(NOFIN_INFO);
  private static final Con UNIT = new Con.C0(UNIT_INFO);

  private static Fiber freshFiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 256, false);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  /** Records entry order, then stages unit. Direct-capable (fires the elision). */
  private static final class LogAction extends Code {
    final List<Integer> log;
    final int id;
    int runs;
    final Info fun =
        Info.blockWithFormal(this, 0, Abi.FUNCTION, "<opt-log-action>", 0, 0, 1, 0, 0);

    LogAction(List<Integer> log, int id) {
      this.log = log;
      this.id = id;
      try {
        fun.attachDirectEntry(MethodHandles.lookup().findVirtual(
            LogAction.class, "b0$direct",
            MethodType.methodType(int.class, Fiber.class)).bindTo(this));
      } catch (ReflectiveOperationException e) {
        throw new AssertionError(e);
      }
    }

    Pap pap() {
      return Pap.ofFunction(fun);
    }

    public int b0$direct(Fiber f) {
      runs++;
      log.add(id);
      f.r[0] = UNIT;
      return Abi.RETURN;
    }

    @Override
    public int runDirect0(int label, Fiber f) {
      return b0$direct(f);
    }

    @Override
    public int run(int label, Fiber f) {
      return b0$direct(f);
    }

    @Override
    public Info info(int label) {
      return label == 0 ? fun : null;
    }
  }

  /** Stages a callable Pap when forced: a deterministically suspended head. */
  private static final class StagePap extends Code {
    final Pap target;
    final Info entry = Info.thunk(this, 0, "<opt-stage>");

    StagePap(Pap target) {
      this.target = target;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = target;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return label == 0 ? entry : null;
    }
  }

  private static int installSingle(Fiber f, Object contents, Object fin) {
    return ForeignPtrOps.addConcFinalizer(
        f, contents, fin, FP_INFO, PLAIN_INFO, MALLOC_INFO, HASK_INFO, NOFIN_INFO,
        CFIN_INFO, CONS_INFO, NIL, UNIT, NOFIN);
  }

  private static int pump(Fiber f, Object action) {
    int st = Apply.applyVoid(f, action);
    if (st == Abi.ENTER || st == Abi.CONTINUE) {
      st = Dispatcher.run(f);
    }
    return st;
  }

  private static Object drainEnvOf(Weak w) {
    Object action = w.action();
    if (!(action instanceof Pap.R2 r2)) {
      throw new IllegalStateException("drain action is not a Pap.R2: " + action);
    }
    return r2.r0;
  }

  private static void fullReset() {
    RtsSwitchPoints.resetForTests();
    Weak.resetForTest();
    ForeignPtrOps.resetCacheForTest();
    ForeignPtrOps.resetSyncElisionsForTest();
  }

  /** Whether this JVM/configuration lets the elision fire (drain gate open). */
  private static boolean elisionArmed() {
    return Apply.drainGateOpen(freshFiber());
  }

  // ---------------------------------------------------------- (+) sync elision

  private static void syncElision() {
    fullReset();
    boolean armed = elisionArmed();
    List<Integer> log = new ArrayList<>();
    LogAction head = new LogAction(log, 1);
    Fiber f = freshFiber();
    MutVar mv = new MutVar(NOFIN);
    check("wfo-pos-elide-install",
        installSingle(f, new Con.R1(PLAIN_INFO, mv), head.pap()) == Abi.RETURN,
        "status");
    Object w = f.r[0];
    check("wfo-pos-elide-weak", w instanceof Weak, "r0=" + w);
    Fiber g = freshFiber();
    check("wfo-pos-elide-finalize",
        Weak.finalizeExplicit(g, w) == Abi.RETURN && g.w[0] == 1L, "status");
    Object drain = g.r[0];
    check("wfo-pos-elide-action", drain instanceof Pap, "r0=" + drain);
    Fiber d = freshFiber();
    int depthBefore = d.stackDepthRefs();
    long elisionsBefore = ForeignPtrOps.syncElisionsForTest();
    int dst = pump(d, drain);
    long elided = ForeignPtrOps.syncElisionsForTest() - elisionsBefore;
    check("wfo-pos-elide-done", dst == Abi.DONE, "status=" + dst);
    check("wfo-pos-elide-unit", d.r[0] == UNIT, "r0=" + d.r[0]);
    check("wfo-pos-elide-once", head.runs == 1 && log.equals(List.of(1)),
        "runs=" + head.runs + " log=" + log);
    check("wfo-pos-elide-neutral", d.stackDepthRefs() == 0 && depthBefore == 1,
        "before=" + depthBefore + " after=" + d.stackDepthRefs());
    check("wfo-pos-elide-clean",
        Weak.registrySize() == 0 && !Weak.isPendingPass(),
        "size=" + Weak.registrySize());
    check("wfo-pos-elide-count", elided == (armed ? 1 : 0),
        "armed=" + armed + " elided=" + elided);

    // Bulk determinism: every round elides exactly when armed, heads run in order.
    fullReset();
    boolean armed2 = elisionArmed();
    List<Integer> blog = new ArrayList<>();
    int n = 200;
    long before = ForeignPtrOps.syncElisionsForTest();
    for (int i = 0; i < n; i++) {
      LogAction a = new LogAction(blog, i);
      Fiber fi = freshFiber();
      int st = installSingle(fi, new Con.R1(PLAIN_INFO, new MutVar(NOFIN)), a.pap());
      if (st != Abi.RETURN) {
        check("wfo-pos-elide-bulk-install-" + i, false, "status=" + st);
        return;
      }
      Object wi = fi.r[0];
      Fiber gi = freshFiber();
      int fst = Weak.finalizeExplicit(gi, wi);
      if (fst != Abi.RETURN || gi.w[0] != 1L) {
        check("wfo-pos-elide-bulk-finalize-" + i, false, "status=" + fst);
        return;
      }
      Fiber di = freshFiber();
      int dsti = pump(di, gi.r[0]);
      if (dsti != Abi.DONE || di.r[0] != UNIT) {
        check("wfo-pos-elide-bulk-drain-" + i, false, "status=" + dsti);
        return;
      }
      if (a.runs != 1) {
        check("wfo-pos-elide-bulk-once-" + i, false, "runs=" + a.runs);
        return;
      }
    }
    long bulkElided = ForeignPtrOps.syncElisionsForTest() - before;
    boolean order = blog.size() == n;
    for (int i = 0; order && i < n; i++) {
      order = blog.get(i) == i;
    }
    check("wfo-pos-elide-bulk-order", order, "log=" + blog.size());
    check("wfo-pos-elide-bulk-clean",
        Weak.registrySize() == 0 && !Weak.isPendingPass(),
        "size=" + Weak.registrySize());
    check("wfo-pos-elide-bulk-count", bulkElided == (armed2 ? n : 0),
        "armed=" + armed2 + " elided=" + bulkElided);
    fullReset();
  }

  // ---------------------------------------------------------- (+/-) shapes

  private static void noElisionShapes() {
    fullReset();
    // Multi-head drains sequence LIFO through the shared loop: never elided.
    List<Integer> log = new ArrayList<>();
    Fiber f = freshFiber();
    MutVar mv = new MutVar(NOFIN);
    Con contents = new Con.R1(PLAIN_INFO, mv);
    check("wfo-pos-multi-install-1",
        installSingle(f, contents, new LogAction(log, 1).pap()) == Abi.RETURN, "status");
    check("wfo-pos-multi-install-2",
        installSingle(f, contents, new LogAction(log, 2).pap()) == Abi.RETURN, "status");
    Object w = f.r[0];
    Fiber g = freshFiber();
    check("wfo-pos-multi-finalize",
        Weak.finalizeExplicit(g, w) == Abi.RETURN && g.w[0] == 1L, "status");
    long before = ForeignPtrOps.syncElisionsForTest();
    Fiber d = freshFiber();
    int dst = pump(d, g.r[0]);
    long elided = ForeignPtrOps.syncElisionsForTest() - before;
    check("wfo-pos-multi-done", dst == Abi.DONE && d.r[0] == UNIT, "status=" + dst);
    check("wfo-pos-multi-lifo", log.equals(List.of(2, 1)), "log=" + log);
    check("wfo-pos-multi-noelide", elided == 0, "elided=" + elided);

    // Suspended (thunk) heads stay exact: a thunk that forces synchronously
    // completes through the same elided publish, one that suspends keeps the
    // pushed resume. Either way the drain answers unit with the head run once.
    fullReset();
    List<Integer> tlog = new ArrayList<>();
    LogAction inner = new LogAction(tlog, 7);
    Thunk suspended = new Thunk(new StagePap(inner.pap()).entry);
    Fiber f2 = freshFiber();
    check("wfo-pos-thunk-install",
        installSingle(f2, new Con.R1(PLAIN_INFO, new MutVar(NOFIN)), suspended)
            == Abi.RETURN,
        "status");
    Object w2 = f2.r[0];
    Fiber g2 = freshFiber();
    check("wfo-pos-thunk-finalize",
        Weak.finalizeExplicit(g2, w2) == Abi.RETURN && g2.w[0] == 1L, "status");
    Fiber d2 = freshFiber();
    int dst2 = pump(d2, g2.r[0]);
    check("wfo-pos-thunk-done", dst2 == Abi.DONE && d2.r[0] == UNIT, "status=" + dst2);
    check("wfo-pos-thunk-once", inner.runs == 1 && tlog.equals(List.of(7)),
        "runs=" + inner.runs + " log=" + tlog);

    // A checking fiber closes the drain gate: the pushed resume serves the
    // drain (never elided) with identical outcomes.
    fullReset();
    List<Integer> glog = new ArrayList<>();
    Fiber fi2 = freshFiber();
    check("wfo-neg-gated-install",
        installSingle(fi2, new Con.R1(PLAIN_INFO, new MutVar(NOFIN)),
            new LogAction(glog, 9).pap())
            == Abi.RETURN,
        "status");
    Object w3 = fi2.r[0];
    Fiber gg = freshFiber();
    check("wfo-neg-gated-finalize",
        Weak.finalizeExplicit(gg, w3) == Abi.RETURN && gg.w[0] == 1L, "status");
    Fiber dg = new Fiber(Abi.DEFAULT_FUEL, 256, true);
    dg.pushInfo(Stop.frame(0, 1));
    long before2 = ForeignPtrOps.syncElisionsForTest();
    int dstg = pump(dg, gg.r[0]);
    long elided2 = ForeignPtrOps.syncElisionsForTest() - before2;
    check("wfo-neg-gated-done", dstg == Abi.DONE && dg.r[0] == UNIT, "status=" + dstg);
    check("wfo-neg-gated-once", glog.equals(List.of(9)), "log=" + glog);
    check("wfo-neg-gated-noelide", elided2 == 0, "elided=" + elided2);
    check("wfo-neg-gated-clean", Weak.registrySize() == 0, "size=" + Weak.registrySize());

    // Lost single-resume environment faults closed (and never counts an elision).
    fullReset();
    List<Integer> llog = new ArrayList<>();
    Fiber fi = freshFiber();
    int sti = installSingle(fi, new Con.R1(PLAIN_INFO, new MutVar(NOFIN)),
        new LogAction(llog, 3).pap());
    check("wfo-neg-lostenv-install", sti == Abi.RETURN, "status=" + sti);
    Object env = drainEnvOf((Weak) fi.r[0]);
    check("wfo-neg-lostenv-env", env != null, "no env");
    Weak.resetForTest();
    Fiber fl = freshFiber();
    fl.pushR(UNIT); // not a DrainEnv: the resume must refuse it
    fl.pushContinuation(ForeignPtrOps.DrainCode.DRAIN_SINGLE_RESUME);
    fl.next = ForeignPtrOps.DrainCode.DRAIN_SINGLE_RESUME;
    long before3 = ForeignPtrOps.syncElisionsForTest();
    int fault = Dispatcher.run(fl);
    long elided3 = ForeignPtrOps.syncElisionsForTest() - before3;
    check("wfo-neg-lostenv-fault", fault == Abi.FAULT, "status=" + fault);
    check("wfo-neg-lostenv-noelide", elided3 == 0, "elided=" + elided3);
    fullReset();
  }

  // ---------------------------------------------------------- (+) claim races

  private static void claimRaces() throws Exception {
    fullReset();
    // Concurrent explicit finalizers agree on exactly one winner (monitor-held claim).
    int threads = 8;
    Fiber setup = freshFiber();
    Con key = new Con.R1(PLAIN_INFO, new MutVar(NOFIN));
    List<Integer> log = new ArrayList<>();
    LogAction act = new LogAction(log, 1);
    int mst = Weak.mk(setup, key, UNIT, act.pap());
    check("wfo-pos-race-setup", mst == Abi.RETURN && setup.r[0] instanceof Weak,
        "status=" + mst);
    Weak shared = (Weak) setup.r[0];
    CountDownLatch ready = new CountDownLatch(threads);
    CountDownLatch go = new CountDownLatch(1);
    CountDownLatch done = new CountDownLatch(threads);
    AtomicInteger winners = new AtomicInteger();
    AtomicInteger losers = new AtomicInteger();
    for (int t = 0; t < threads; t++) {
      Thread worker = new Thread(() -> {
        ready.countDown();
        try {
          if (!go.await(30, TimeUnit.SECONDS)) {
            return;
          }
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
          return;
        }
        try {
          Fiber f = freshFiber();
          int st = Weak.finalizeExplicit(f, shared);
          if (st == Abi.RETURN && f.w[0] == 1L && f.r[0] instanceof Pap) {
            winners.incrementAndGet();
          } else if (st == Abi.RETURN && f.w[0] == 0L && f.r[0] == Weak.DUMMY) {
            losers.incrementAndGet();
          }
        } finally {
          done.countDown();
        }
      });
      worker.setDaemon(true);
      worker.start();
    }
    check("wfo-pos-race-ready", ready.await(30, TimeUnit.SECONDS), "workers stuck");
    go.countDown();
    check("wfo-pos-race-done", done.await(60, TimeUnit.SECONDS), "workers hung");
    check("wfo-pos-race-once", winners.get() == 1 && losers.get() == threads - 1,
        "winners=" + winners.get() + " losers=" + losers.get());
    check("wfo-pos-race-clean", Weak.registrySize() == 0, "size=" + Weak.registrySize());

    // claimDead parity: live claims once, losers refuse, explicit finalize after
    // the claim reports death.
    fullReset();
    Fiber f1 = freshFiber();
    Con k1 = new Con.R1(PLAIN_INFO, new MutVar(NOFIN));
    LogAction a1 = new LogAction(new ArrayList<>(), 1);
    check("wfo-pos-claimdead-setup", Weak.mk(f1, k1, UNIT, a1.pap()) == Abi.RETURN,
        "status");
    Weak cw = (Weak) f1.r[0];
    check("wfo-pos-claimdead-win", Weak.claimDead(cw), "lost live claim");
    check("wfo-pos-claimdead-lose", !Weak.claimDead(cw), "double claim won");
    Fiber f2 = freshFiber();
    int fst = Weak.finalizeExplicit(f2, cw);
    check("wfo-pos-claimdead-finalize",
        fst == Abi.RETURN && f2.w[0] == 0L && f2.r[0] == Weak.DUMMY,
        "status=" + fst + " w0=" + f2.w[0]);
    boolean npe = false;
    try {
      Weak.claimDead(null);
    } catch (NullPointerException expected) {
      npe = true;
    }
    check("wfo-neg-claimdead-null", npe, "null claim did not throw");

    // claimPassDeath parity: a live weak claims a Death once, then refuses.
    fullReset();
    Fiber f3 = freshFiber();
    Con k3 = new Con.R1(PLAIN_INFO, new MutVar(NOFIN));
    LogAction a3 = new LogAction(new ArrayList<>(), 1);
    check("wfo-pos-passclaim-setup", Weak.mk(f3, k3, UNIT, a3.pap()) == Abi.RETURN,
        "status");
    Weak pw = (Weak) f3.r[0];
    Object death = Weak.claimPassDeath(pw);
    check("wfo-pos-passclaim-win", death != null, "lost live pass claim");
    check("wfo-pos-passclaim-lose", Weak.claimPassDeath(pw) == null,
        "double pass claim won");
    fullReset();
  }

  // ---------------------------------------------------------- (regression) resume intact

  private static void resumeIntact() {
    fullReset();
    // The pre-slice resume still runs directly: same unit, no elision counted.
    List<Integer> log = new ArrayList<>();
    Fiber fi = freshFiber();
    int st = installSingle(fi, new Con.R1(PLAIN_INFO, new MutVar(NOFIN)),
        new LogAction(log, 5).pap());
    check("wfo-reg-resume-install", st == Abi.RETURN, "status=" + st);
    Object env = drainEnvOf((Weak) fi.r[0]);
    check("wfo-reg-old-labels-stable",
        ForeignPtrOps.DrainCode.DRAIN_SINGLE_RESUME.name.equals("<foreignptr-drain-single>")
            && ForeignPtrOps.DrainCode.DRAIN_RESUME.name.equals("<foreignptr-drain-forced>"),
        "labels moved");
    Weak.resetForTest();
    Fiber f = freshFiber();
    f.pushR(env);
    f.pushContinuation(ForeignPtrOps.DrainCode.DRAIN_SINGLE_RESUME);
    f.next = ForeignPtrOps.DrainCode.DRAIN_SINGLE_RESUME;
    long before = ForeignPtrOps.syncElisionsForTest();
    int done = Dispatcher.run(f);
    long elided = ForeignPtrOps.syncElisionsForTest() - before;
    check("wfo-pos-resume-intact", done == Abi.DONE && f.r[0] == UNIT,
        "status=" + done + " r0=" + f.r[0]);
    check("wfo-reg-resume-noelide", elided == 0, "elided=" + elided);

    // Refusal identity: explicit finalization faults closed off-contract.
    Fiber fn = freshFiber();
    check("wfo-neg-nonweak-fault",
        Weak.finalizeExplicit(fn, UNIT) == Abi.FAULT, "admitted non-Weak");
    boolean npe = false;
    try {
      Weak.finalizeExplicit(null, fn.r[0]);
    } catch (NullPointerException expected) {
      npe = true;
    }
    check("wfo-neg-null-fiber", npe, "null fiber did not throw");
    fullReset();
  }
}
