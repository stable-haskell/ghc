// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.CallSite;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * Lane {@code rts-blackhole-caf-jmm-audit} deep audit of the black-hole
 * update/wake path, {@code throwTo} cancellation interaction, CAF retry
 * discipline, and {@link VarHandle} fence pairing.
 *
 * <p>Note [Rts Blackhole CAF JMM Audit]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Every leg below exercises a production path with no harness-only seam:
 * real {@link Thunk} cells, real {@link Fiber} park/wake transitions,
 * real {@link CafRegistry} link stages, real {@link CafBootstrap} call
 * sites, and real OS threads for the contention legs. The suite pins the
 * four lane families at once: (i) update/wake with no lost wakeup —
 * every parked waiter reaches {@link FiberState#READY} with its
 * {@code blockedOn}/{@code waitToken} cleared exactly once
 * (INV-RTS-002); (ii) {@code throwTo}-side cancellation verdicts —
 * {@link CancelResult#REMOVED} only when the waiter actually unlinked,
 * {@link CancelResult#LOST} once a wake completed or a second cancel
 * replays (INV-RTS-002); (iii) CAF ownership and retryability with no
 * {@code <clinit>} reliance — link-stage commits are atomic-or-refused,
 * bootstrap seals fire only on final {@link Con}/{@link Pap} values, a
 * missing cell refuses and a later registration still resolves, and
 * every refusal leaves the class usable (INV-RTS-003); (iv) weak-memory
 * fence pairing — the revert release is observed by acquire spinners,
 * and the batched {@code MutableCallSite.syncAll} fence drains exactly
 * the queued seals (INV-RTS-004). The explicit stack stays flat across
 * park/wake/share cycles with no Java recursion (INV-STACK-001..005).
 * No benchmark, symbol, or posture name appears anywhere in this file
 * (INV-QUAL-006); every refusal leg asserts the cell and the registry
 * stay usable afterwards (retryability, not poisoning).
 * See Note [Rts Blackhole CAF JMM Audit].
 */
public final class RtsBlackholeCafJmmAuditCheck {
  private RtsBlackholeCafJmmAuditCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static Con con(long w) {
    Info ci = Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
    return Con.make(ci, new long[] {w}, new Object[0]);
  }

  private static final class ConstBody extends Code {
    private final Con value;
    private final Info self;

    ConstBody(Con value) {
      this.value = value;
      this.self = Info.thunk(this, 0, "audit-bh-caf-jmm-body");
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Fiber freshFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 64, false);
  }

  // ------------------------------------------------------------------
  // Wake: a real parked waiter reaches READY and shares the value.
  // See Note [Rts Blackhole CAF JMM Audit].
  // ------------------------------------------------------------------

  private static void wakeParkedWaiterReady(Con value) {
    Thunk t = new Thunk(new ConstBody(value).entry());
    if (!t.tryClaimForTest()) {
      check("wake.parked-waiter-ready", false, "test claim lost");
      return;
    }
    Fiber waiter = freshFiber();
    int st = t.enter(waiter);
    boolean parked =
        st == Abi.BLOCK && waiter.state == FiberState.BLOCKED && waiter.blockedOn == t;
    t.publish(value);
    boolean woken =
        waiter.state == FiberState.READY && waiter.blockedOn == null && waiter.waitToken == null;
    check("wake.parked-waiter-ready", parked && woken,
        "parked=" + parked + " woken=" + woken);
  }

  private static void wakeWaiterSharesValue(Con value) {
    Thunk t = new Thunk(new ConstBody(value).entry());
    t.tryClaimForTest();
    Fiber waiter = freshFiber();
    t.enter(waiter);
    t.publish(value);
    Fiber re = waiter;
    re.r[0] = t;
    int st = t.enter(re);
    check("wake.waiter-shares-value",
        st == Abi.RETURN && re.r[0] == value,
        "st=" + st + " shared=" + (re.r[0] == value));
  }

  private static void wakeNoLostWakeupStress(Con seed) throws Exception {
    int n = 4;
    Thunk t = new Thunk(new ConstBody(seed).entry());
    t.tryClaimForTest();
    Fiber[] waiters = new Fiber[n];
    for (int i = 0; i < n; i++) {
      waiters[i] = freshFiber();
    }
    CountDownLatch ready = new CountDownLatch(n);
    CountDownLatch go = new CountDownLatch(1);
    Thread[] th = new Thread[n];
    int[] status = new int[n];
    for (int i = 0; i < n; i++) {
      final int id = i;
      th[i] = new Thread(() -> {
        ready.countDown();
        try {
          go.await(30, TimeUnit.SECONDS);
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
        }
        status[id] = t.enter(waiters[id]);
      }, "audit-bh-waiter");
      th[i].setDaemon(true);
    }
    for (Thread t2 : th) {
      t2.start();
    }
    boolean gathered = ready.await(30, TimeUnit.SECONDS);
    go.countDown();
    long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(30);
    boolean allBlocked = false;
    while (System.nanoTime() < deadline) {
      allBlocked = true;
      for (Fiber w : waiters) {
        if (w.state != FiberState.BLOCKED) {
          allBlocked = false;
          break;
        }
      }
      if (allBlocked) {
        break;
      }
      Thread.onSpinWait();
    }
    Con value = con(4242L);
    t.publish(value);
    boolean joined = true;
    for (Thread t2 : th) {
      t2.join(30000);
      joined = joined && !t2.isAlive();
    }
    boolean allWoken = joined;
    boolean allShare = true;
    for (int i = 0; i < n; i++) {
      Fiber w = waiters[i];
      allWoken = allWoken && status[i] == Abi.BLOCK
          && w.state == FiberState.READY && w.blockedOn == null && w.waitToken == null;
      w.r[0] = t;
      int st = t.enter(w);
      allShare = allShare && st == Abi.RETURN && w.r[0] == value;
    }
    check("wake.no-lost-wakeup-stress", gathered && allBlocked && allWoken && allShare,
        "gathered=" + gathered + " allBlocked=" + allBlocked
            + " allWoken=" + allWoken + " allShare=" + allShare);
  }

  private static void wakeRevertWakesToRetry(Con value) {
    Thunk t = new Thunk(new ConstBody(value).entry());
    t.tryClaimForTest();
    Fiber waiter = freshFiber();
    t.enter(waiter);
    t.revertBlackhole();
    boolean woken =
        waiter.state == FiberState.READY && waiter.blockedOn == null && waiter.waitToken == null;
    boolean unevaluated = t.stateAcquire() == Thunk.UNEVALUATED;
    Fiber retry = freshFiber();
    boolean reclaimed = t.tryClaimUnevaluated(retry);
    t.publish(value);
    retry.r[0] = t;
    int st = t.enter(retry);
    check("wake.revert-wakes-to-retry",
        woken && unevaluated && reclaimed && st == Abi.RETURN && retry.r[0] == value,
        "woken=" + woken + " unevaluated=" + unevaluated + " reclaimed=" + reclaimed);
  }

  // ------------------------------------------------------------------
  // Cancel: REMOVED only on a real unlink, LOST once the wait ended.
  // See Note [Rts Blackhole CAF JMM Audit].
  // ------------------------------------------------------------------

  private static void cancelLiveEdgeRemoved(Con value) {
    Thunk t = new Thunk(new ConstBody(value).entry());
    t.tryClaimForTest();
    Fiber waiter = freshFiber();
    t.enter(waiter);
    Object edge = waiter.waitToken;
    CancelResult first = t.cancel(waiter, edge);
    t.publish(value);
    // The waiter unlinked before the publish, so no wake touched it: it
    // stays BLOCKED with its pins intact for the canceller to retire
    // (mirrors Fiber.clearBlockForAsync).
    boolean untouched =
        waiter.state == FiberState.BLOCKED && waiter.blockedOn == t && waiter.waitToken == edge;
    waiter.blockedOn = null;
    waiter.waitToken = null;
    waiter.state = FiberState.READY;
    check("cancel.live-edge-removed",
        first == CancelResult.REMOVED && edge != null && untouched,
        "first=" + first + " untouched=" + untouched);
  }

  private static void cancelSecondCancelLost(Con value) {
    Thunk t = new Thunk(new ConstBody(value).entry());
    t.tryClaimForTest();
    Fiber waiter = freshFiber();
    t.enter(waiter);
    Object edge = waiter.waitToken;
    CancelResult first = t.cancel(waiter, edge);
    CancelResult second = t.cancel(waiter, edge);
    waiter.blockedOn = null;
    waiter.waitToken = null;
    waiter.state = FiberState.READY;
    t.revertBlackhole();
    check("cancel.second-cancel-lost",
        first == CancelResult.REMOVED && second == CancelResult.LOST,
        "first=" + first + " second=" + second);
  }

  private static void cancelAfterPublishLost(Con value) {
    Thunk t = new Thunk(new ConstBody(value).entry());
    t.tryClaimForTest();
    Fiber waiter = freshFiber();
    t.enter(waiter);
    Object edge = waiter.waitToken;
    t.publish(value);
    CancelResult after = t.cancel(waiter, edge);
    boolean woken = waiter.state == FiberState.READY;
    check("cancel.after-publish-lost",
        after == CancelResult.LOST && woken, "after=" + after + " woken=" + woken);
  }

  private static void cancelHelloPinRemoved(Con value) {
    Thunk t = new Thunk(new ConstBody(value).entry());
    Fiber pinned = freshFiber();
    pinned.blockedOn = t;
    boolean removed = t.cancel(pinned, null) == CancelResult.REMOVED;
    pinned.blockedOn = null;
    boolean cellUsable = t.stateAcquire() == Thunk.UNEVALUATED
        && t.tryClaimUnevaluated(freshFiber());
    t.publish(value);
    check("cancel.hello-pin-removed", removed && cellUsable,
        "removed=" + removed + " cellUsable=" + cellUsable);
  }

  // ------------------------------------------------------------------
  // JMM: revert release pairs with acquire; seal fences drain batched.
  // See Note [Rts Blackhole CAF JMM Audit].
  // ------------------------------------------------------------------

  private static void jmmRevertVisibleAcquire() throws Exception {
    Thunk t = new Thunk(new ConstBody(con(7L)).entry());
    t.tryClaimForTest();
    int n = 2;
    AtomicInteger sawBlackhole = new AtomicInteger();
    AtomicInteger sawUnevaluated = new AtomicInteger();
    CountDownLatch observed = new CountDownLatch(n);
    CountDownLatch release = new CountDownLatch(1);
    Thread[] th = new Thread[n];
    for (int i = 0; i < n; i++) {
      th[i] = new Thread(() -> {
        long spins = 0;
        while (t.stateAcquire() != Thunk.BLACKHOLE && spins < 50_000_000L) {
          Thread.onSpinWait();
          spins++;
        }
        if (t.stateAcquire() == Thunk.BLACKHOLE) {
          sawBlackhole.incrementAndGet();
        }
        observed.countDown();
        try {
          release.await(30, TimeUnit.SECONDS);
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
        }
        spins = 0;
        while (t.stateAcquire() != Thunk.UNEVALUATED && spins < 50_000_000L) {
          Thread.onSpinWait();
          spins++;
        }
        if (t.stateAcquire() == Thunk.UNEVALUATED) {
          sawUnevaluated.incrementAndGet();
        }
      }, "audit-bh-jmm-spinner");
      th[i].setDaemon(true);
    }
    for (Thread t2 : th) {
      t2.start();
    }
    boolean allSaw = observed.await(30, TimeUnit.SECONDS);
    t.revertBlackhole();
    release.countDown();
    boolean joined = true;
    for (Thread t2 : th) {
      t2.join(30000);
      joined = joined && !t2.isAlive();
    }
    check("jmm.revert-visible-acquire",
        allSaw && joined && sawBlackhole.get() == n && sawUnevaluated.get() == n,
        "allSaw=" + allSaw + " blackhole=" + sawBlackhole.get()
            + " unevaluated=" + sawUnevaluated.get());
  }

  private static void jmmSealFenceFlush(Con value) throws Exception {
    CafRegistry.resetForTests();
    CafBootstrap.resetForTest();
    String module = "audit.bhcaf.jmm";
    String symbol = "sealed" + System.nanoTime();
    String key = module + "." + symbol;
    Thunk cell = new Thunk(new ConstBody(value).entry());
    cell.tryClaimForTest();
    cell.publish(value);
    CafRegistry.register(key, cell);
    long sealsBefore = CafBootstrap.sealCountForTest();
    CallSite site = CafBootstrap.bootstrap(
        MethodHandles.lookup(), "caf", CafBootstrap.CALLSITE_TYPE, "audit-unit", module, symbol);
    Object got = CafBootstrap.slowGet(
        (CafBootstrap.CafSite) site, "audit-unit", module, symbol);
    boolean sealed = CafBootstrap.isSealedForTest(site) && got == value;
    int pending = CafBootstrap.pendingSealCountForTest();
    int flushed = CafBootstrap.flushPendingSeals();
    boolean drained = pending >= 1 && flushed >= 1
        && CafBootstrap.pendingSealCountForTest() == 0
        && CafBootstrap.sealCountForTest() == sealsBefore + 1;
    CafRegistry.resetForTests();
    CafBootstrap.resetForTest();
    check("jmm.seal-fence-flush", sealed && drained,
        "sealed=" + sealed + " pending=" + pending + " flushed=" + flushed);
  }

  // ------------------------------------------------------------------
  // CAF: atomic-or-refused link stages, seal-on-final-only, retryable
  // bootstrap misses (INV-RTS-003). See Note [Rts Blackhole CAF JMM Audit].
  // ------------------------------------------------------------------

  private static void cafStageCommitVisible(Con value) {
    CafRegistry.resetForTests();
    CafBootstrap.resetForTest();
    String suffix = Long.toString(System.nanoTime());
    String k1 = "audit.bhcaf.stage" + suffix + ".one";
    String k2 = "audit.bhcaf.stage" + suffix + ".two";
    Thunk c1 = new Thunk(new ConstBody(value).entry());
    Thunk c2 = new Thunk(new ConstBody(con(88L)).entry());
    CafRegistry.beginLinkStage();
    Object r1 = CafRegistry.register(k1, c1);
    Object r2 = CafRegistry.register(k2, c2);
    boolean stagedVisible =
        CafRegistry.lookup(k1) == c1 && CafRegistry.lookup(k2) == c2;
    CafRegistry.commitLinkStage();
    boolean committedVisible =
        CafRegistry.lookup(k1) == c1 && CafRegistry.lookup(k2) == c2;
    CafRegistry.resetForTests();
    check("caf.stage-commit-visible",
        r1 == c1 && r2 == c2 && stagedVisible && committedVisible,
        "stagedVisible=" + stagedVisible + " committedVisible=" + committedVisible);
  }

  private static void cafCommitConflictFailsClosed(Con value) {
    CafRegistry.resetForTests();
    CafBootstrap.resetForTest();
    String suffix = Long.toString(System.nanoTime());
    String ka = "audit.bhcaf.conflict" + suffix + ".a";
    String kb = "audit.bhcaf.conflict" + suffix + ".b";
    Thunk stagedA = new Thunk(new ConstBody(value).entry());
    Thunk stagedB = new Thunk(new ConstBody(con(89L)).entry());
    Thunk residentB = new Thunk(new ConstBody(con(90L)).entry());
    CafRegistry.beginLinkStage();
    CafRegistry.register(ka, stagedA);
    CafRegistry.register(kb, stagedB);
    // A racing unit (no link stage on its thread, so staging is bypassed)
    // publishes a different resident for kb before commit.
    Thread racer = new Thread(
        () -> CafRegistry.RUNTIME.putIfAbsent(kb, residentB), "audit-bh-caf-racer");
    racer.setDaemon(true);
    racer.start();
    try {
      racer.join(30000);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
    }
    boolean threw = false;
    try {
      CafRegistry.commitLinkStage();
    } catch (IllegalStateException e) {
      threw = true;
    }
    // Fail-closed: earlier keys rolled back, the resident kept, and the
    // stage already ended so a fresh stage (retry) can begin.
    boolean rolledBack = CafRegistry.lookup(ka) == null
        && CafRegistry.lookup(kb) == residentB;
    boolean stageEnded = false;
    try {
      CafRegistry.abortLinkStageIfActive();
      CafRegistry.beginLinkStage();
      CafRegistry.abortLinkStage();
      stageEnded = true;
    } catch (IllegalStateException e) {
      stageEnded = false;
    }
    CafRegistry.resetForTests();
    check("caf.commit-conflict-fails-closed", threw && rolledBack && stageEnded,
        "threw=" + threw + " rolledBack=" + rolledBack + " stageEnded=" + stageEnded);
  }

  private static void cafStageRefusalsRetryable(Con value) {
    CafRegistry.resetForTests();
    CafBootstrap.resetForTest();
    int refused = 0;
    try {
      CafRegistry.register(null, value);
    } catch (IllegalArgumentException e) {
      refused++;
    }
    try {
      CafRegistry.register("audit.bhcaf.null-cell", null);
    } catch (NullPointerException e) {
      refused++;
    }
    try {
      CafRegistry.commitLinkStage();
    } catch (IllegalStateException e) {
      refused++;
    }
    try {
      CafRegistry.abortLinkStage();
    } catch (IllegalStateException e) {
      refused++;
    }
    CafRegistry.beginLinkStage();
    try {
      CafRegistry.beginLinkStage();
    } catch (IllegalStateException e) {
      refused++;
    }
    CafRegistry.abortLinkStage();
    String key = "audit.bhcaf.retry" + System.nanoTime();
    boolean usable = CafRegistry.register(key, value) == value
        && CafRegistry.lookup(key) == value;
    CafRegistry.resetForTests();
    check("caf.stage-refusals-retryable", refused == 5 && usable,
        "refused=" + refused + " usable=" + usable);
  }

  private static void cafBootstrapBlackholeNoSeal(Con value) throws Exception {
    CafRegistry.resetForTests();
    CafBootstrap.resetForTest();
    String module = "audit.bhcaf.noseal";
    String symbol = "bh" + System.nanoTime();
    Thunk cell = new Thunk(new ConstBody(value).entry());
    cell.tryClaimForTest();
    CafRegistry.register(module + "." + symbol, cell);
    CallSite site = CafBootstrap.bootstrap(
        MethodHandles.lookup(), "caf", CafBootstrap.CALLSITE_TYPE, "audit-unit", module, symbol);
    Object got = CafBootstrap.slowGet(
        (CafBootstrap.CafSite) site, "audit-unit", module, symbol);
    boolean unsealed = got == cell && !CafBootstrap.isSealedForTest(site);
    CafRegistry.resetForTests();
    CafBootstrap.resetForTest();
    check("caf.bootstrap-blackhole-no-seal", unsealed, "unsealed=" + unsealed);
  }

  private static void cafBootstrapMissingRefusesRetryable() {
    CafRegistry.resetForTests();
    CafBootstrap.resetForTest();
    String module = "audit.bhcaf.missing";
    String symbol = "gone" + System.nanoTime();
    boolean threw = false;
    try {
      CafBootstrap.slowGet(null, "audit-unit", module, symbol);
    } catch (IllegalStateException e) {
      threw = true;
    }
    // No sticky failure: registering the cell afterwards resolves.
    Thunk cell = new Thunk(new ConstBody(con(91L)).entry());
    CafRegistry.register(module + "." + symbol, cell);
    Object got = CafBootstrap.slowGet(null, "audit-unit", module, symbol);
    CafRegistry.resetForTests();
    CafBootstrap.resetForTest();
    check("caf.bootstrap-missing-refuses-retryable",
        threw && got == cell, "threw=" + threw + " resolved=" + (got == cell));
  }

  private static void cafBootstrapBadArgsRefuse() {
    int refused = 0;
    try {
      CafBootstrap.bootstrap(MethodHandles.lookup(), "caf",
          MethodType.methodType(String.class), "u", "m", "s");
    } catch (BootstrapMethodError e) {
      refused++;
    }
    try {
      CafBootstrap.bootstrap(MethodHandles.lookup(), "caf",
          CafBootstrap.CALLSITE_TYPE, null, "m", "s");
    } catch (BootstrapMethodError e) {
      refused++;
    }
    // The class still links valid sites afterwards (no sticky poisoning).
    CafRegistry.resetForTests();
    CafBootstrap.resetForTest();
    String module = "audit.bhcaf.badargs";
    String symbol = "ok" + System.nanoTime();
    Con value = con(92L);
    Thunk cell = new Thunk(new ConstBody(value).entry());
    cell.tryClaimForTest();
    cell.publish(value);
    CafRegistry.register(module + "." + symbol, cell);
    boolean usable = false;
    try {
      CallSite site = CafBootstrap.bootstrap(MethodHandles.lookup(), "caf",
          CafBootstrap.CALLSITE_TYPE, "audit-unit", module, symbol);
      usable = site != null;
    } catch (BootstrapMethodError e) {
      usable = false;
    }
    CafRegistry.resetForTests();
    CafBootstrap.resetForTest();
    check("caf.bootstrap-bad-args-refuse", refused == 2 && usable,
        "refused=" + refused + " usable=" + usable);
  }

  private static void cafDemandHookMaterializes() {
    CafRegistry.resetForTests();
    CafBootstrap.resetForTest();
    String module = "audit.bhcaf.deferred";
    String symbol = "cold" + System.nanoTime();
    Con value = con(93L);
    CafBootstrap.setDemandMaterializer(owner -> {
      if (!owner.equals(module)) {
        return false;
      }
      Thunk cell = new Thunk(new ConstBody(value).entry());
      CafRegistry.register(module + "." + symbol, cell);
      return true;
    });
    Object got;
    try {
      got = CafBootstrap.slowGet(null, "audit-unit", module, symbol);
    } finally {
      CafBootstrap.clearDemandMaterializer();
    }
    boolean materialized =
        got instanceof Thunk && CafRegistry.lookup(module + "." + symbol) == got;
    // A throwing hook propagates loudly instead of masking the miss.
    CafBootstrap.setDemandMaterializer(owner -> {
      throw new IllegalStateException("hook blew up");
    });
    boolean hookThrew = false;
    try {
      CafBootstrap.slowGet(null, "audit-unit", "audit.bhcaf.other", "x" + System.nanoTime());
    } catch (IllegalStateException e) {
      hookThrew = true;
    } finally {
      CafBootstrap.clearDemandMaterializer();
    }
    CafRegistry.resetForTests();
    CafBootstrap.resetForTest();
    check("caf.demand-hook-materializes", materialized && hookThrew,
        "materialized=" + materialized + " hookThrew=" + hookThrew);
  }

  // ------------------------------------------------------------------
  // Explicit stack: park/wake/share cycles never grow the Haskell stack.
  // See Note [Rts Blackhole CAF JMM Audit].
  // ------------------------------------------------------------------

  private static void stackWakeCycleDepthFlat(Con seed) {
    int cycles = 200;
    boolean allShared = true;
    int maxDelta = 0;
    for (int i = 0; i < cycles; i++) {
      Con value = con(5000L + i);
      Thunk t = new Thunk(new ConstBody(seed).entry());
      t.tryClaimForTest();
      Fiber waiter = freshFiber();
      int before = waiter.stackDepthRefs();
      int parked = t.enter(waiter);
      t.publish(value);
      waiter.r[0] = t;
      int shared = t.enter(waiter);
      int delta = Math.abs(waiter.stackDepthRefs() - before);
      if (delta > maxDelta) {
        maxDelta = delta;
      }
      allShared = allShared && parked == Abi.BLOCK && shared == Abi.RETURN
          && waiter.r[0] == value;
    }
    check("stack.wake-cycle-depth-flat", allShared && maxDelta == 0,
        "allShared=" + allShared + " maxDelta=" + maxDelta);
  }

  // ------------------------------------------------------------------
  // Fail-closed refusals. See Note [Rts Blackhole CAF JMM Audit].
  // ------------------------------------------------------------------

  private static void negMessageNullRefuses() {
    int refused = 0;
    try {
      new MessageBlackHoleWake(null, new Object());
    } catch (NullPointerException e) {
      refused++;
    }
    try {
      new MessageBlackHoleWake(freshFiber(), null);
    } catch (NullPointerException e) {
      refused++;
    }
    boolean usable = false;
    try {
      MessageBlackHoleWake m = new MessageBlackHoleWake(freshFiber(), new Object());
      usable = m.target() != null && m.token() != null;
    } catch (NullPointerException e) {
      usable = false;
    }
    check("neg.message-null-refuses", refused == 2 && usable,
        "refused=" + refused + " usable=" + usable);
  }

  private static void negCancelUnparkedLost(Con value) {
    Thunk t = new Thunk(new ConstBody(value).entry());
    Fiber neverParked = freshFiber();
    CancelResult verdict = t.cancel(neverParked, new Object());
    boolean cellUsable = t.stateAcquire() == Thunk.UNEVALUATED;
    check("neg.cancel-unparked-lost",
        verdict == CancelResult.LOST && cellUsable,
        "verdict=" + verdict + " cellUsable=" + cellUsable);
  }

  public static void main(String[] args) throws Exception {
    // Multi-threaded legs run inside the widening contract: end the
    // single-capability speculation up front so every claim/publish below
    // takes the single-word CAS path in both default and fastRuntime modes.
    // See Note [Rts Blackhole CAF JMM Audit].
    RtsSwitchPoints.invalidateSingleCapability();
    Con seed = con(42L);
    wakeParkedWaiterReady(seed);
    wakeWaiterSharesValue(seed);
    wakeNoLostWakeupStress(seed);
    wakeRevertWakesToRetry(seed);
    cancelLiveEdgeRemoved(seed);
    cancelSecondCancelLost(seed);
    cancelAfterPublishLost(seed);
    cancelHelloPinRemoved(seed);
    jmmRevertVisibleAcquire();
    jmmSealFenceFlush(seed);
    cafStageCommitVisible(seed);
    cafCommitConflictFailsClosed(seed);
    cafStageRefusalsRetryable(seed);
    cafBootstrapBlackholeNoSeal(seed);
    cafBootstrapMissingRefusesRetryable();
    cafBootstrapBadArgsRefuse();
    cafDemandHookMaterializes();
    stackWakeCycleDepthFlat(seed);
    negMessageNullRefuses();
    negCancelUnparkedLost(seed);
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("rts-blackhole-caf-jmm-audit-cases " + passed);
  }
}
