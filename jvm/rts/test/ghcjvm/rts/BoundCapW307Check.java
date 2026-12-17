// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

/** W307 bound-task/capability ownership triad check (INV-QUAL-007). */
public final class BoundCapW307Check {
  private static int failed;

  static void ck(String n, boolean ok) {
    System.out.println((ok ? "ok " : "FAIL ") + n);
    if (!ok) failed++;
  }

  static boolean throwsNpe(Runnable r) {
    try {
      r.run();
      return false;
    } catch (NullPointerException e) {
      return true;
    } catch (Throwable t) {
      return false;
    }
  }

  static Fiber fiber(boolean bound) {
    Fiber f = new Fiber(1000L, 64, false);
    f.osBound = bound;
    f.state = FiberState.RUNNING;
    return f;
  }

  static BoundTask attached(Thread carrier) {
    BoundTask t = new BoundTask();
    t.attach(fiber(true), carrier);
    return t;
  }

  public static void main(String[] a) throws Throwable {
    Thread self = Thread.currentThread();

    // --- Capability carrier ownership (regression: null bind/unbind) ---
    Capability cap = new Capability(307);
    ck("reg-cap-casbind-null", throwsNpe(() -> cap.casBind(null)) && cap.carrier == null);
    cap.casBind(self);
    ck("pos-cap-bind-self", cap.carrier == self);
    ck("reg-cap-casunbind-null",
        throwsNpe(() -> cap.casUnbind(null)) && cap.carrier == self);
    Thread other = new Thread("w307-other");
    other.start();
    boolean secondFault = false;
    try {
      cap.casBind(other);
    } catch (IllegalStateException e) {
      secondFault = true;
    }
    ck("neg-cap-second-live-carrier", secondFault && cap.carrier == self);
    cap.casUnbind(other);
    ck("neg-cap-unbind-foreign-noop", cap.carrier == self);
    cap.casUnbind(self);
    ck("pos-cap-unbind-self", cap.carrier == null);
    other.join(5000);

    // PendingInbox: partial addAll failure must still raise inboxPending.
    Capability cap2 = new Capability(308);
    Message msg = new MessageWakeup(fiber(false), new Object());
    boolean npe = false;
    try {
      cap2.inbox.addAll(Arrays.asList(msg, null));
    } catch (NullPointerException e) {
      npe = true;
    }
    ck("neg-inbox-addall-null-refused", npe);
    ck("pos-inbox-partial-raises", cap2.inbox.size() == 1 && cap2.inboxPending);

    // --- BoundThread null guards + carrier-death promptness ---
    ck("reg-boundthread-null-trace", throwsNpe(() -> new BoundThread(null)));
    List<String> trace = new ArrayList<>();
    BoundThread bt = new BoundThread(trace);
    boolean nullActionNpe = false;
    try {
      bt.runBound(null);
    } catch (NullPointerException e) {
      nullActionNpe = true;
    }
    ck("reg-boundthread-null-action", nullActionNpe && !bt.wasEntered());
    boolean[] inside = new boolean[1];
    int v = bt.runBound(() -> {
      inside[0] = bt.isCurrentThreadBound();
      return 42;
    });
    ck("pos-boundthread-run", v == 42 && inside[0] && trace.contains("bound-exit")
        && !bt.isBoundCarrier(self));

    BoundThread dead = new BoundThread(List.of());
    long t0 = System.nanoTime();
    boolean uoe = false;
    boolean ise = false;
    try {
      dead.runBound(() -> 1);
    } catch (UnsupportedOperationException e) {
      uoe = true;
    } catch (IllegalStateException e) {
      ise = true;
    }
    long elapsedMs = (System.nanoTime() - t0) / 1_000_000;
    ck("reg-boundthread-immutable-trace-prompt",
        uoe && !ise && elapsedMs < 4000 && !dead.isBoundCarrier(self));

    // --- BoundTask helper session: atomic adopt + ACK lifecycle ---
    BoundTask idle = attached(new Thread("w307-bound"));
    ck("neg-session-no-offer",
        !new BoundTaskHelper.Session(idle, self).acquire());
    long g = idle.offer();
    BoundTaskHelper.Session s = new BoundTaskHelper.Session(idle, self);
    ck("pos-session-acquire", s.acquire() && s.generation() == g && !s.isRevoked());
    ck("pos-session-bind", s.bind() && idle.phase() == BoundTask.Phase.HELD);
    ck("pos-session-release-ack", s.release() && idle.isReleased());
    ck("neg-session-release-twice", !s.release());

    BoundTask held = attached(new Thread("w307-bound2"));
    long hg = held.offer();
    Thread rival = new Thread("w307-rival");
    held.bind(hg, rival);
    ck("neg-session-held-by-other",
        !new BoundTaskHelper.Session(held, self).acquire());

    BoundTask revoked = attached(new Thread("w307-bound3"));
    long rg = revoked.offer();
    revoked.revokeOnNativeReturn();
    ck("neg-session-revoked",
        !new BoundTaskHelper.Session(revoked, self).acquire()
            && !revoked.bind(rg, rival) && !revoked.ack(rg));

    // --- Carrier signal await: signal, already-signaled, interrupt ---
    BoundTask sig = attached(new Thread("w307-bound4"));
    long gen0 = sig.carrierSignalGeneration();
    sig.signalCarrier();
    long t1 = System.nanoTime();
    sig.awaitCarrierSignal(gen0);
    ck("pos-await-already-signaled",
        (System.nanoTime() - t1) / 1_000_000 < 2000);

    BoundTask sig2 = attached(new Thread("w307-bound5"));
    long gen1 = sig2.carrierSignalGeneration();
    Thread waiter = new Thread(() -> sig2.awaitCarrierSignal(gen1), "w307-waiter");
    waiter.start();
    Thread.sleep(150);
    sig2.signalCarrier();
    waiter.join(3000);
    ck("pos-await-signal-wakeup", !waiter.isAlive());

    BoundTask sig3 = attached(new Thread("w307-bound6"));
    long gen2 = sig3.carrierSignalGeneration();
    boolean[] cleared = new boolean[1];
    Thread interrupted = new Thread(() -> {
      sig3.awaitCarrierSignal(gen2);
      cleared[0] = !Thread.currentThread().isInterrupted();
    }, "w307-interrupted");
    interrupted.start();
    Thread.sleep(150);
    interrupted.interrupt();
    interrupted.join(3000);
    ck("pos-await-interrupt-consumed", !interrupted.isAlive() && cleared[0]);

    // --- Eligibility verdicts + null guards ---
    BoundTask el = attached(new Thread("w307-bound7"));
    Thread boundCarrier = el.boundCarrier();
    Fiber boundFiber = el.boundFiber();
    boundFiber.state = FiberState.READY;
    ck("pos-elig-bound-task",
        BoundTaskEligibility.boundTaskVerdict(boundFiber, el, boundCarrier)
            == BoundTaskEligibility.Verdict.ELIGIBLE);
    ck("neg-elig-bound-off-task",
        BoundTaskEligibility.boundTaskVerdict(boundFiber, el, self)
            == BoundTaskEligibility.Verdict.BOUND_FIBER_OFF_TASK);
    ck("neg-elig-helper-bound-fiber",
        BoundTaskEligibility.helperVerdict(boundFiber, el, self)
            == BoundTaskEligibility.Verdict.BOUND_FIBER_OFF_TASK);
    Fiber child = fiber(false);
    child.state = FiberState.READY;
    ArrayDeque<Fiber> q = new ArrayDeque<>(List.of(child));
    ck("neg-elig-helper-search-on-bound-carrier",
        BoundTaskEligibility.search(q, BoundTaskEligibility.Site.HELPER, el, boundCarrier)
                .outcome()
            == BoundTaskEligibility.Outcome.ALL_INELIGIBLE
            && q.size() == 1);
    ck("pos-elig-helper-search",
        BoundTaskEligibility.search(q, BoundTaskEligibility.Site.HELPER, el, self).outcome()
            == BoundTaskEligibility.Outcome.FOUND);
    ck("neg-elig-empty",
        BoundTaskEligibility.search(new ArrayDeque<>(), BoundTaskEligibility.Site.HELPER, el, self)
                .outcome()
            == BoundTaskEligibility.Outcome.EMPTY);
    ck("neg-elig-null-guards",
        throwsNpe(() -> BoundTaskEligibility.boundTaskVerdict(null, el, self))
            && throwsNpe(() -> BoundTaskEligibility.helperVerdict(child, null, self))
            && throwsNpe(() -> BoundTaskEligibility.search(null,
                BoundTaskEligibility.Site.HELPER, el, self))
            && throwsNpe(() -> cap.casBind(null)));

    System.out.println("failures=" + failed);
    if (failed != 0) System.exit(1);
    System.out.println("w307-bound-cap PASS");
  }
}
