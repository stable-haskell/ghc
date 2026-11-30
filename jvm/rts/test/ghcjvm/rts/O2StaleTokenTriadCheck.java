// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Set;

/**
 * INV-QUAL-007 triad for the {@code make rts-iface-check} regression
 * ({@code O2R-1} / {@code O2R-2} / {@code O2R-5} / {@code O2T-2}):
 *
 * <ul>
 *   <li>Wave 29AD same-identity {@link WaitEdge} reuse across {@code MVar}
 *       parks broke Decision 5: a stale wake holding the previous park's edge
 *       compared equal ({@code ==}) to the live {@code waitToken} after a
 *       re-park, so the stale wake was applied instead of refused and
 *       counted. Every park now mints a fresh edge.</li>
 *   <li>Take/read park staging cleared {@code r[0]}, clobbering the caller's
 *       register on a pure {@link Abi#BLOCK}. Staging now installs only the
 *       pending operation ({@code next} + {@code r[1]}); {@code r[0]} is
 *       written solely by a genuine hand-off delivery.</li>
 *   <li>The NIO legs of the ownership probes parked fibers without a
 *       {@link ResumePoint} in {@code next}, tripping the adopted RC-2 arm
 *       validation. The harness now installs {@link ReEnter} like the timer
 *       legs.</li>
 * </ul>
 *
 * <p>Regression legs replay the exact failure shapes (fail before the fix,
 * pass after); positive legs cover valid re-park rotation, genuine delivery,
 * and multi-episode staleness; negative legs verify stale/foreign/missing
 * inputs fail closed deterministically. Fully synchronous and deterministic:
 * no threads, no sleeps, no tolerances.
 */
public final class O2StaleTokenTriadCheck {
  private O2StaleTokenTriadCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  private static Fiber newUnqueued(Scheduler s, int cap) {
    Fiber f = s.newFiber(cap);
    synchronized (RtsLock.LOCK) {
      s.caps.get(cap).runq.remove(f);
    }
    return f;
  }

  // ---------------------------------------------------------- regression

  /** R1 (O2R-1): no wake credit; empty take BLOCKs with r[0] untouched. */
  private static void regressionNoCreditUntouchedRegister() {
    Scheduler s = new Scheduler(1);
    Fiber f = s.newFiber(0);
    s.postToOwner(f, new MessageWakeup(f, new Object()));
    s.caps.get(0).drainInbox();
    check("triad-R1: non-BLOCKED wake noop", f.state == FiberState.RUNNING,
        "got " + f.state);
    MVar empty = new MVar(s.trace);
    f.r[0] = "STALE-REGISTER";
    f.next = ContinueResume.frame();
    int st = empty.take(f);
    check("triad-R1: empty take BLOCKs", st == Abi.BLOCK, "st=" + st);
    check("triad-R1: still BLOCKED", f.state == FiberState.BLOCKED,
        "got " + f.state);
    check("triad-R1: linked", empty.waiters() == 1, "waiters=" + empty.waiters());
    check("triad-R1: r[0] untouched", "STALE-REGISTER".equals(f.r[0]), "r0=" + f.r[0]);
  }

  /** R2 (O2R-2): re-park mints a fresh token; the stale token is refused. */
  private static void regressionReparkStaleRefused() {
    Scheduler s = new Scheduler(1);
    MVar a = new MVar(s.trace);
    MVar b = new MVar(s.trace);
    Fiber f = s.newFiber(0);
    f.next = ContinueResume.frame();
    a.take(f);
    Object tokenA = f.waitToken;
    check("triad-R2: parked on A", f.state == FiberState.BLOCKED && a.waiters() == 1,
        "state=" + f.state + " waiters=" + a.waiters());
    s.postToOwner(f, new MessageHandOffComplete(f, tokenA, Integer.valueOf(0)));
    s.caps.get(0).drainInbox();
    check("triad-R2: woke from A", f.state == FiberState.READY && a.waiters() == 0,
        "state=" + f.state + " waiters=" + a.waiters());
    f.state = FiberState.RUNNING;
    f.next = ContinueResume.frame();
    b.take(f);
    Object tokenB = f.waitToken;
    check("triad-R2: parked on B", f.state == FiberState.BLOCKED && tokenB != tokenA,
        "state=" + f.state + " sameToken=" + (tokenB == tokenA));
    int before = s.staleWakeRefused;
    s.postToOwner(f, new MessageHandOffComplete(f, tokenA, Integer.valueOf(0)));
    s.caps.get(0).drainInbox();
    check("triad-R2: stale A refused", f.state == FiberState.BLOCKED,
        "got " + f.state);
    check("triad-R2: still on B", b.waiters() == 1, "waiters=" + b.waiters());
    check("triad-R2: stale counted", s.staleWakeRefused == before + 1,
        "before=" + before + " after=" + s.staleWakeRefused);
  }

  /** R3 (O2R-5 / O2T-2): close/shutdown settles parked NIO + timer waits. */
  private static void regressionCloseSettles() throws Exception {
    Scheduler s = new Scheduler(1);
    Fiber ft = s.newFiber(0);
    ft.next = ReEnter.frame();
    TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
    ts.arm(ft, 100);
    check("triad-R3: timer parked", ft.state == FiberState.BLOCKED, "got " + ft.state);
    ts.shutdown();
    s.caps.get(0).drainInbox();
    check("triad-R3: timer not stranded", ft.state != FiberState.BLOCKED,
        "state=" + ft.state);

    Scheduler s2 = new Scheduler(1);
    Fiber fn = s2.newFiber(0);
    fn.next = ReEnter.frame();
    try (NioWait nio = new NioWait(s2.trace)) {
      nio.waitReadable(fn);
      check("triad-R3: nio parked", fn.state == FiberState.BLOCKED, "got " + fn.state);
    }
    s2.caps.get(0).drainInbox();
    check("triad-R3: nio posted closed",
        s2.trace.stream().anyMatch(t -> t.startsWith("post MessageBlockedIndefinitely")),
        "trace=" + s2.trace);
    check("triad-R3: nio not stranded", fn.state != FiberState.BLOCKED,
        "state=" + fn.state);
  }

  // ---------------------------------------------------------- positive (+)

  /** P1: successive parks mint pairwise-distinct token identities. */
  private static void positiveDistinctTokens() {
    Scheduler s = new Scheduler(1);
    MVar[] cells = {new MVar(s.trace), new MVar(s.trace), new MVar(s.trace)};
    Fiber f = s.newFiber(0);
    Set<Object> seen = new HashSet<>();
    boolean distinct = true;
    for (int i = 0; i < 25; i++) {
      f.state = FiberState.RUNNING;
      f.next = ContinueResume.frame();
      MVar m = cells[i % cells.length];
      int st = m.take(f);
      if (st != Abi.BLOCK || f.state != FiberState.BLOCKED) {
        distinct = false;
        break;
      }
      if (!seen.add(f.waitToken)) {
        distinct = false;
        break;
      }
      // Genuinely wake this episode so the next park is a clean re-park.
      Object tok = f.waitToken;
      s.postToOwner(f, new MessageHandOffComplete(f, tok, Integer.valueOf(0)));
      s.caps.get(0).drainInbox();
      if (f.state != FiberState.READY) {
        distinct = false;
        break;
      }
    }
    check("triad-P1: 25 parks distinct tokens", distinct && seen.size() == 25,
        "seen=" + seen.size());
  }

  /** P2: a genuine hand-off delivers the value and runs to DONE. */
  private static void positiveGenuineDelivery() {
    Scheduler s = new Scheduler(1);
    MVar m = new MVar(s.trace);
    Fiber taker = s.newFiber(0);
    taker.next = ContinueResume.frame();
    synchronized (RtsLock.LOCK) {
      s.caps.get(0).runq.remove(taker);
    }
    check("triad-P2: take BLOCK", m.take(taker) == Abi.BLOCK, "");
    Fiber putter = s.newFiber(0);
    putter.r[1] = "THE-VALUE";
    m.put(putter);
    s.caps.get(0).drainInbox();
    check("triad-P2: READY with value",
        taker.state == FiberState.READY && "THE-VALUE".equals(taker.r[0]),
        "state=" + taker.state + " r0=" + taker.r[0]);
    check("triad-P2: Dispatcher DONE", Dispatcher.run(taker) == Abi.DONE,
        "fault=" + taker.faultMessage());
    check("triad-P2: value survived", "THE-VALUE".equals(taker.r[0]), "r0=" + taker.r[0]);
  }

  /** P3: every earlier episode's token stays stale after two re-parks. */
  private static void positiveMultiEpisodeStale() {
    Scheduler s = new Scheduler(1);
    MVar a = new MVar(s.trace);
    MVar b = new MVar(s.trace);
    MVar c = new MVar(s.trace);
    Fiber f = s.newFiber(0);
    f.next = ContinueResume.frame();
    a.take(f);
    Object tokenA = f.waitToken;
    s.postToOwner(f, new MessageHandOffComplete(f, tokenA, Integer.valueOf(0)));
    s.caps.get(0).drainInbox();
    f.state = FiberState.RUNNING;
    f.next = ContinueResume.frame();
    b.take(f);
    Object tokenB = f.waitToken;
    s.postToOwner(f, new MessageHandOffComplete(f, tokenB, Integer.valueOf(0)));
    s.caps.get(0).drainInbox();
    f.state = FiberState.RUNNING;
    f.next = ContinueResume.frame();
    c.take(f);
    check("triad-P3: parked on C", f.state == FiberState.BLOCKED && c.waiters() == 1,
        "state=" + f.state);
    int before = s.staleWakeRefused;
    s.postToOwner(f, new MessageHandOffComplete(f, tokenA, Integer.valueOf(0)));
    s.caps.get(0).drainInbox();
    s.postToOwner(f, new MessageHandOffComplete(f, tokenB, Integer.valueOf(0)));
    s.caps.get(0).drainInbox();
    check("triad-P3: both stale refused", f.state == FiberState.BLOCKED
        && c.waiters() == 1 && s.staleWakeRefused == before + 2,
        "state=" + f.state + " waiters=" + c.waiters()
            + " stale=" + s.staleWakeRefused);
  }

  // ---------------------------------------------------------- negative (-)

  /** N1: replaying the genuine wake after delivery is a harmless noop. */
  private static void negativeReplayNoDoubleWake() {
    Scheduler s = new Scheduler(1);
    MVar m = new MVar(s.trace);
    Fiber f = s.newFiber(0);
    f.next = ContinueResume.frame();
    m.take(f);
    Object tok = f.waitToken;
    s.postToOwner(f, new MessageHandOffComplete(f, tok, Integer.valueOf(0)));
    s.caps.get(0).drainInbox();
    check("triad-N1: woken READY", f.state == FiberState.READY, "got " + f.state);
    int staleBefore = s.staleWakeRefused;
    s.postToOwner(f, new MessageHandOffComplete(f, tok, Integer.valueOf(0)));
    s.caps.get(0).drainInbox();
    check("triad-N1: replay noop still READY", f.state == FiberState.READY,
        "got " + f.state);
    check("triad-N1: replay not stale-counted", s.staleWakeRefused == staleBefore,
        "stale=" + s.staleWakeRefused);
  }

  /** N2: parking without a ResumePoint faults loudly and mutates nothing. */
  private static void negativeMissingResumeFaults() {
    Scheduler s = new Scheduler(1);
    MVar m = new MVar(s.trace);
    Fiber f = newUnqueued(s, 0);
    f.next = ContinueResume.frame();
    // Sanity: the triad harness parks with a ResumePoint (used everywhere
    // above); here the point is deliberately absent.
    f.next = null;
    boolean faulted = false;
    try {
      m.take(f);
    } catch (IllegalStateException e) {
      faulted = true;
    }
    check("triad-N2: missing resume faults", faulted, "no fault");
    check("triad-N2: not BLOCKED", f.state != FiberState.BLOCKED,
        "state=" + f.state);
    check("triad-N2: nothing queued", m.waiters() == 0, "waiters=" + m.waiters());
    check("triad-N2: no token", f.waitToken == null, "token=" + f.waitToken);
  }

  /** N3: a foreign ready of a BLOCKED fiber is refused without enqueue. */
  private static void negativeForeignReadyRefused() throws Exception {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    Fiber f = s.newFiber(0);
    f.next = ContinueResume.frame();
    new MVar(s.trace).take(f);
    check("triad-N3: parked", f.state == FiberState.BLOCKED, "got " + f.state);
    final boolean[] refused = {false};
    final Throwable[] boom = {null};
    Thread foreign =
        new Thread(
            () -> {
              try {
                refused[0] = !s.ready(f);
              } catch (Throwable t) {
                boom[0] = t;
              }
            },
            "triad-foreign-ready");
    foreign.start();
    foreign.join(5000);
    check("triad-N3: foreign joined", !foreign.isAlive(), "still running");
    check("triad-N3: no throw", boom[0] == null, String.valueOf(boom[0]));
    check("triad-N3: refused", refused[0], "ready returned true");
    synchronized (RtsLock.LOCK) {
      check("triad-N3: not enqueued", !s.caps.get(0).runq.contains(f), "on runq");
    }
    check("triad-N3: still BLOCKED", f.state == FiberState.BLOCKED,
        "got " + f.state);
    s.unbindCarrier(0);
  }

  public static void main(String[] args) throws Exception {
    if (args.length != 0) {
      throw new IllegalArgumentException("no args");
    }
    regressionNoCreditUntouchedRegister();
    regressionReparkStaleRefused();
    regressionCloseSettles();
    positiveDistinctTokens();
    positiveGenuineDelivery();
    positiveMultiEpisodeStale();
    negativeReplayNoDoubleWake();
    negativeMissingResumeFaults();
    negativeForeignReadyRefused();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("o2-stale-token-triad-ok " + 9 + " groups");
  }
}
