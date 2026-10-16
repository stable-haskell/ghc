// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.IOException;
import java.lang.reflect.Field;
import java.nio.ByteBuffer;
import java.nio.channels.ClosedChannelException;
import java.nio.channels.Pipe;
import java.nio.channels.Selector;
import java.nio.channels.spi.SelectorProvider;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Focused legs for the NioWait Blocker slice (Goal 0024
 * NIOWAIT-BLOCKER-ADOPTED): {@link NioWait.Registration} link/cancel/
 * afterWake exact {@code (fiber, token)} semantics, park validation refusal,
 * selection-before-post retention in traced service state, close
 * skip-settled/exact-once semantics, owner-apply detach exactness,
 * close/late-async/owner-close interplay, and the close/register and
 * double-close transport races — plus the preserved credit protocol
 * (two-credits/two-waiters, surplus drop, signal rollback) and idempotent
 * teardown.
 *
 * <p><b>RED-UNVERIFIED.</b> Source-only slice: the coordinator builds and
 * runs this check in the integration batch; no run result is claimed here.
 * No Haskell qualification is claimed either: there is NO production {@code
 * waitReadable}/{@code signal} caller and NO Main NIO idle-hold; stdin
 * wakeup exercises {@code FdWaitOps} only. Haskell mapping plus the idle
 * seam is separate integrator work.
 *
 * <p>Deterministic harness only: direct owner drain via {@link
 * Capability#drainInbox}, a real pipe observed through non-blocking {@code
 * selectNow} polls only; no wall-clock sleeps, no blocking selector waits.
 * The two transport-race legs (n18/n19) use two real threads each, but the
 * threads rendezvous only on owned {@link CountDownLatch} handshakes
 * constructed in the leg — no sleeps, no timeouts, no wall-clock, no timing
 * assumptions — and every assertion holds for whichever racer wins, so the
 * executed leg count is fixed. Style mirrors {@code TimerBlockerCheck}
 * ({@code ok}/{@code FAIL} lines, deterministic summary line, exit 1 on
 * failure).
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -cp <classes>
 * ghcjvm.rts.NioBlockerCheck}.
 */
public final class NioBlockerCheck {
  private NioBlockerCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
      System.out.println("ok " + name);
    } else {
      System.out.println("FAIL " + name + ": " + detail);
      FAILURES.add(name);
    }
  }

  private static long countTrace(Scheduler s, String line) {
    long n = 0;
    for (String t : s.trace) {
      if (line.equals(t)) {
        n++;
      }
    }
    return n;
  }

  private static long countTracePrefix(Scheduler s, String prefix) {
    long n = 0;
    for (String t : s.trace) {
      if (t.startsWith(prefix)) {
        n++;
      }
    }
    return n;
  }

  private static Fiber waiter(Scheduler s) {
    Fiber f = s.newFiber(0);
    f.next = ContinueResume.frame();
    return f;
  }

  /**
   * Service trace list that mirrors every line into the scheduler trace and
   * snapshots service-state retention at the {@code nio-ready} append —
   * which {@link NioWait#poll} emits under {@link RtsLock#LOCK} before any
   * wake post of that batch leaves the service. The snapshot therefore
   * observes retention with zero inbox delivery so far. No production hook;
   * single-threaded leg use only.
   */
  private static final class ReadyWatchTrace extends ArrayList<String> {
    private static final long serialVersionUID = 1L;
    private final transient Scheduler sched;
    private transient NioWait svc;
    private transient WaitEdge watched;
    private boolean readyObserved;
    private boolean retainedAtReady;
    private boolean inboxEmptyAtReady;

    private ReadyWatchTrace(Scheduler sched) {
      this.sched = sched;
    }

    @Override
    public boolean add(String line) {
      boolean ok = super.add(line);
      sched.trace.add(line);
      if ("nio-ready".equals(line) && svc != null && watched != null) {
        readyObserved = true;
        retainedAtReady = svc.waitEdges().contains(watched);
        inboxEmptyAtReady = sched.caps.get(0).inbox.isEmpty();
      }
      return ok;
    }
  }

  /** Test-only sink failing writes immediately (no latches, no threads). */
  private static final class FailFastSink extends Pipe.SinkChannel {
    final Pipe.SinkChannel delegate;

    FailFastSink(Pipe.SinkChannel delegate) {
      super(SelectorProvider.provider());
      this.delegate = delegate;
    }

    @Override
    public int write(ByteBuffer src) throws IOException {
      throw new IOException("injected fail-fast write failure");
    }

    @Override
    public long write(ByteBuffer[] srcs, int offset, int length) throws IOException {
      throw new IOException("injected fail-fast write failure");
    }

    @Override
    public long write(ByteBuffer[] srcs) throws IOException {
      throw new IOException("injected fail-fast write failure");
    }

    @Override
    protected void implCloseSelectableChannel() throws IOException {
      delegate.close();
    }

    @Override
    protected void implConfigureBlocking(boolean block) throws IOException {
      delegate.configureBlocking(block);
    }
  }

  /** Test-only pipe routing sink writes through {@link FailFastSink}. */
  private static final class FailFastPipe extends Pipe {
    final Pipe original;
    final FailFastSink sink;

    FailFastPipe(Pipe original) {
      this.original = original;
      this.sink = new FailFastSink(original.sink());
    }

    @Override
    public Pipe.SourceChannel source() {
      return original.source();
    }

    @Override
    public Pipe.SinkChannel sink() {
      return sink;
    }
  }

  /** Link binds the wait: Blocker identity, token, BLOCKED, dequeue, trace. */
  private static void parkLinksExact() throws Exception {
    Scheduler s = new Scheduler(1);
    try {
      NioWait nio = new NioWait(s.trace);
      try {
        Fiber f = waiter(s);
        NioWait.Registration reg = nio.waitReadable(f);
        WaitEdge edge = reg.edge;
        check("n1: blockedOn is the parked Registration-Blocker",
            f.blockedOn == reg && reg instanceof Blocker, "blockedOn=" + f.blockedOn);
        check("n1: token is the edge identity", f.waitToken == edge, "token=" + f.waitToken);
        check("n1: BLOCKED and dequeued",
            f.state == FiberState.BLOCKED && !s.caps.get(0).runq.contains(f),
            "state=" + f.state);
        check("n1: edge traced BLOCKED",
            nio.waitEdges().contains(edge) && edge.state() == WaitEdge.State.BLOCKED,
            "edges=" + nio.waitEdges());
        check("n1: nio is interruptible",
            reg.interruptibility() == Interruptibility.INTERRUPTIBLE, "" + reg.interruptibility());
      } finally {
        nio.close();
      }
    } finally {
      s.shutdown();
    }
  }

  /** Cancel exactness: foreign (fiber, token) reports LOST without effect. */
  private static void cancelExactIdentity() throws Exception {
    Scheduler s = new Scheduler(1);
    try {
      NioWait nio = new NioWait(s.trace);
      try {
        Fiber a = waiter(s);
        NioWait.Registration regA = nio.waitReadable(a);
        WaitEdge edgeA = regA.edge;
        Fiber b = waiter(s);
        NioWait.Registration regB = nio.waitReadable(b);
        WaitEdge edgeB = regB.edge;
        check("n2: foreign fiber LOST", regA.cancel(b, edgeA) == CancelResult.LOST, "");
        check("n2: foreign token LOST", regA.cancel(a, edgeB) == CancelResult.LOST, "");
        check("n2: null token LOST", regA.cancel(a, null) == CancelResult.LOST, "");
        check("n2: foreign cancels disturb nothing",
            a.state == FiberState.BLOCKED && a.blockedOn == regA && a.waitToken == edgeA
                && b.state == FiberState.BLOCKED && b.blockedOn == regB && b.waitToken == edgeB
                && nio.waitEdges().contains(edgeA) && nio.waitEdges().contains(edgeB),
            "a=" + a.state + " b=" + b.state);
        check("n2: exact cancel REMOVED",
            regA.cancel(a, edgeA) == CancelResult.REMOVED, "");
        check("n2: exact cancel unlinks service state",
            !nio.waitEdges().contains(edgeA) && edgeA.state() == WaitEdge.State.CANCELLED
                && nio.waitEdges().contains(edgeB),
            "edges=" + nio.waitEdges());
        check("n2: repeat exact cancel LOST (already settled)",
            regA.cancel(a, edgeA) == CancelResult.LOST, "");
      } finally {
        nio.close();
      }
    } finally {
      s.shutdown();
    }
  }

  /** Owner cancel of a live wait: REMOVED, then no completion, ever. */
  private static void liveCancelNoCompletion() throws Exception {
    Scheduler s = new Scheduler(1);
    try {
      NioWait nio = new NioWait(s.trace);
      try {
        Fiber a = waiter(s);
        nio.waitReadable(a);
        CancelResult r;
        synchronized (RtsLock.LOCK) {
          r = a.clearBlockForAsync();
        }
        check("n3: live owner cancel REMOVED", r == CancelResult.REMOVED, "got=" + r);
        check("n3: waiter detached",
            a.state == FiberState.READY && a.blockedOn == null && a.waitToken == null,
            "state=" + a.state);
        long postsBefore = countTracePrefix(s, "post ");
        nio.signal();
        int woke = nio.poll();
        check("n3: readiness selects nothing",
            woke == 0 && countTracePrefix(s, "post ") == postsBefore
                && !s.trace.contains("nio-ready"),
            "woke=" + woke + " trace=" + s.trace);
        nio.close();
        s.caps.get(0).drainInbox();
        check("n3: no close for the removed wait",
            a.pendingAsyncCount() == 0 && countTrace(s, "blocked-indef " + a.id) == 0,
            "pending=" + a.pendingAsyncSnapshot());
        check("n3: never requeued", !s.caps.get(0).runq.contains(a), "runq holds a stale fiber");
      } finally {
        nio.close();
      }
    } finally {
      s.shutdown();
    }
  }

  /** Readiness-then-cancel: cancel LOST, owner applies exactly once. */
  private static void readinessThenCancelLoses() throws Exception {
    Scheduler s = new Scheduler(1);
    try {
      NioWait nio = new NioWait(s.trace);
      try {
        Fiber a = waiter(s);
        WaitEdge edgeA = nio.waitReadable(a).edge;
        nio.signal();
        int woke = nio.poll();
        check("n4: selected", woke == 1 && edgeA.state() == WaitEdge.State.AWAKE,
            "woke=" + woke + " edgeA=" + edgeA.state());
        CancelResult r;
        synchronized (RtsLock.LOCK) {
          r = a.clearBlockForAsync();
        }
        check("n4: cancel-after-complete LOST", r == CancelResult.LOST, "got=" + r);
        check("n4: completion stays traced after LOST",
            a.state == FiberState.BLOCKED && a.waitToken == edgeA
                && nio.waitEdges().contains(edgeA),
            "state=" + a.state + " edges=" + nio.waitEdges());
        s.caps.get(0).drainInbox();
        check("n4: applied exactly once",
            a.state == FiberState.READY && a.blockedOn == null && a.waitToken == null
                && countTrace(s, "wakeup " + a.id) == 1,
            "state=" + a.state + " trace=" + s.trace);
        check("n4: applied completion pruned", !nio.waitEdges().contains(edgeA),
            "edges=" + nio.waitEdges());
        check("n4: no stale refusal", s.staleWakeRefused == 0,
            "stale=" + s.staleWakeRefused);
      } finally {
        nio.close();
      }
    } finally {
      s.shutdown();
    }
  }

  /** Park without a ResumePoint is refused with zero mutation. */
  private static void parkRefusedNoResume() throws Exception {
    Scheduler s = new Scheduler(1);
    try {
      NioWait nio = new NioWait(s.trace);
      try {
        Fiber v = waiter(s);
        nio.waitReadable(v);
        WaitEdge edgeV = (WaitEdge) v.waitToken;
        int edgesBefore = nio.waitEdges().size();
        Fiber f = s.newFiber(0);
        boolean threw = false;
        String message = null;
        try {
          nio.waitReadable(f);
        } catch (IllegalStateException expected) {
          threw = true;
          message = expected.getMessage();
        }
        check("n5: refused", threw, "parked an invalid fiber");
        check("n5: RC-2 refusal", message != null && message.contains("RC-2"), "msg=" + message);
        check("n5: runq unchanged", s.caps.get(0).runq.contains(f), "dequeued by refused park");
        check("n5: service registry unchanged",
            nio.waitEdges().size() == edgesBefore, "edges=" + nio.waitEdges());
        check("n5: fiber fields unchanged",
            f.blockedOn == null && f.waitToken == null && f.state == FiberState.RUNNING,
            "state=" + f.state);
        check("n5: bystander intact",
            v.state == FiberState.BLOCKED && v.waitToken == edgeV
                && nio.waitEdges().contains(edgeV),
            "state=" + v.state);
      } finally {
        nio.close();
      }
    } finally {
      s.shutdown();
    }
  }

  /** Park while not RUNNING is refused with zero mutation. */
  private static void parkRefusedNotRunning() throws Exception {
    Scheduler s = new Scheduler(1);
    try {
      NioWait nio = new NioWait(s.trace);
      try {
        Fiber f = waiter(s);
        synchronized (RtsLock.LOCK) {
          f.state = FiberState.READY;
        }
        int edgesBefore = nio.waitEdges().size();
        boolean threw = false;
        try {
          nio.waitReadable(f);
        } catch (IllegalStateException expected) {
          threw = true;
        }
        check("n6: refused", threw, "parked a non-RUNNING fiber");
        check("n6: runq unchanged", s.caps.get(0).runq.contains(f), "dequeued by refused park");
        check("n6: service registry unchanged",
            nio.waitEdges().size() == edgesBefore, "edges=" + nio.waitEdges());
        check("n6: fiber fields unchanged",
            f.blockedOn == null && f.waitToken == null && f.state == FiberState.READY,
            "state=" + f.state);
      } finally {
        nio.close();
      }
    } finally {
      s.shutdown();
    }
  }

  /**
   * Selection-before-post retention: the {@code nio-ready} trace append in
   * {@link NioWait#poll} runs under {@link RtsLock#LOCK} BEFORE the wake
   * post leaves the service, so the {@link ReadyWatchTrace} callback
   * observing that append proves the selected completion is already in
   * traced service state with zero inbox delivery so far (inbox observed
   * empty at the callback). Honest scope: after {@code poll} returns the
   * wake IS posted; this leg proves before-post rooting, not an unposted
   * steady state. The owner apply then prunes exactly F.
   */
  private static void selectedRetainedBeforePost() throws Exception {
    Scheduler s = new Scheduler(1);
    try {
      ReadyWatchTrace serviceTrace = new ReadyWatchTrace(s);
      NioWait nio = new NioWait(serviceTrace);
      try {
        serviceTrace.svc = nio;
        Fiber f = waiter(s);
        WaitEdge edgeF = nio.waitReadable(f).edge;
        serviceTrace.watched = edgeF;
        Fiber g = waiter(s);
        nio.waitReadable(g);
        WaitEdge edgeG = (WaitEdge) g.waitToken;
        nio.signal();
        int woke = nio.poll();
        check("n7: selected", woke == 1 && edgeF.state() == WaitEdge.State.AWAKE,
            "woke=" + woke + " edgeF=" + edgeF.state());
        check("n7: ready callback ran", serviceTrace.readyObserved, "no nio-ready observed");
        check("n7: retained at selection with inbox still empty",
            serviceTrace.retainedAtReady && serviceTrace.inboxEmptyAtReady,
            "retained=" + serviceTrace.retainedAtReady
                + " inboxEmpty=" + serviceTrace.inboxEmptyAtReady);
        check("n7: wake posted after return (honest scope)",
            countTracePrefix(s, "post MessageWakeup") == 1, "trace=" + s.trace);
        check("n7: retained in traced service state",
            nio.waitEdges().contains(edgeF) && nio.waitEdges().contains(edgeG),
            "edges=" + nio.waitEdges());
        s.caps.get(0).drainInbox();
        check("n7: owner apply prunes exactly F",
            f.state == FiberState.READY && !nio.waitEdges().contains(edgeF)
                && g.state == FiberState.BLOCKED && g.waitToken == edgeG
                && nio.waitEdges().contains(edgeG),
            "f=" + f.state + " g=" + g.state + " edges=" + nio.waitEdges());
      } finally {
        nio.close();
      }
    } finally {
      s.shutdown();
    }
  }

  /**
   * Public cancel retains the unapplied wake until the owner applies it; a
   * later readiness poll cannot reselect the settled wait.
   */
  private static void publicCancelRetainsUntilApply() throws Exception {
    Scheduler s = new Scheduler(1);
    try {
      NioWait nio = new NioWait(s.trace);
      try {
        Fiber f = waiter(s);
        NioWait.Registration reg = nio.waitReadable(f);
        WaitEdge edge = reg.edge;
        check("n8: public cancel succeeds", nio.cancel(reg), "returned false");
        check("n8: unapplied wake stays traced", nio.waitEdges().contains(edge),
            "edges=" + nio.waitEdges());
        check("n8: second cancel reports false", !nio.cancel(reg), "double cancel posted");
        nio.signal();
        int woke = nio.poll();
        check("n8: settled wait not reselected",
            woke == 0 && !s.trace.contains("nio-ready"), "woke=" + woke);
        s.caps.get(0).drainInbox();
        check("n8: wake applied once and pruned",
            f.state == FiberState.READY && f.blockedOn == null && f.waitToken == null
                && countTrace(s, "wakeup " + f.id) == 1 && !nio.waitEdges().contains(edge),
            "state=" + f.state + " trace=" + s.trace);
      } finally {
        nio.close();
      }
    } finally {
      s.shutdown();
    }
  }

  /** Close posts exactly one close per live wait and skips settled ones. */
  private static void closeSkipSettledExactOnce() throws Exception {
    Scheduler s = new Scheduler(1);
    try {
      NioWait nio = new NioWait(s.trace);
      try {
        Fiber b = waiter(s);
        nio.waitReadable(b);
        Fiber c = waiter(s);
        nio.waitReadable(c);
        WaitEdge edgeC = (WaitEdge) c.waitToken;
        Fiber a = waiter(s);
        nio.waitReadable(a);
        WaitEdge edgeA = (WaitEdge) a.waitToken;
        synchronized (RtsLock.LOCK) {
          b.clearBlockForAsync();
        }
        nio.signal();
        int woke = nio.poll();
        check("n9: readiness selects C", woke == 1 && edgeC.state() == WaitEdge.State.AWAKE,
            "woke=" + woke + " edgeC=" + edgeC.state());
        nio.close();
        check("n9: exactly one close posted",
            countTracePrefix(s, "post MessageBlockedIndefinitely") == 1, "trace=" + s.trace);
        check("n9: live close stays traced until owner apply",
            nio.waitEdges().contains(edgeA), "edges=" + nio.waitEdges());
        nio.close();
        check("n9: second close posts nothing more",
            countTracePrefix(s, "post MessageBlockedIndefinitely") == 1, "trace=" + s.trace);
        s.caps.get(0).drainInbox();
        List<AsyncReq> pendingA = a.pendingAsyncSnapshot();
        check("n9: A settled exactly once",
            pendingA.size() == 1
                && HsException.RESOURCE_CLOSED.equals(pendingA.get(0).exception.tag())
                && countTrace(s, "blocked-indef " + a.id) == 1,
            "pending=" + pendingA + " trace=" + s.trace);
        check("n9: A detached and pruned",
            a.state == FiberState.READY && a.blockedOn == null && a.waitToken == null
                && !nio.waitEdges().contains(edgeA),
            "state=" + a.state + " edges=" + nio.waitEdges());
        check("n9: selected C woken without a close",
            c.state == FiberState.READY && c.pendingAsyncCount() == 0
                && countTrace(s, "wakeup " + c.id) == 1,
            "state=" + c.state + " pending=" + c.pendingAsyncSnapshot());
        check("n9: removed B untouched",
            b.state == FiberState.READY && b.pendingAsyncCount() == 0
                && !s.caps.get(0).runq.contains(b),
            "state=" + b.state);
        check("n9: no stale refusal", s.staleWakeRefused == 0,
            "stale=" + s.staleWakeRefused);
      } finally {
        nio.close();
      }
    } finally {
      s.shutdown();
    }
  }

  /**
   * afterWake prunes exactly (fiber, token); foreign identities no-op — all
   * driven through genuine owner application ({@code postToOwner} plus
   * {@code drainInbox}), never by calling the hook by hand on a BLOCKED
   * fiber.
   */
  private static void afterWakeExact() throws Exception {
    Scheduler s = new Scheduler(1);
    try {
      NioWait nio = new NioWait(s.trace);
      try {
        Fiber a = waiter(s);
        WaitEdge edgeA = nio.waitReadable(a).edge;
        Fiber b = waiter(s);
        WaitEdge edgeB = nio.waitReadable(b).edge;
        s.postToOwner(a, new MessageWakeup(a, edgeB));
        s.postToOwner(b, new MessageWakeup(b, edgeA));
        s.caps.get(0).drainInbox();
        check("n10: foreign deliveries refused stale",
            countTrace(s, "wakeup-stale " + a.id) == 1
                && countTrace(s, "wakeup-stale " + b.id) == 1
                && s.staleWakeRefused == 2,
            "trace=" + s.trace + " stale=" + s.staleWakeRefused);
        check("n10: foreign afterWake prunes nothing",
            nio.waitEdges().contains(edgeA) && nio.waitEdges().contains(edgeB)
                && a.state == FiberState.BLOCKED && a.waitToken == edgeA
                && b.state == FiberState.BLOCKED && b.waitToken == edgeB
                && edgeA.state() == WaitEdge.State.BLOCKED
                && edgeB.state() == WaitEdge.State.BLOCKED,
            "edges=" + nio.waitEdges());
        nio.signal();
        int woke = nio.poll();
        check("n10: readiness selects A", woke == 1 && edgeA.state() == WaitEdge.State.AWAKE,
            "woke=" + woke + " edgeA=" + edgeA.state());
        s.caps.get(0).drainInbox();
        check("n10: exact readiness applies once and prunes exactly A",
            a.state == FiberState.READY && a.blockedOn == null && a.waitToken == null
                && s.caps.get(0).runq.contains(a)
                && countTrace(s, "wakeup " + a.id) == 1
                && !nio.waitEdges().contains(edgeA)
                && b.state == FiberState.BLOCKED && b.waitToken == edgeB
                && nio.waitEdges().contains(edgeB)
                && s.staleWakeRefused == 2,
            "a=" + a.state + " b=" + b.state + " trace=" + s.trace);
        s.postToOwner(a, new MessageWakeup(a, edgeA));
        s.caps.get(0).drainInbox();
        check("n10: replayed exact wake no-ops without a second apply",
            countTrace(s, "wakeup " + a.id) == 1
                && countTrace(s, "wakeup-noop " + a.id + " state=READY") == 1
                && s.staleWakeRefused == 2
                && a.state == FiberState.READY,
            "trace=" + s.trace);
      } finally {
        nio.close();
      }
    } finally {
      s.shutdown();
    }
  }

  /** Owner close-apply detaches exactly; a stray re-close no-ops. */
  private static void closeApplyDetachesExact() throws Exception {
    Scheduler s = new Scheduler(1);
    try {
      NioWait nio = new NioWait(s.trace);
      try {
        Fiber a = waiter(s);
        NioWait.Registration regA = nio.waitReadable(a);
        WaitEdge edgeA = regA.edge;
        nio.close();
        s.caps.get(0).drainInbox();
        check("n11: close detached exactly",
            a.state == FiberState.READY && a.blockedOn == null && a.waitToken == null
                && a.pendingAsyncCount() == 1 && !nio.waitEdges().contains(edgeA),
            "state=" + a.state + " edges=" + nio.waitEdges());
        check("n11: post-apply cancel LOST", regA.cancel(a, edgeA) == CancelResult.LOST, "");
        s.postToOwner(a,
            new MessageBlockedIndefinitely(
                a, new HsException(HsException.RESOURCE_CLOSED, null), edgeA));
        s.caps.get(0).drainInbox();
        check("n11: stray re-close no-ops without a second settlement",
            a.pendingAsyncCount() == 1 && countTrace(s, "blocked-indef " + a.id) == 1
                && s.staleWakeRefused == 0,
            "pending=" + a.pendingAsyncSnapshot() + " trace=" + s.trace);
      } finally {
        nio.close();
      }
    } finally {
      s.shutdown();
    }
  }

  /** Direct-constructed (orphan) registrations degrade without throwing. */
  private static void orphanDegrades() {
    Scheduler s = new Scheduler(1);
    try {
      Fiber f = s.newFiber(0);
      WaitEdge e = new WaitEdge(
          WaitEdge.Kind.NIO, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, null, f, 7L);
      NioWait.Registration orphan = new NioWait.Registration(7, f, e);
      check("n12: orphan cancel LOST",
          orphan.cancel(f, e) == CancelResult.LOST, "");
      orphan.afterWake(f, e);
      check("n12: orphan afterWake no-ops", true, "");
      check("n12: orphan declares interruptible",
          orphan.interruptibility() == Interruptibility.INTERRUPTIBLE, "");
    } finally {
      s.shutdown();
    }
  }

  /**
   * Close/late-async/owner-close interplay: a close-selected close survives
   * a before-owner late-async cancel (LOST, wait plus service root
   * retained), a readiness poll after close cannot reselect it, the owner
   * close then clears both with exactly-once injection, and a replayed
   * close is inert.
   */
  private static void closeLateAsyncOwnerClose() throws Exception {
    Scheduler s = new Scheduler(1);
    try {
      NioWait nio = new NioWait(s.trace);
      try {
        Fiber a = waiter(s);
        NioWait.Registration regA = nio.waitReadable(a);
        WaitEdge edgeA = regA.edge;
        nio.close();
        check("n13: one close posted",
            countTracePrefix(s, "post MessageBlockedIndefinitely") == 1, "trace=" + s.trace);
        check("n13: selected close settles the edge",
            edgeA.state() == WaitEdge.State.CANCELLED, "edgeA=" + edgeA.state());
        int woke = nio.poll();
        check("n13: poll after close reselects nothing",
            woke == 0 && !s.trace.contains("nio-ready"), "woke=" + woke);
        CancelResult r;
        synchronized (RtsLock.LOCK) {
          r = a.clearBlockForAsync();
        }
        check("n13: late-async cancel LOST", r == CancelResult.LOST, "got=" + r);
        check("n13: wait retained for the owner",
            a.state == FiberState.BLOCKED && a.blockedOn == regA && a.waitToken == edgeA,
            "state=" + a.state + " blockedOn=" + a.blockedOn);
        check("n13: service root retained",
            nio.waitEdges().contains(edgeA), "edges=" + nio.waitEdges());
        s.caps.get(0).drainInbox();
        List<AsyncReq> pendingA = a.pendingAsyncSnapshot();
        check("n13: owner close injects exactly once",
            pendingA.size() == 1
                && HsException.RESOURCE_CLOSED.equals(pendingA.get(0).exception.tag())
                && countTrace(s, "blocked-indef " + a.id) == 1,
            "pending=" + pendingA + " trace=" + s.trace);
        check("n13: owner close clears wait and root",
            a.state == FiberState.READY && a.blockedOn == null && a.waitToken == null
                && !nio.waitEdges().contains(edgeA),
            "state=" + a.state + " edges=" + nio.waitEdges());
        s.postToOwner(a,
            new MessageBlockedIndefinitely(
                a, new HsException(HsException.RESOURCE_CLOSED, null), edgeA));
        s.caps.get(0).drainInbox();
        check("n13: replayed close inert",
            a.pendingAsyncCount() == 1 && countTrace(s, "blocked-indef " + a.id) == 1
                && a.state == FiberState.READY && a.blockedOn == null && a.waitToken == null
                && !nio.waitEdges().contains(edgeA) && s.staleWakeRefused == 0,
            "pending=" + a.pendingAsyncSnapshot() + " trace=" + s.trace
                + " stale=" + s.staleWakeRefused);
      } finally {
        nio.close();
      }
    } finally {
      s.shutdown();
    }
  }

  /** Two waiters plus two signals: both wake; no lost wake. */
  private static void twoCreditsTwoWaiters() throws Exception {
    Scheduler s = new Scheduler(1);
    try {
      NioWait nio = new NioWait(s.trace);
      try {
        Fiber a = waiter(s);
        Fiber b = waiter(s);
        nio.waitReadable(a);
        nio.waitReadable(b);
        check("n14: both parked",
            a.state == FiberState.BLOCKED && b.state == FiberState.BLOCKED,
            "a=" + a.state + " b=" + b.state);
        nio.signal();
        nio.signal();
        int woke = nio.poll();
        s.caps.get(0).drainInbox();
        check("n14: poll wakes both", woke == 2, "woke=" + woke);
        check("n14: waiter A READY",
            a.state == FiberState.READY && a.blockedOn == null,
            "state=" + a.state + " blockedOn=" + a.blockedOn);
        check("n14: waiter B READY (no lost wake)",
            b.state == FiberState.READY && b.blockedOn == null,
            "state=" + b.state + " blockedOn=" + b.blockedOn);
        check("n14: no traced edges left", nio.waitEdges().isEmpty(), "" + nio.waitEdges().size());
        int woke2 = nio.poll();
        check("n14: no phantom second batch", woke2 == 0, "woke2=" + woke2);
      } finally {
        nio.close();
      }
    } finally {
      s.shutdown();
    }
  }

  /** Surplus credit is dropped: a later park inherits no wake (Decision 1). */
  private static void surplusDropped() throws Exception {
    Scheduler s = new Scheduler(1);
    try {
      NioWait nio = new NioWait(s.trace);
      try {
        Fiber a = waiter(s);
        nio.waitReadable(a);
        nio.signal();
        nio.signal();
        int woke = nio.poll();
        check("n15: poll wakes the single waiter once", woke == 1, "woke=" + woke);
        s.caps.get(0).drainInbox();
        check("n15: waiter READY", a.state == FiberState.READY && a.blockedOn == null,
            "state=" + a.state);
        Fiber c = waiter(s);
        nio.waitReadable(c);
        WaitEdge edgeC = (WaitEdge) c.waitToken;
        int woke2 = nio.poll();
        check("n15: later park inherits nothing",
            woke2 == 0 && c.state == FiberState.BLOCKED && c.waitToken == edgeC
                && edgeC.state() == WaitEdge.State.BLOCKED,
            "woke2=" + woke2 + " state=" + c.state);
        check("n15: only the live wait is traced",
            nio.waitEdges().size() == 1 && nio.waitEdges().contains(edgeC),
            "edges=" + nio.waitEdges());
      } finally {
        nio.close();
      }
    } finally {
      s.shutdown();
    }
  }

  /**
   * A signal whose pipe write fails rolls its credit back: the counter
   * shows no leak, the waiter stays parked, and the next good signal wakes
   * it. Single-threaded and deterministic; the threaded consume/rollback
   * interleave stays covered by EventRepairCheck.
   */
  private static void rollbackDeterministic() throws Exception {
    Scheduler s = new Scheduler(1);
    try {
      NioWait nio = new NioWait(s.trace);
      try {
        Fiber a = waiter(s);
        nio.waitReadable(a);
        WaitEdge edgeA = (WaitEdge) a.waitToken;
        Field pipeField = NioWait.class.getDeclaredField("pipe");
        pipeField.setAccessible(true);
        Pipe original = (Pipe) pipeField.get(nio);
        pipeField.set(nio, new FailFastPipe(original));
        Field countField = NioWait.class.getDeclaredField("pendingSignals");
        countField.setAccessible(true);
        AtomicInteger count = (AtomicInteger) countField.get(nio);
        boolean threw = false;
        try {
          nio.signal();
        } catch (IOException expected) {
          threw = true;
        }
        check("n16: failing signal still throws", threw, "no IOException");
        check("n16: credit rolled back", count.get() == 0, "count=" + count.get());
        check("n16: waiter stays parked",
            a.state == FiberState.BLOCKED && a.waitToken == edgeA
                && edgeA.state() == WaitEdge.State.BLOCKED,
            "state=" + a.state);
        pipeField.set(nio, original);
        nio.signal();
        int woke = nio.poll();
        s.caps.get(0).drainInbox();
        check("n16: next good signal wakes the waiter",
            woke == 1 && a.state == FiberState.READY && a.blockedOn == null,
            "woke=" + woke + " state=" + a.state);
        check("n16: counter settled at zero", count.get() == 0, "count=" + count.get());
      } finally {
        nio.close();
      }
    } finally {
      s.shutdown();
    }
  }

  /** Teardown: silent empty close, idempotent close, post-close park refusal. */
  private static void teardownIdempotent() throws Exception {
    Scheduler s = new Scheduler(1);
    try {
      NioWait nio = new NioWait(s.trace);
      try {
        nio.close();
        check("n17: empty close posts nothing",
            countTracePrefix(s, "post ") == 0, "trace=" + s.trace);
        nio.close();
        check("n17: second close posts nothing more",
            countTracePrefix(s, "post ") == 0, "trace=" + s.trace);
        Fiber f = waiter(s);
        boolean threw = false;
        try {
          nio.waitReadable(f);
        } catch (ClosedChannelException expected) {
          threw = true;
        }
        check("n17: park after close refused", threw, "parked on a closed service");
        check("n17: refused fiber untouched",
            f.state == FiberState.RUNNING && f.blockedOn == null && f.waitToken == null
                && s.caps.get(0).runq.contains(f),
            "state=" + f.state);
        check("n17: no traced edges", nio.waitEdges().isEmpty(), "edges=" + nio.waitEdges());
      } finally {
        nio.close();
      }
    } finally {
      s.shutdown();
    }
  }

  /**
   * Close/register race (F1): a park races a close from a start gate —
   * rendezvous only on owned latches, no sleeps, no timeouts, no
   * wall-clock. Whichever wins, the contract holds: the park either links
   * before close selection (and is picked up exactly once) or refuses with
   * exactly the checked {@link ClosedChannelException} — never an
   * unchecked escape, never a stranded waiter. The cap stays unbound (no
   * carrier), so the worker park takes the same unbound path as the
   * single-threaded legs. Every assertion is branch-explicit, so the
   * executed leg count is fixed whichever racer wins.
   */
  private static void closeDuringRegisterRace() throws Exception {
    Scheduler s = new Scheduler(1);
    try {
      NioWait nio = new NioWait(s.trace);
      try {
        Fiber f = waiter(s);
        CountDownLatch ready = new CountDownLatch(2);
        CountDownLatch gate = new CountDownLatch(1);
        CountDownLatch done = new CountDownLatch(2);
        AtomicReference<NioWait.Registration> parked = new AtomicReference<>();
        AtomicReference<Throwable> parkThrown = new AtomicReference<>();
        AtomicReference<Throwable> closeThrown = new AtomicReference<>();
        Thread parker =
            new Thread(
                () -> {
                  ready.countDown();
                  try {
                    gate.await();
                    try {
                      parked.set(nio.waitReadable(f));
                    } catch (Throwable t) {
                      parkThrown.set(t);
                    }
                  } catch (InterruptedException e) {
                    parkThrown.set(e);
                  } finally {
                    done.countDown();
                  }
                },
                "nioblocker-n18-parker");
        Thread closer =
            new Thread(
                () -> {
                  ready.countDown();
                  try {
                    gate.await();
                    try {
                      nio.close();
                    } catch (Throwable t) {
                      closeThrown.set(t);
                    }
                  } catch (InterruptedException e) {
                    closeThrown.set(e);
                  } finally {
                    done.countDown();
                  }
                },
                "nioblocker-n18-closer");
        parker.start();
        closer.start();
        ready.await();
        gate.countDown();
        done.await();
        parker.join();
        closer.join();
        check("n18: workers terminated (no leaked threads)",
            !parker.isAlive() && !closer.isAlive(), "still alive");
        check("n18: closer silent", closeThrown.get() == null, "" + closeThrown.get());
        NioWait.Registration reg = parked.get();
        Throwable pt = parkThrown.get();
        boolean linked = reg != null;
        check("n18: park outcome exclusive (linked xor refused)",
            linked == (pt == null), "reg=" + reg + " thrown=" + pt);
        check("n18: refusal is exactly the checked shape",
            pt == null || pt.getClass() == ClosedChannelException.class, "" + pt);
        WaitEdge edge = linked ? reg.edge : null;
        check("n18: linked wait picked up by close",
            !linked
                || (f.state == FiberState.BLOCKED && f.blockedOn == reg && f.waitToken == edge
                    && edge.state() == WaitEdge.State.CANCELLED),
            "state=" + f.state + " edge=" + (edge == null ? null : edge.state()));
        check("n18: refused fiber untouched",
            linked
                || (f.state == FiberState.RUNNING && f.blockedOn == null && f.waitToken == null
                    && s.caps.get(0).runq.contains(f)),
            "state=" + f.state);
        check("n18: close posted iff linked",
            countTracePrefix(s, "post MessageBlockedIndefinitely") == (linked ? 1 : 0),
            "trace=" + s.trace);
        check("n18: traced state matches outcome",
            linked ? nio.waitEdges().contains(edge) : nio.waitEdges().isEmpty(),
            "edges=" + nio.waitEdges());
        s.caps.get(0).drainInbox();
        List<AsyncReq> pending = f.pendingAsyncSnapshot();
        check("n18: owner close applies exactly once iff linked",
            linked
                ? (pending.size() == 1
                    && HsException.RESOURCE_CLOSED.equals(pending.get(0).exception.tag())
                    && countTrace(s, "blocked-indef " + f.id) == 1)
                : (pending.isEmpty() && countTrace(s, "blocked-indef " + f.id) == 0),
            "pending=" + pending + " trace=" + s.trace);
        check("n18: final fiber state matches outcome",
            linked
                ? (f.state == FiberState.READY && f.blockedOn == null && f.waitToken == null)
                : (f.state == FiberState.RUNNING && f.blockedOn == null && f.waitToken == null
                    && s.caps.get(0).runq.contains(f)),
            "state=" + f.state);
        check("n18: traced edges empty after drain",
            nio.waitEdges().isEmpty(), "edges=" + nio.waitEdges());
        check("n18: no stale refusal", s.staleWakeRefused == 0,
            "stale=" + s.staleWakeRefused);
        Throwable secondThrown = null;
        try {
          nio.close();
        } catch (Throwable t) {
          secondThrown = t;
        }
        check("n18: second close silent", secondThrown == null, "" + secondThrown);
        check("n18: second close posts nothing more",
            countTracePrefix(s, "post MessageBlockedIndefinitely") == (linked ? 1 : 0),
            "trace=" + s.trace);
        Field selField = NioWait.class.getDeclaredField("selector");
        selField.setAccessible(true);
        Selector sel = (Selector) selField.get(nio);
        check("n18: selector torn down (no leaked selector)", !sel.isOpen(), "still open");
        Field keyField = NioWait.class.getDeclaredField("sourceKey");
        keyField.setAccessible(true);
        check("n18: sourceKey nulled exactly once", keyField.get(nio) == null, "still set");
      } finally {
        nio.close();
      }
    } finally {
      s.shutdown();
    }
  }

  /**
   * Double-close race (F2): one waiter is parked deterministically on the
   * owner — so a live wait and a registered source key both exist at race
   * start — then two closers race from a start gate: rendezvous only on
   * owned latches, no sleeps, no timeouts, no wall-clock. Exactly one
   * close posts, both closes return silently, teardown runs once, and the
   * owner apply detaches exactly.
   */
  private static void doubleCloseRace() throws Exception {
    Scheduler s = new Scheduler(1);
    try {
      NioWait nio = new NioWait(s.trace);
      try {
        Fiber a = waiter(s);
        NioWait.Registration regA = nio.waitReadable(a);
        WaitEdge edgeA = regA.edge;
        CountDownLatch ready = new CountDownLatch(2);
        CountDownLatch gate = new CountDownLatch(1);
        CountDownLatch done = new CountDownLatch(2);
        AtomicReference<Throwable> thrown1 = new AtomicReference<>();
        AtomicReference<Throwable> thrown2 = new AtomicReference<>();
        Thread closer1 =
            new Thread(
                () -> {
                  ready.countDown();
                  try {
                    gate.await();
                    try {
                      nio.close();
                    } catch (Throwable t) {
                      thrown1.set(t);
                    }
                  } catch (InterruptedException e) {
                    thrown1.set(e);
                  } finally {
                    done.countDown();
                  }
                },
                "nioblocker-n19-closer1");
        Thread closer2 =
            new Thread(
                () -> {
                  ready.countDown();
                  try {
                    gate.await();
                    try {
                      nio.close();
                    } catch (Throwable t) {
                      thrown2.set(t);
                    }
                  } catch (InterruptedException e) {
                    thrown2.set(e);
                  } finally {
                    done.countDown();
                  }
                },
                "nioblocker-n19-closer2");
        closer1.start();
        closer2.start();
        ready.await();
        gate.countDown();
        done.await();
        closer1.join();
        closer2.join();
        check("n19: workers terminated (no leaked threads)",
            !closer1.isAlive() && !closer2.isAlive(), "still alive");
        check("n19: first closer silent", thrown1.get() == null, "" + thrown1.get());
        check("n19: second closer silent", thrown2.get() == null, "" + thrown2.get());
        check("n19: exactly one close posted",
            countTracePrefix(s, "post MessageBlockedIndefinitely") == 1, "trace=" + s.trace);
        check("n19: wait retained for the owner",
            a.state == FiberState.BLOCKED && a.blockedOn == regA && a.waitToken == edgeA
                && edgeA.state() == WaitEdge.State.CANCELLED,
            "state=" + a.state + " edge=" + edgeA.state());
        check("n19: selected close retained until owner apply",
            nio.waitEdges().contains(edgeA), "edges=" + nio.waitEdges());
        Throwable thirdThrown = null;
        try {
          nio.close();
        } catch (Throwable t) {
          thirdThrown = t;
        }
        check("n19: third close silent", thirdThrown == null, "" + thirdThrown);
        check("n19: third close posts nothing more",
            countTracePrefix(s, "post MessageBlockedIndefinitely") == 1, "trace=" + s.trace);
        s.caps.get(0).drainInbox();
        List<AsyncReq> pendingA = a.pendingAsyncSnapshot();
        check("n19: owner close applies exactly once",
            pendingA.size() == 1
                && HsException.RESOURCE_CLOSED.equals(pendingA.get(0).exception.tag())
                && countTrace(s, "blocked-indef " + a.id) == 1,
            "pending=" + pendingA + " trace=" + s.trace);
        check("n19: owner apply detaches and prunes",
            a.state == FiberState.READY && a.blockedOn == null && a.waitToken == null
                && nio.waitEdges().isEmpty(),
            "state=" + a.state + " edges=" + nio.waitEdges());
        check("n19: no stale refusal", s.staleWakeRefused == 0,
            "stale=" + s.staleWakeRefused);
        Field selField = NioWait.class.getDeclaredField("selector");
        selField.setAccessible(true);
        Selector sel = (Selector) selField.get(nio);
        check("n19: selector torn down (no leaked selector)", !sel.isOpen(), "still open");
        Field keyField = NioWait.class.getDeclaredField("sourceKey");
        keyField.setAccessible(true);
        check("n19: sourceKey nulled exactly once", keyField.get(nio) == null, "still set");
      } finally {
        nio.close();
      }
    } finally {
      s.shutdown();
    }
  }

  public static void main(String[] args) throws Exception {
    if (args.length != 0) {
      throw new IllegalArgumentException("no args");
    }
    parkLinksExact();
    cancelExactIdentity();
    liveCancelNoCompletion();
    readinessThenCancelLoses();
    parkRefusedNoResume();
    parkRefusedNotRunning();
    selectedRetainedBeforePost();
    publicCancelRetainsUntilApply();
    closeSkipSettledExactOnce();
    afterWakeExact();
    closeApplyDetachesExact();
    orphanDegrades();
    closeLateAsyncOwnerClose();
    twoCreditsTwoWaiters();
    surplusDropped();
    rollbackDeterministic();
    teardownIdempotent();
    closeDuringRegisterRace();
    doubleCloseRace();
    System.out.println("nioblocker-checks " + passed + " passed, " + FAILURES.size() + " failed");
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }
}
