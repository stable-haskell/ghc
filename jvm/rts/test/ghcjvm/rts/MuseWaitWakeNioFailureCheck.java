// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.IOException;
import java.nio.channels.ClosedChannelException;
import java.nio.channels.Pipe;
import java.nio.channels.Selector;
import java.util.ArrayList;
import java.util.List;

/**
 * D005 regression: a terminal transport {@link IOException} in {@link
 * NioWait#poll} fails the service closed and rethrows — never successful
 * readiness, never a stranded waiter.
 *
 * <p>Deterministic per-instance fault injection through the existing
 * acquisition seam plus the test-only {@code SelectNowFault} constructor
 * seam (final per-instance field, null on every production path; no global
 * or mutable hook). Two waiters are parked on real transport, one poll
 * throws the injected failure, and the leg asserts: the original exception
 * is preserved and rethrown, every live waiter holds exactly one
 * exact-token {@code RESOURCE_CLOSED} close (one winner each, no readiness
 * wake), blockedOn is never cleared by the service, selected-unapplied
 * roots stay traced until owner apply, late cancel reports LOST, repeated
 * poll returns 0, repeated close and replayed closes post nothing, and the
 * traced roots drain to empty (no leak). A no-fault control leg proves the
 * readiness path still succeeds.
 *
 * <p>Source-only check (host hold: EXECUTION UNRUN). Single-threaded owner
 * discipline throughout (main thread, unbound carrier — the {@link
 * NioStaleCloseRegressionCheck} precedent); no sleeps, no worker threads,
 * no reflection, no production hooks beyond the constructor seam.
 */
public final class MuseWaitWakeNioFailureCheck {
  private MuseWaitWakeNioFailureCheck() {}

  private static final String INJECTED_MESSAGE = "muse-d005-injected-transport-failure";

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
      System.out.println("ok " + name);
    } else {
      FAILURES.add(name);
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  /** Minimal materialized return point; this harness never dispatches it. */
  private static final class Resume extends Code implements ResumePoint {
    private final Info frame =
        Info.block(this, 0, Abi.RETURN_POINT, "<muse-nio-failure-resume>", 0, 1, 1, 1);

    @Override
    public Info info() {
      return frame;
    }

    @Override
    public Info info(int label) {
      return frame;
    }

    @Override
    public int run(int label, Fiber fiber) {
      return Abi.RETURN;
    }
  }

  private static Fiber newWaiter(Scheduler scheduler) {
    Fiber fiber = scheduler.newFiber(0);
    Resume resume = new Resume();
    fiber.pushW(0x123456789abcdefL);
    fiber.pushR(new Object());
    fiber.pushInfo(resume.info());
    fiber.next = resume.info();
    return fiber;
  }

  private static List<Fiber> runQueue(Capability owner) {
    synchronized (RtsLock.LOCK) {
      return List.copyOf(owner.runq);
    }
  }

  private static boolean parked(Fiber fiber, Object blocker, Object token) {
    return fiber.state == FiberState.BLOCKED && fiber.blockedOn == blocker
        && fiber.waitToken == token && fiber.pendingAsyncCount() == 0;
  }

  private static long traceCount(List<String> trace, String entry) {
    synchronized (trace) {
      long n = 0;
      for (String s : trace) {
        if (entry.equals(s)) {
          n++;
        }
      }
      return n;
    }
  }

  private static NioWait faultyService(List<String> trace) throws IOException {
    return new NioWait(
        trace,
        Selector::open,
        Pipe::open,
        selector -> {
          throw new IOException(INJECTED_MESSAGE);
        });
  }

  /**
   * Terminal selectNow failure with two pending waiters: poll rethrows the
   * original, both waiters hold exactly one exact-token close each, owner
   * drain readies both exactly once, repeats and replays post nothing, and
   * no traced root leaks.
   */
  private static void transportFailureFailsClosed() throws IOException {
    Scheduler scheduler = new Scheduler(1);
    NioWait nio = null;
    try {
      nio = faultyService(scheduler.trace);
      Capability owner = scheduler.caps.get(0);
      Fiber first = newWaiter(scheduler);
      Fiber second = newWaiter(scheduler);
      NioWait.Registration regFirst = nio.waitReadable(first);
      NioWait.Registration regSecond = nio.waitReadable(second);
      Object tokenFirst = first.waitToken;
      Object tokenSecond = second.waitToken;

      IOException thrown = null;
      try {
        nio.poll();
      } catch (IOException e) {
        thrown = e;
      }
      check(
          "muse-niofault-rethrows-original",
          thrown != null && INJECTED_MESSAGE.equals(thrown.getMessage()),
          "thrown=" + thrown);

      // Service failure, never readiness: no wake selected, no wake posted.
      check(
          "muse-niofault-no-readiness",
          traceCount(scheduler.trace, "nio-ready") == 0
              && traceCount(scheduler.trace, "nio-close") == 1,
          scheduler.trace.toString());

      // BlockedOn is never cleared by the service (Decision 2); both waiters
      // stay parked on their registrations with live tokens.
      check(
          "muse-niofault-waiters-stay-parked",
          parked(first, regFirst, tokenFirst) && parked(second, regSecond, tokenSecond),
          "first=" + first.state + " second=" + second.state);

      // Selected-unapplied roots stay traced until owner apply: both edges
      // retained (close selection settles them CANCELLED, never prunes).
      check(
          "muse-niofault-roots-retained",
          nio.waitEdges().size() == 2,
          "edges=" + nio.waitEdges());

      // Exactly one close per waiter, exact tokens, nothing else in flight.
      List<Message> inbox;
      synchronized (RtsLock.LOCK) {
        inbox = List.copyOf(owner.inbox);
      }
      boolean inboxExact =
          inbox.size() == 2
              && inbox.get(0) instanceof MessageBlockedIndefinitely closeFirst
              && closeFirst.target() == first
              && HsException.RESOURCE_CLOSED.equals(closeFirst.exception().tag())
              && closeFirst.token() == tokenFirst
              && inbox.get(1) instanceof MessageBlockedIndefinitely closeSecond
              && closeSecond.target() == second
              && HsException.RESOURCE_CLOSED.equals(closeSecond.exception().tag())
              && closeSecond.token() == tokenSecond;
      check("muse-niofault-one-exact-close-each", inboxExact, "inbox=" + inbox);

      // The service is closed: repeated poll reports no events, a fresh park
      // is refused, and a late cancel of a settled wait reports LOST.
      check("muse-niofault-repeat-poll-zero", nio.poll() == 0, "repeat poll");
      boolean refused = false;
      try {
        nio.waitReadable(newWaiter(scheduler));
      } catch (ClosedChannelException expected) {
        refused = true;
      }
      check("muse-niofault-fresh-park-refused", refused, "park after failure");
      check(
          "muse-niofault-late-cancel-lost",
          regFirst.cancel(first, tokenFirst) == CancelResult.LOST,
          "cancel of settled wait");

      // Owner drain applies each close exactly once: detached, queued once,
      // exactly one RESOURCE_CLOSED async each.
      Message closeFirst;
      Message closeSecond;
      synchronized (RtsLock.LOCK) {
        closeFirst = owner.inbox.pollFirst();
        closeSecond = owner.inbox.pollFirst();
      }
      scheduler.postToOwner(first, closeFirst);
      scheduler.postToOwner(second, closeSecond);
      owner.drainInbox();
      List<AsyncReq> asyncFirst = first.pendingAsyncSnapshot();
      List<AsyncReq> asyncSecond = second.pendingAsyncSnapshot();
      check(
          "muse-niofault-owner-readies-both-once",
          first.state == FiberState.READY && first.blockedOn == null
              && first.waitToken == null
              && second.state == FiberState.READY && second.blockedOn == null
              && second.waitToken == null
              && asyncFirst.size() == 1
              && HsException.RESOURCE_CLOSED.equals(asyncFirst.get(0).exception.tag())
              && asyncSecond.size() == 1
              && HsException.RESOURCE_CLOSED.equals(asyncSecond.get(0).exception.tag())
              && runQueue(owner).equals(List.of(first, second)),
          "first=" + first.state + " second=" + second.state);
      check(
          "muse-niofault-no-leak",
          nio.waitEdges().isEmpty(),
          "edges=" + nio.waitEdges());

      // Repeated close and replayed closes post nothing further.
      scheduler.postToOwner(first, closeFirst);
      scheduler.postToOwner(second, closeSecond);
      owner.drainInbox();
      nio.close();
      List<Message> after;
      synchronized (RtsLock.LOCK) {
        after = List.copyOf(owner.inbox);
      }
      check(
          "muse-niofault-repeat-injects-nothing",
          after.isEmpty()
              && first.pendingAsyncSnapshot().size() == 1
              && second.pendingAsyncSnapshot().size() == 1
              && runQueue(owner).equals(List.of(first, second)),
          "inbox=" + after);
    } finally {
      try {
        if (nio != null) {
          nio.close();
        }
      } finally {
        scheduler.shutdown();
      }
    }
  }

  /** No-fault control: park, signal, poll still yields one readiness wake. */
  private static void readinessPathIntact() throws IOException {
    Scheduler scheduler = new Scheduler(1);
    NioWait nio = null;
    try {
      nio = new NioWait(scheduler.trace);
      Capability owner = scheduler.caps.get(0);
      check("muse-niofault-control-empty-poll-zero", nio.poll() == 0, "empty poll");
      Fiber waiter = newWaiter(scheduler);
      NioWait.Registration reg = nio.waitReadable(waiter);
      Object token = waiter.waitToken;
      nio.signal();
      check("muse-niofault-control-poll-one", nio.poll() == 1, "poll");
      Message wake;
      synchronized (RtsLock.LOCK) {
        wake = owner.inbox.pollFirst();
      }
      boolean wakeExact =
          wake instanceof MessageWakeup w && w.target() == waiter && w.token() == token;
      check("muse-niofault-control-exact-wake", wakeExact, "wake=" + wake);
      scheduler.postToOwner(waiter, wake);
      owner.drainInbox();
      check(
          "muse-niofault-control-ready",
          waiter.state == FiberState.READY && waiter.blockedOn == null
              && waiter.waitToken == null && runQueue(owner).equals(List.of(waiter)),
          "state=" + waiter.state);
      check(
          "muse-niofault-control-no-close",
          traceCount(scheduler.trace, "nio-close") == 0
              && traceCount(scheduler.trace, "nio-ready") == 1,
          scheduler.trace.toString());
      reg.afterWake(waiter, token);
    } finally {
      try {
        if (nio != null) {
          nio.close();
        }
      } finally {
        scheduler.shutdown();
      }
    }
  }

  public static void main(String[] args) throws IOException {
    if (args.length != 0) {
      throw new IllegalArgumentException("no args");
    }
    transportFailureFailsClosed();
    readinessPathIntact();
    System.out.println(
        "muse-wait-wake-nio-failure-checks " + passed + " passed, " + FAILURES.size()
            + " failed");
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }
}
