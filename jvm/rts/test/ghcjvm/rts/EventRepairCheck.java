// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.IOException;
import java.lang.reflect.Field;
import java.nio.ByteBuffer;
import java.nio.channels.Pipe;
import java.nio.channels.spi.SelectorProvider;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Goal 0024 event-repair repros (critic P1-2/P1-3/P1-4).
 *
 * <p>Failing-first vs base {@code d02174ed}: the P1-2 and P1-4 foreign probes
 * FAIL pre-fix and pass post-fix. The P1-2 rollback probe FAILs pre credit-lock
 * repair (consumed failed credit underflows the counter and strands the next
 * successful signal's waiter) and passes post-fix. The P1-4 owned/unbound probes
 * and the P1-3 live-close proof are positive controls pinning behavior that must
 * keep working (P1-3's delivery already worked; the gate's proof of it was
 * vacuous — see the handoff report for the mutant evidence).
 */
public final class EventRepairCheck {
  private EventRepairCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  public static void main(String[] args) throws Exception {
    p1d2TwoWaitersTwoSignals();
    p1d2SignalRollbackNotConsumed();
    p1d4ForeignArmRefused();
    p1d4OwnedParkWorks();
    p1d4UnboundLegacyArmWorks();
    p1d3LiveCloseDeliversResourceClosed();
    if (FAILURES.isEmpty()) {
      System.out.println("event-repair: all green");
    } else {
      System.out.println("event-repair: " + FAILURES.size() + " FAILURES " + FAILURES);
      System.exit(1);
    }
  }

  // ---------------------------------------------------------- P1-2 coalescing

  /**
   * Two waiters + two signals: both must wake; no lost wake. Pre-fix
   * {@link NioWait#poll} drains every byte but wakes exactly one waiter, so
   * the second signal is destroyed and the second waiter strands.
   */
  private static void p1d2TwoWaitersTwoSignals() throws Exception {
    Scheduler s = new Scheduler(1);
    Fiber a = s.newFiber(0);
    Fiber b = s.newFiber(0);
    a.next = ReEnter.frame();
    b.next = ReEnter.frame();
    s.bindCarrier(0);
    try {
      try (NioWait nio = new NioWait(s.trace)) {
        nio.waitReadable(a);
        nio.waitReadable(b);
        check("p1-2: both parked", a.state == FiberState.BLOCKED && b.state == FiberState.BLOCKED,
            "a=" + a.state + " b=" + b.state);
        nio.signal();
        nio.signal();
        int woke = nio.poll();
        s.caps.get(0).drainInbox();
        check("p1-2: poll wakes both", woke == 2, "woke=" + woke);
        check("p1-2: waiter A READY", a.state == FiberState.READY && a.blockedOn == null,
            "state=" + a.state + " blockedOn=" + a.blockedOn);
        check("p1-2: waiter B READY (no lost wake)", b.state == FiberState.READY && b.blockedOn == null,
            "state=" + b.state + " blockedOn=" + b.blockedOn);
        check("p1-2: no live edges left", nio.waitEdges().isEmpty(), "" + nio.waitEdges().size());
        int woke2 = nio.poll();
        check("p1-2: no phantom second batch", woke2 == 0, "woke2=" + woke2);
      }
    } finally {
      s.unbindCarrier(0);
    }
  }

  // --------------------------------------- P1-2 signal-rollback interleaving

  /** Test-only sink failing exactly one write while holding the caller inside it. */
  private static final class OneShotFailingSink extends Pipe.SinkChannel {
    final Pipe.SinkChannel delegate;
    final CountDownLatch entered = new CountDownLatch(1);
    final CountDownLatch release = new CountDownLatch(1);
    volatile boolean failNext;

    OneShotFailingSink(Pipe.SinkChannel delegate) {
      super(SelectorProvider.provider());
      this.delegate = delegate;
    }

    @Override
    public int write(ByteBuffer src) throws IOException {
      if (failNext) {
        failNext = false;
        entered.countDown();
        try {
          if (!release.await(5, TimeUnit.SECONDS)) {
            throw new IOException("rollback probe timeout");
          }
        } catch (InterruptedException e) {
          throw new IOException(e);
        }
        throw new IOException("injected recoverable write failure");
      }
      return delegate.write(src);
    }

    @Override
    public long write(ByteBuffer[] srcs, int offset, int length) throws IOException {
      return delegate.write(srcs, offset, length);
    }

    @Override
    public long write(ByteBuffer[] srcs) throws IOException {
      return delegate.write(srcs);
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

  /** Test-only pipe routing sink writes through {@link OneShotFailingSink}. */
  private static final class FailingPipe extends Pipe {
    final Pipe original;
    final OneShotFailingSink sink;

    FailingPipe(Pipe original) {
      this.original = original;
      this.sink = new OneShotFailingSink(original.sink());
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

  /**
   * Consumed-credit/failure/next-success interleaving: a signal whose pipe
   * write fails must roll its credit back before any poll can consume it.
   * Pre credit-lock repair, poll consumes the failed credit, the rollback
   * underflows the counter to -1, and the next successful signal's waiter
   * strands (budget 0 with a readable byte). Post-fix the poll waits on the
   * credit lock, consumes exactly the prior good credit, and the next signal
   * wakes its waiter.
   */
  private static void p1d2SignalRollbackNotConsumed() throws Exception {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      try (NioWait nio = new NioWait(s.trace)) {
        Fiber first = s.newFiber(0);
        first.next = ReEnter.frame();
        nio.waitReadable(first);

        Field pipeField = NioWait.class.getDeclaredField("pipe");
        pipeField.setAccessible(true);
        FailingPipe failing = new FailingPipe((Pipe) pipeField.get(nio));
        pipeField.set(nio, failing);
        Field countField = NioWait.class.getDeclaredField("pendingSignals");
        countField.setAccessible(true);
        AtomicInteger count = (AtomicInteger) countField.get(nio);

        nio.signal(); // one good credit plus one readable byte
        failing.sink.failNext = true;
        AtomicReference<Throwable> signalThrown = new AtomicReference<>();
        Thread writer =
            new Thread(
                () -> {
                  try {
                    nio.signal();
                  } catch (Throwable t) {
                    signalThrown.set(t);
                  }
                },
                "rollback-probe-writer");
        writer.start();
        boolean entered = failing.sink.entered.await(5, TimeUnit.SECONDS);
        check("p1-2-rollback: writer reached failing write", entered, "latch timeout");
        if (!entered) {
          writer.join(5000);
          return;
        }

        // Poll on a helper thread: post-fix it blocks on the credit lock until
        // the writer rolls back; pre-fix it consumes both credits immediately.
        AtomicInteger consumed = new AtomicInteger(-1);
        AtomicReference<Throwable> pollThrown = new AtomicReference<>();
        Thread poller =
            new Thread(
                () -> {
                  try {
                    consumed.set(nio.poll());
                  } catch (Throwable t) {
                    pollThrown.set(t);
                  }
                },
                "rollback-probe-poller");
        poller.start();
        // Bounded wait only to observe the pre-fix fast path; the assertions
        // below hold regardless of poll/release order post-fix.
        long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(2);
        while (consumed.get() == -1 && System.nanoTime() < deadline) {
          Thread.sleep(10);
        }
        failing.sink.release.countDown();
        writer.join(5000);
        poller.join(5000);
        check(
            "p1-2-rollback: writer and poller finished",
            !writer.isAlive() && !poller.isAlive(),
            "writerAlive=" + writer.isAlive() + " pollerAlive=" + poller.isAlive());
        s.caps.get(0).drainInbox();

        check(
            "p1-2-rollback: failing signal still throws",
            signalThrown.get() instanceof IOException,
            "thrown=" + signalThrown.get());
        check("p1-2-rollback: poller clean", pollThrown.get() == null, "" + pollThrown.get());
        check(
            "p1-2-rollback: poll consumed exactly the prior good credit",
            consumed.get() == 1,
            "consumed=" + consumed.get());
        check("p1-2-rollback: no counter underflow", count.get() == 0, "count=" + count.get());
        check(
            "p1-2-rollback: first waiter READY",
            first.state == FiberState.READY && first.blockedOn == null,
            "state=" + first.state + " blockedOn=" + first.blockedOn);

        // The stranded scenario: a later successful signal must wake a later waiter.
        Fiber later = s.newFiber(0);
        later.next = ReEnter.frame();
        nio.waitReadable(later);
        nio.signal();
        int woke = nio.poll();
        s.caps.get(0).drainInbox();
        check(
            "p1-2-rollback: next successful signal wakes later waiter",
            woke == 1 && later.state == FiberState.READY,
            "woke=" + woke + " state=" + later.state);
        check("p1-2-rollback: counter settled at zero", count.get() == 0, "count=" + count.get());
      }
    } finally {
      s.unbindCarrier(0);
    }
  }

  // ------------------------------------------------------- P1-4 owner discipline

  /** A carrier that does not own the fiber's capability must be refused loudly. */
  private static void p1d4ForeignArmRefused() throws Exception {
    Scheduler s = new Scheduler(1);
    Fiber ft = s.newFiber(0);
    Fiber fn = s.newFiber(0);
    ft.next = ReEnter.frame();
    fn.next = ReEnter.frame();
    s.bindCarrier(0); // main thread owns cap 0; the child thread is foreign
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      AtomicReference<Throwable> timerThrown = new AtomicReference<>();
      Thread t1 = new Thread(() -> {
        try {
          ts.arm(ft, 100);
        } catch (Throwable e) {
          timerThrown.set(e);
        }
      });
      t1.start();
      t1.join(10000);
      check("p1-4: foreign timer arm refused",
          timerThrown.get() instanceof IllegalStateException && !t1.isAlive(),
          "thrown=" + timerThrown.get());
      synchronized (RtsLock.LOCK) {
        check("p1-4: foreign timer arm left fiber untouched",
            ft.state == FiberState.RUNNING && ft.blockedOn == null && ft.waitToken == null,
            "state=" + ft.state + " blockedOn=" + ft.blockedOn);
      }

      try (NioWait nio = new NioWait(s.trace)) {
        AtomicReference<Throwable> nioThrown = new AtomicReference<>();
        Thread t2 = new Thread(() -> {
          try {
            nio.waitReadable(fn);
          } catch (Throwable e) {
            nioThrown.set(e);
          }
        });
        t2.start();
        t2.join(10000);
        check("p1-4: foreign nio arm refused",
            nioThrown.get() instanceof IllegalStateException && !t2.isAlive(),
            "thrown=" + nioThrown.get());
        synchronized (RtsLock.LOCK) {
          check("p1-4: foreign nio arm left fiber untouched",
              fn.state == FiberState.RUNNING && fn.blockedOn == null && fn.waitToken == null,
              "state=" + fn.state + " blockedOn=" + fn.blockedOn);
        }
      }
    } finally {
      s.unbindCarrier(0);
    }
  }

  /**
   * Owned park keeps working (positive control): a bound owner with a
   * ResumePoint parks. Timer and NIO both refuse the former O2T-2
   * no-ResumePoint parks under the adopted Fiber.park contract (RC-2 early
   * refusal, no waiter effects).
   */
  private static void p1d4OwnedParkWorks() throws Exception {
    Scheduler s = new Scheduler(1);
    TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
    Fiber f = s.newFiber(0);
    f.next = ReEnter.frame();
    s.bindCarrier(0);
    try {
      TimerService.Handle h = ts.arm(f, 100);
      check("p1-4: owned timer arm parks",
          f.state == FiberState.BLOCKED && f.blockedOn == h, "state=" + f.state);
      ts.cancel(h);
      s.caps.get(0).drainInbox();

      try (NioWait nio = new NioWait(s.trace)) {
        Fiber g = s.newFiber(0);
        g.next = ReEnter.frame();
        NioWait.Registration reg = nio.waitReadable(g);
        check("p1-4: owned nio park works",
            g.state == FiberState.BLOCKED && g.blockedOn == reg, "state=" + g.state);
        nio.cancel(reg);
        s.caps.get(0).drainInbox();
      }

      // Adopted park-validation contract (RC-2): bound-owner Timer and NIO
      // parks without a ResumePoint refuse early with no waiter effects.
      Fiber bare = s.newFiber(0);
      RuntimeException timerRefused = null;
      try {
        ts.arm(bare, 100);
      } catch (RuntimeException t) {
        timerRefused = t;
      }
      check("p1-4: owned timer arm without ResumePoint refuses (RC-2)",
          timerRefused instanceof IllegalStateException
              && timerRefused.getMessage() != null
              && timerRefused.getMessage().contains("RC-2"),
          "thrown=" + timerRefused);
      synchronized (RtsLock.LOCK) {
        check("p1-4: refused timer arm leaves fiber queued and unbound",
            bare.state == FiberState.RUNNING && bare.blockedOn == null && bare.waitToken == null
                && s.caps.get(0).runq.contains(bare),
            "state=" + bare.state + " blockedOn=" + bare.blockedOn);
      }
      check("p1-4: refused timer arm leaves no service edge",
          ts.waitEdges().isEmpty(), "edges=" + ts.waitEdges().size());

      // Valid-next positive beside it: bound owner with a ResumePoint parks.
      Fiber rok = s.newFiber(0);
      rok.next = ReEnter.frame();
      TimerService.Handle h2 = ts.arm(rok, 100);
      check("p1-4: owned timer arm with ResumePoint parks",
          rok.state == FiberState.BLOCKED && rok.blockedOn == h2, "state=" + rok.state);
      ts.cancel(h2);
      s.caps.get(0).drainInbox();

      try (NioWait nio = new NioWait(s.trace)) {
        Fiber bare2 = s.newFiber(0);
        RuntimeException nioRefused = null;
        try {
          nio.waitReadable(bare2);
        } catch (RuntimeException t) {
          nioRefused = t;
        }
        check("p1-4: owned nio park without ResumePoint refuses (RC-2)",
            nioRefused instanceof IllegalStateException
                && nioRefused.getMessage() != null
                && nioRefused.getMessage().contains("RC-2"),
            "thrown=" + nioRefused);
        synchronized (RtsLock.LOCK) {
          check("p1-4: refused owned nio park leaves fiber queued and unbound",
              bare2.state == FiberState.RUNNING && bare2.next == null
                  && bare2.blockedOn == null && bare2.waitToken == null
                  && s.caps.get(0).runq.contains(bare2),
              "state=" + bare2.state + " blockedOn=" + bare2.blockedOn);
        }
        check("p1-4: refused owned nio park leaves no service edge",
            nio.waitEdges().isEmpty(), "edges=" + nio.waitEdges().size());

        // The same bound-owner fiber can park once its resume state is valid.
        bare2.next = ReEnter.frame();
        NioWait.Registration reg2 = nio.waitReadable(bare2);
        check("p1-4: owned nio park with ResumePoint works",
            bare2.state == FiberState.BLOCKED && bare2.blockedOn == reg2
                && bare2.waitToken == reg2.edge,
            "state=" + bare2.state);
        nio.cancel(reg2);
        s.caps.get(0).drainInbox();
      }
    } finally {
      s.unbindCarrier(0);
    }
  }

  /**
   * Unbound single-threaded harness path keeps working (no carrier bound):
   * existing OwnershipCheck/StmCheck/ThrowToDeliveryCheck probes arm this way,
   * so refusal of a valid park here would regress the gate. Timer and NIO
   * both require a ResumePoint under the adopted park-validation contract
   * (RC-2), including on this unbound harness path.
   */
  private static void p1d4UnboundLegacyArmWorks() throws Exception {
    Scheduler s = new Scheduler(1); // never bound
    TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
    Fiber f = s.newFiber(0);
    f.next = ReEnter.frame(); // adopted arm validation (RC-2): ResumePoint required
    ts.arm(f, 100);
    check("p1-4: unbound legacy timer arm parks", f.state == FiberState.BLOCKED, "state=" + f.state);
    try (NioWait nio = new NioWait(s.trace)) {
      Fiber g = s.newFiber(0);
      RuntimeException nioRefused = null;
      try {
        nio.waitReadable(g);
      } catch (RuntimeException t) {
        nioRefused = t;
      }
      check("p1-4: unbound nio park without ResumePoint refuses (RC-2)",
          nioRefused instanceof IllegalStateException
              && nioRefused.getMessage() != null
              && nioRefused.getMessage().contains("RC-2"),
          "thrown=" + nioRefused);
      synchronized (RtsLock.LOCK) {
        check("p1-4: refused unbound nio park leaves fiber queued and unbound",
            g.state == FiberState.RUNNING && g.next == null
                && g.blockedOn == null && g.waitToken == null
                && s.caps.get(0).runq.contains(g),
            "state=" + g.state + " blockedOn=" + g.blockedOn);
      }
      check("p1-4: refused unbound nio park leaves no service edge",
          nio.waitEdges().isEmpty(), "edges=" + nio.waitEdges().size());

      g.next = ReEnter.frame();
      NioWait.Registration reg = nio.waitReadable(g);
      check("p1-4: unbound legacy nio park with ResumePoint works",
          g.state == FiberState.BLOCKED && g.blockedOn == reg && g.waitToken == reg.edge,
          "state=" + g.state);
      nio.cancel(reg);
      s.caps.get(0).drainInbox();
    }
  }

  // ------------------------------------------------------- P1-3 live close proof

  /**
   * Live {@link NioWait#close} while a fiber is parked: the waiter must
   * receive {@link HsException#RESOURCE_CLOSED}, not strand and not finish
   * DONE silently. Scheduler stays live (no shutdown force-DONE masking).
   */
  private static void p1d3LiveCloseDeliversResourceClosed() throws Exception {
    Scheduler s = new Scheduler(1);
    Fiber f = s.newFiber(0);
    f.next = ReEnter.frame();
    s.bindCarrier(0);
    try {
      NioWait nio = new NioWait(s.trace);
      nio.waitReadable(f);
      check("p1-3: waiter parked", f.state == FiberState.BLOCKED, "state=" + f.state);
      nio.close(); // live close; scheduler NOT shut down
      s.caps.get(0).drainInbox();
      check("p1-3: waiter READY after live close (not DONE, not stranded)",
          f.state == FiberState.READY, "state=" + f.state);
      check("p1-3: owner cleared wait state", f.blockedOn == null && f.waitToken == null,
          "blockedOn=" + f.blockedOn + " waitToken=" + f.waitToken);
      AsyncReq req = f.pollAsync();
      check("p1-3: waiter received RESOURCE_CLOSED",
          req != null && HsException.RESOURCE_CLOSED.equals(req.exception.tag()),
          "req=" + req);
      check("p1-3: no live edges left", nio.waitEdges().isEmpty(), "" + nio.waitEdges().size());

      // Step-level end-to-end: the waiter raises RESOURCE_CLOSED on dispatch,
      // finishing DONE *with* the exception rather than DONE silently.
      Fiber g = s.newFiber(0);
      g.next = ReEnter.frame();
      NioWait nio2 = new NioWait(s.trace);
      s.attachNio(nio2);
      nio2.waitReadable(g);
      nio2.close();
      int steps = 0;
      while (s.stepCapability(0) && steps < 10) {
        steps++;
      }
      check("p1-3: stepped waiter raised RESOURCE_CLOSED (not silent DONE)",
          g.raised != null && HsException.RESOURCE_CLOSED.equals(g.raised.tag()),
          "raised=" + (g.raised == null ? "null" : g.raised.tag()) + " state=" + g.state);
    } finally {
      s.unbindCarrier(0);
    }
  }
}
