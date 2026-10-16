// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.IOException;
import java.nio.ByteBuffer;
import java.nio.channels.CancelledKeyException;
import java.nio.channels.ClosedChannelException;
import java.nio.channels.ClosedSelectorException;
import java.nio.channels.Pipe;
import java.nio.channels.SelectionKey;
import java.nio.channels.Selector;
import java.util.ArrayList;
import java.util.Iterator;
import java.util.List;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicLong;

/**
 * NIO selector/device wait (Goal 0010). Sandboxed pipe fixtures only; no
 * network. Cancel and close must not leak selectors or non-daemon threads.
 *
 * <p>{@code NioWait} is the device surface named {@code NioDevice} in the
 * interface map (alias; single type).
 *
 * <p>W1.2 Decision 2: {@link #close} posts {@link MessageBlockedIndefinitely}
 * with {@link HsException#RESOURCE_CLOSED}; never clears {@code blockedOn} from
 * a foreign thread.
 */
public final class NioWait implements AutoCloseable {
  public static final class Registration {
    final long token;
    final Fiber fiber;
    final WaitEdge edge;
    boolean settled;

    Registration(long token, Fiber fiber, WaitEdge edge) {
      this.token = token;
      this.fiber = fiber;
      this.edge = edge;
    }

    boolean cancelSelf() {
      if (settled) {
        return false;
      }
      if (!edge.tryCancel()) {
        return false;
      }
      settled = true;
      // Do not clear blockedOn (Decision 2); owner apply does.
      return true;
    }
  }

  private final Selector selector;
  private final Pipe pipe;
  private SelectionKey sourceKey;
  private final List<String> trace;
  private final List<WaitEdge> edges = new ArrayList<>();
  private final List<Registration> regs = new ArrayList<>();
  private final AtomicLong nextToken = new AtomicLong(1L);
  /**
   * Signals not yet observed by {@link #poll}. Each {@link #signal} adds
   * exactly one credit, consumed by exactly one poll; pipe bytes are only
   * the selector hint, never the wake budget (Goal 0024 event repair P1-2).
   */
  private final AtomicInteger pendingSignals = new AtomicInteger();
  /**
   * Serializes credit mutation with credit consumption (Goal 0024 event
   * repair rollback fix). {@link #signal} holds this lock across increment +
   * nonblocking write + failure rollback, and {@link #poll} holds it across
   * {@code getAndSet(0)}, so a failed credit can never be consumed before it
   * is rolled back. Source draining stays outside this lock (poll only; never
   * in signal). Never held together with {@code regs} or {@link RtsLock#LOCK}.
   */
  private final Object creditLock = new Object();
  private volatile boolean closed;

  /**
   * Failure-injectable acquisition step for the construction-ownership
   * probe. Production passes {@code Selector::open}/{@code Pipe::open};
   * the probe scripts acquisition and channel failures. Package-visible
   * for the in-package probe only.
   */
  interface ChannelOpener<T> {
    T open() throws IOException;
  }

  public NioWait(List<String> trace) throws IOException {
    this(trace, Selector::open, Pipe::open);
  }

  /**
   * Single construction path with injectable acquisition (ownership probe
   * seam). A failed constructor returns no object, so Main/Scheduler
   * shutdown cannot clean it: each acquired channel is closed failure-only
   * before publication (never double-closing {@link #close}).
   */
  NioWait(List<String> trace, ChannelOpener<Selector> selOpen, ChannelOpener<Pipe> pipeOpen)
      throws IOException {
    this.trace = trace;
    Selector sel = selOpen.open();
    try {
      Pipe p = pipeOpen.open();
      try {
        p.source().configureBlocking(false);
        p.sink().configureBlocking(false);
        this.pipe = p;
      } catch (IOException | RuntimeException | Error t) {
        // Every acquired close is attempted independently; none replaces
        // the primary or skips a later close.
        closeInto(p.sink(), t);
        closeInto(p.source(), t);
        throw t;
      }
      this.selector = sel;
    } catch (IOException | RuntimeException | Error t) {
      closeInto(sel, t);
      throw t;
    }
  }

  /**
   * Rollback close for construction failures only. Always attempted; any
   * failure (checked or unchecked) appends to the primary as suppressed
   * where the primary permits, never replacing it. A close rethrowing the
   * primary instance itself is not attached: self-suppression would throw
   * IllegalArgumentException, replace the primary, and skip later closes
   * (the attachment then has no diagnostic value anyway). The guard
   * excludes the specified addSuppressed throw cases (self, null); other
   * host failures during attachment (e.g., allocation errors) remain
   * possible in principle and would propagate.
   */
  private static void closeInto(java.io.Closeable c, Throwable primary) {
    if (c == null) {
      return;
    }
    try {
      c.close();
    } catch (Throwable t) {
      if (t != primary) {
        primary.addSuppressed(t);
      }
    }
  }

  /**
   * Owner discipline for the park path (P1-4, O2T-2). A bound carrier that
   * does not own the fiber's capability is refused loudly with no mutation.
   * The bound owner and the unbound/schedulerless legacy path park as before;
   * RUNNING/ResumePoint preconditions arrive with the Goal 0023 Blocker
   * migration (O2T-2 pins owner parks without a ResumePoint today).
   */
  private void refuseForeignCarrier(Fiber fiber) {
    if (fiber == null) {
      throw new NullPointerException("fiber");
    }
    Scheduler s = fiber.scheduler;
    if (s == null) {
      return;
    }
    int cap = fiber.capId;
    if (cap < 0 || cap >= s.caps.size()) {
      throw new IllegalStateException("nio: fiber cap " + cap + " names no capability");
    }
    Thread owner = s.caps.get(cap).carrier;
    if (owner == null || owner == Thread.currentThread()) {
      return;
    }
    synchronized (RtsLock.LOCK) {
      trace.add("nio-refuse-foreign " + fiber.id);
    }
    throw new IllegalStateException("nio: foreign carrier parks fiber " + fiber.id);
  }

  /** Block {@code fiber} until the pipe source is readable. */
  public Registration waitReadable(Fiber fiber) throws ClosedChannelException {
    if (closed) {
      throw new ClosedChannelException();
    }
    refuseForeignCarrier(fiber);
    long token = nextToken.getAndIncrement();
    WaitEdge edge =
        new WaitEdge(
            WaitEdge.Kind.NIO,
            WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
            this,
            fiber,
            token);
    if (sourceKey == null || !sourceKey.isValid()) {
      sourceKey = pipe.source().register(selector, SelectionKey.OP_READ, null);
    }
    Registration reg = new Registration(token, fiber, edge);
    synchronized (regs) {
      regs.add(reg);
      edges.add(edge);
    }
    // BLOCKED + dequeue under RtsLock (same path as MVar.parkLocked / O2T-2).
    synchronized (RtsLock.LOCK) {
      fiber.blockedOn = reg;
      fiber.waitToken = edge;
      if (fiber.state == FiberState.RUNNING) {
        fiber.state = FiberState.BLOCKED;
      }
      trace.add("nio-wait");
      if (fiber.scheduler != null) {
        fiber.scheduler.block(fiber);
      }
    }
    return reg;
  }

  /**
   * Record one readable wake and hint the selector with a pipe byte. A full
   * pipe (write returns 0) keeps its credit in {@link #pendingSignals} — the
   * selector is already readable, so no drain, no retry, no throw (P1-2:
   * the drain-on-full path destroyed other waiters' wakes).
   */
  public void signal() throws IOException {
    if (closed) {
      return;
    }
    synchronized (creditLock) {
      pendingSignals.incrementAndGet();
      ByteBuffer one = ByteBuffer.wrap(new byte[] {1});
      try {
        pipe.sink().write(one);
      } catch (IOException e) {
        pendingSignals.decrementAndGet();
        throw e;
      }
    }
  }

  public int poll() throws IOException {
    if (closed) {
      return 0;
    }
    int n;
    try {
      n = selector.selectNow();
    } catch (ClosedSelectorException | CancelledKeyException e) {
      return 0;
    }
    if (n == 0) {
      return 0;
    }
    try {
      for (Iterator<SelectionKey> it = selector.selectedKeys().iterator(); it.hasNext(); ) {
        SelectionKey key = it.next();
        it.remove();
        if (!key.isValid() || !key.isReadable()) {
          continue;
        }
        drainSource();
        // One wake per observed signal (P1-2): the credit count — not the
        // drained byte count — is the budget. Surplus beyond the unsettled
        // waiters is dropped (Decision 1: no wake credits for later parks).
        // Consumption holds creditLock so a concurrently failing signal
        // rolls back before its credit can be observed (rollback fix).
        int budget;
        synchronized (creditLock) {
          budget = pendingSignals.getAndSet(0);
        }
        List<Registration> chosen = new ArrayList<>();
        synchronized (regs) {
          for (Registration reg : regs) {
            if (chosen.size() >= budget) {
              break;
            }
            if (!reg.settled) {
              chosen.add(reg);
            }
          }
        }
        int woke = 0;
        for (Registration reg : chosen) {
          if (!reg.edge.tryAwake()) {
            continue;
          }
          reg.settled = true;
          synchronized (RtsLock.LOCK) {
            trace.add("nio-ready");
          }
          postWake(reg);
          woke++;
        }
        synchronized (regs) {
          pruneEdgesLocked();
        }
        return woke;
      }
    } catch (ClosedChannelException | CancelledKeyException | ClosedSelectorException e) {
      return 0;
    }
    return 0;
  }

  private void drainSource() throws IOException {
    ByteBuffer buf = ByteBuffer.allocate(64);
    while (pipe.source().read(buf) > 0) {
      buf.clear();
    }
  }

  /**
   * Cancel a registration and post a wake so cancel cannot strand a fiber
   * (aligned with {@link TimerService#cancel}).
   */
  public boolean cancel(Registration reg) {
    if (!reg.cancelSelf()) {
      return false;
    }
    synchronized (regs) {
      pruneEdgesLocked();
    }
    synchronized (RtsLock.LOCK) {
      trace.add("nio-cancel");
    }
    postWake(reg);
    return true;
  }

  private void postWake(Registration reg) {
    Fiber f = reg.fiber;
    Object token = reg.edge;
    if (f.scheduler != null) {
      f.scheduler.postToOwner(f, new MessageWakeup(f, token));
    }
  }

  private void postClosed(Registration reg) {
    Fiber f = reg.fiber;
    if (f.scheduler == null) {
      return;
    }
    // Exact-token close: the registration edge is already the fiber's live
    // token (set at waitReadable, carried by postWake), so the owner
    // refuses a stale close without effect. No transport/credit change.
    f.scheduler.postToOwner(
        f,
        new MessageBlockedIndefinitely(
            f, new HsException(HsException.RESOURCE_CLOSED, null), reg.edge));
  }

  /** Live BLOCKED edges only (M3). */
  public List<WaitEdge> waitEdges() {
    synchronized (regs) {
      List<WaitEdge> live = new ArrayList<>();
      for (WaitEdge e : edges) {
        if (e.state() == WaitEdge.State.BLOCKED) {
          live.add(e);
        }
      }
      return List.copyOf(live);
    }
  }

  private void pruneEdgesLocked() {
    edges.removeIf(e -> e.state() != WaitEdge.State.BLOCKED);
  }

  @Override
  public void close() throws IOException {
    closed = true;
    synchronized (RtsLock.LOCK) {
      trace.add("nio-close");
    }
    IOException first = null;
    List<Registration> pending = new ArrayList<>();
    synchronized (regs) {
      for (Registration reg : regs) {
        if (!reg.settled) {
          reg.edge.tryCancel();
          reg.settled = true;
          pending.add(reg);
        }
      }
      regs.clear();
      pruneEdgesLocked();
    }
    for (Registration reg : pending) {
      postClosed(reg);
    }
    try {
      if (sourceKey != null) {
        sourceKey.cancel();
        sourceKey = null;
      }
    } catch (RuntimeException e) {
      first = new IOException("sourceKey cancel", e);
    }
    try {
      selector.close();
    } catch (IOException e) {
      if (first == null) {
        first = e;
      } else {
        first.addSuppressed(e);
      }
    }
    try {
      pipe.sink().close();
    } catch (IOException e) {
      if (first == null) {
        first = e;
      } else {
        first.addSuppressed(e);
      }
    }
    try {
      pipe.source().close();
    } catch (IOException e) {
      if (first == null) {
        first = e;
      } else {
        first.addSuppressed(e);
      }
    }
    if (first != null) {
      throw first;
    }
  }
}
