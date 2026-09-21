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
  private volatile boolean closed;

  public NioWait(List<String> trace) throws IOException {
    this.trace = trace;
    this.selector = Selector.open();
    this.pipe = Pipe.open();
    this.pipe.source().configureBlocking(false);
    this.pipe.sink().configureBlocking(false);
  }

  /** Block {@code fiber} until the pipe source is readable. */
  public Registration waitReadable(Fiber fiber) throws ClosedChannelException {
    if (closed) {
      throw new ClosedChannelException();
    }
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

  /** Write one byte to the non-blocking pipe sink to satisfy a readable wait. */
  public void signal() throws IOException {
    if (closed) {
      return;
    }
    ByteBuffer one = ByteBuffer.wrap(new byte[] {1});
    while (one.hasRemaining()) {
      int n = pipe.sink().write(one);
      if (n == 0) {
        // Pipe buffer full: drain source then retry once (M6).
        drainSource();
        n = pipe.sink().write(one);
        if (n == 0) {
          throw new IOException("nio signal would block after drain");
        }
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
        // Wake one unsettled waiter per signal byte batch (token discipline, M6).
        Registration chosen = null;
        synchronized (regs) {
          for (Registration reg : regs) {
            if (!reg.settled) {
              chosen = reg;
              break;
            }
          }
        }
        if (chosen == null) {
          continue;
        }
        if (!chosen.edge.tryAwake()) {
          continue;
        }
        chosen.settled = true;
        synchronized (RtsLock.LOCK) {
          trace.add("nio-ready");
        }
        postWake(chosen);
        synchronized (regs) {
          pruneEdgesLocked();
        }
        return 1;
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
    f.scheduler.postToOwner(
        f,
        new MessageBlockedIndefinitely(
            f, new HsException(HsException.RESOURCE_CLOSED, null)));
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
