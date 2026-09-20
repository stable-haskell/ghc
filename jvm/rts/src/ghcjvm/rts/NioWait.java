// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.IOException;
import java.nio.ByteBuffer;
import java.nio.channels.ClosedChannelException;
import java.nio.channels.Pipe;
import java.nio.channels.SelectionKey;
import java.nio.channels.Selector;
import java.util.ArrayList;
import java.util.Iterator;
import java.util.List;

/**
 * NIO selector/device wait (Goal 0010). Sandboxed pipe fixtures only; no
 * network. Cancel and close must not leak selectors or non-daemon threads.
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
      if (fiber.blockedOn == this) {
        fiber.blockedOn = null;
      }
      return true;
    }
  }

  private final Selector selector;
  private final Pipe pipe;
  private SelectionKey sourceKey;
  private final List<String> trace;
  private final List<WaitEdge> edges = new ArrayList<>();
  private final List<Registration> regs = new ArrayList<>();
  private long nextToken = 1;

  public NioWait(List<String> trace) throws IOException {
    this.trace = trace;
    this.selector = Selector.open();
    this.pipe = Pipe.open();
    this.pipe.source().configureBlocking(false);
  }

  /** Block {@code fiber} until the pipe source is readable. */
  public Registration waitReadable(Fiber fiber) throws ClosedChannelException {
    long token = nextToken++;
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
      fiber.blockedOn = reg;
    }
    trace.add("nio-wait");
    return reg;
  }

  /** Write one byte to the pipe sink to satisfy a readable wait. */
  public void signal() throws IOException {
    pipe.sink().write(ByteBuffer.wrap(new byte[] {1}));
  }

  public int poll() throws IOException {
    int n = selector.selectNow();
    if (n == 0) {
      return 0;
    }
    int woke = 0;
    for (Iterator<SelectionKey> it = selector.selectedKeys().iterator(); it.hasNext(); ) {
      SelectionKey key = it.next();
      it.remove();
      if (!key.isReadable()) {
        continue;
      }
      ByteBuffer buf = ByteBuffer.allocate(64);
      while (pipe.source().read(buf) > 0) {
        buf.clear();
      }
      List<Registration> copy;
      synchronized (regs) {
        copy = List.copyOf(regs);
      }
      for (Registration reg : copy) {
        if (reg.settled) {
          continue;
        }
        if (!reg.edge.tryAwake()) {
          continue;
        }
        reg.settled = true;
        reg.fiber.blockedOn = null;
        trace.add("nio-ready");
        if (reg.fiber.scheduler != null) {
          reg.fiber.scheduler.ready(reg.fiber);
        }
        woke++;
      }
    }
    return woke;
  }

  public boolean cancel(Registration reg) {
    if (reg.cancelSelf()) {
      trace.add("nio-cancel");
      return true;
    }
    return false;
  }

  public List<WaitEdge> waitEdges() {
    synchronized (regs) {
      return List.copyOf(edges);
    }
  }

  @Override
  public void close() throws IOException {
    trace.add("nio-close");
    synchronized (regs) {
      for (Registration reg : regs) {
        if (!reg.settled) {
          reg.edge.tryCancel();
          reg.settled = true;
          if (reg.fiber.blockedOn == reg) {
            reg.fiber.blockedOn = null;
          }
        }
      }
      regs.clear();
    }
    if (sourceKey != null) {
      sourceKey.cancel();
      sourceKey = null;
    }
    selector.close();
    pipe.sink().close();
    pipe.source().close();
  }
}
