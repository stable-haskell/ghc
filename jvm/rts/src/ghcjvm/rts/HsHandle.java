// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Objects;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.atomic.AtomicLong;

/**
 * Registered outward Haskell callback root (ADR 0032 §2.2).
 *
 * <p>A foreign host holds an {@code HsHandle}, never a raw
 * {@link Closure} (INV-HEAP-005): the handle carries only a
 * {@code long} root id. The live closures stay in the RTS-private
 * root table; no instance field, accessor, or host-visible signature
 * exposes a {@code Closure}.
 *
 * <p>Invocation acquires a {@link Capability} (the calling thread
 * binds as the capability's carrier) and runs the rooted closure on
 * an explicit {@link Fiber} (INV-STACK-001..005: no Haskell state
 * lives only in Java locals). An uncaught {@link HsException} is
 * converted to {@link HaskellRuntimeException}. {@link #close()} is
 * idempotent; invoking after close throws
 * {@link IllegalStateException}.
 */
public final class HsHandle implements AutoCloseable {
  private static final ConcurrentHashMap<Long, Closure> ROOTS =
      new ConcurrentHashMap<>();
  private static final AtomicLong NEXT_ID = new AtomicLong(1);

  private final long rootId;
  private volatile boolean closed;

  private HsHandle(long rootId) {
    this.rootId = rootId;
  }

  /** Publish one Haskell closure behind a fresh registered root. */
  public static HsHandle export(Closure closure) {
    Objects.requireNonNull(closure, "closure");
    long id = NEXT_ID.getAndIncrement();
    ROOTS.put(id, closure);
    return new HsHandle(id);
  }

  /** The opaque root id (stable for the handle's lifetime). */
  public long rootId() {
    return rootId;
  }

  /** True once {@link #close()} has run. */
  public boolean isClosed() {
    return closed;
  }

  /**
   * Remove the root. Idempotent: repeated calls are no-ops and never
   * fail.
   */
  @Override
  public void close() {
    if (!closed) {
      closed = true;
      ROOTS.remove(rootId);
    }
  }

  /**
   * Evaluate the rooted closure to WHNF on a fresh explicit fiber
   * and return the value. Throws {@link IllegalStateException} after
   * {@link #close()}, {@link HaskellRuntimeException} for an uncaught
   * Haskell exception or a faulted/blocked fiber.
   */
  public Object invoke() {
    Closure closure = ROOTS.get(rootId);
    if (closure == null) {
      throw new IllegalStateException("HsHandle already closed");
    }
    return evaluate(closure);
  }

  private static Object evaluate(Closure closure) {
    Scheduler scheduler = new Scheduler(1);
    scheduler.bindCarrier(0);
    try {
      Fiber fiber = scheduler.newFiber(0);
      fiber.next = new EnterRoot(closure).entry();
      scheduler.runUntilIdle();
      return finish(fiber);
    } finally {
      scheduler.unbindCarrier(0);
    }
  }

  /**
   * Inspect a stepped-out fiber: an uncaught {@link HsException}
   * becomes a structured {@link HaskellRuntimeException}, a fault or
   * a non-{@code DONE} state becomes an unstructured one, otherwise
   * the WHNF value in {@code r[0]} is returned.
   */
  static Object finish(Fiber fiber) {
    if (fiber.raised != null) {
      throw new HaskellRuntimeException(
          fiber.raised.tag(), fiber.raised.payload());
    }
    String fault = fiber.faultMessage();
    if (fault != null) {
      throw new HaskellRuntimeException("Haskell fiber fault: " + fault);
    }
    if (fiber.state != FiberState.DONE) {
      throw new HaskellRuntimeException(
          "HsHandle fiber did not finish: " + fiber.state);
    }
    return fiber.r[0];
  }

  /** Enter-code adapter: places the rooted closure in {@code r[0]}. */
  private static final class EnterRoot extends Code {
    private final Closure closure;
    private final Info self;

    EnterRoot(Closure closure) {
      this.closure = closure;
      this.self = Info.block(this, 0, Abi.FUNCTION, "hs-handle-enter",
          0, 0, 0, 0);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = closure;
      return Abi.ENTER;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }
}
