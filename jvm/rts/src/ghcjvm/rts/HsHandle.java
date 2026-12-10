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
    // w275-s3d: claim the close atomically so racing closers remove the
    // root exactly once; invoke() re-checks the claim before evaluating,
    // so a close racing an invoke cannot slip a post-close evaluation in
    // between the root fetch and the run.
    synchronized (this) {
      if (closed) {
        return;
      }
      closed = true;
    }
    ROOTS.remove(rootId);
  }

  /**
   * Evaluate the rooted closure to WHNF on a fresh explicit fiber
   * and return the value. Throws {@link IllegalStateException} after
   * {@link #close()}, {@link HaskellRuntimeException} for an uncaught
   * Haskell exception or a faulted/blocked fiber.
   */
  public Object invoke() {
    if (closed) {
      throw new IllegalStateException("HsHandle already closed");
    }
    Closure closure = ROOTS.get(rootId);
    if (closure == null || closed) {
      throw new IllegalStateException("HsHandle already closed");
    }
    return evaluate(closure);
  }

  /*
   * Note [HsHandle nested-invoke carrier]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A foreign callback may itself invoke a handle (callback-from-callback,
   * the hs_try_putmvar002 shape: C threads calling back into Haskell,
   * whose action calls back out again). The inner invoke must not unbind
   * the outer carrier: bindCarrier/unbindCarrier(0) publish and clear the
   * process-global single-carrier registration for THIS thread, so an
   * inner unbind would silently drop the outer run's carrier lane
   * mid-flight. Only the outermost invoke on a thread binds/unbinds; a
   * nested invoke still gets its own Scheduler/Fiber (fresh explicit
   * stack, INV-STACK-001..005) but rides the outer carrier binding.
   */
  private static final ThreadLocal<int[]> INVOKE_DEPTH = ThreadLocal.withInitial(() -> new int[1]);

  private static Object evaluate(Closure closure) {
    int[] depth = INVOKE_DEPTH.get();
    boolean outermost = depth[0] == 0;
    // Note [HsHandle foreign-outer carrier restore]
    // ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    // A C callback (the hs_try_putmvar002 shape: a C thread calling
    // hs_try_putmvar into Haskell) can invoke a handle from inside a
    // fiber running under some OTHER scheduler, where INVOKE_DEPTH is
    // still zero on this thread. That invoke is "outermost" for this
    // lane, so it binds/unbinds its own Scheduler(1) capability 0 --
    // and the idle unbind clears the process-global single-carrier
    // registration the outer run owns. Snapshot the pre-existing
    // registration and restore it after our unbind (the nested lane
    // below already restores for the HsHandle-in-HsHandle case), so
    // the outer fiber resumes on its carrier lane instead of silently
    // losing the single-carrier fast paths mid-flight.
    boolean wasCarrier = RtsSwitchPoints.isSingleCarrierCapability();
    Scheduler scheduler = new Scheduler(1);
    if (outermost) {
      scheduler.bindCarrier(0);
    }
    depth[0]++;
    try {
      Fiber fiber = scheduler.newFiber(0);
      fiber.next = new EnterRoot(closure).entry();
      scheduler.runUntilIdle();
      return finish(fiber);
    } finally {
      depth[0]--;
      if (outermost) {
        scheduler.unbindCarrier(0);
        if (wasCarrier) {
          RtsSwitchPoints.registerSingleCarrier(Thread.currentThread());
        }
      } else {
        // The inner scheduler's idle unbind cleared the process-global
        // single-carrier registration for this thread; restore the outer
        // run's registration so the outer fiber resumes on its carrier
        // lane (see Note [HsHandle nested-invoke carrier]).
        RtsSwitchPoints.registerSingleCarrier(Thread.currentThread());
      }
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
      throw faultFailure(fault);
    }
    if (fiber.state != FiberState.DONE) {
      throw unfinishedFailure(fiber.state);
    }
    return fiber.r[0];
  }

  /*
   * Note [B3 Compact Cont Inline Budget]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * C2 treats every string concatenation in a hot entry as live bytecode
   * against the per-method `-XX:FreqInlineSize=325` budget: one
   * `makeConcatWithConstants` can keep `finish` (which runs on every
   * `invoke`) over the hot-inline threshold. Both failure builders below
   * construct byte-identically the same exception the inline code built
   * (same class, same message), run at most once per refusal, and add no
   * barrier, lock, or root edge. Zero new flags, zero workload identity
   * (INV-QUAL-006).
   */

  private static HaskellRuntimeException faultFailure(String fault) {
    return new HaskellRuntimeException("Haskell fiber fault: " + fault);
  }

  private static HaskellRuntimeException unfinishedFailure(Object state) {
    return new HaskellRuntimeException("HsHandle fiber did not finish: " + state);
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
