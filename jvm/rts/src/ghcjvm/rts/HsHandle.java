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

  // w276-s3b: RTS-side encoded-output buffer staged on the exported handle.
  // GHC hSetEncoding flushes the handle's output buffer (encoded in the OLD
  // encoding) before switching, and hGetContents/hFlush drain it the same
  // way; bytes buffered after a switch are in the NEW encoding. Guarded by
  // `this`, like the close claim. Callers must flush before close().
  private String handleEncoding = "UTF-8";
  private IconvOps.ErrorMode handleEncodingMode = IconvOps.ErrorMode.STRICT;
  private byte[] encodedPending = new byte[0];

  private HsHandle(long rootId) {
    this.rootId = rootId;
  }

  /*
   * Note [Trace stderr line flush]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Debug.Trace.trace writes one line to stderr and (in GHC) the line is
   * visible immediately: stderr is unbuffered/line-flushed and any pending
   * stdout precedes it on a merged stream. traceToStderr drains C stdio
   * first (MallocOps.flushCStdioIfNeeded, the same {@code fflush(NULL)}
   * drain DeviceWrite performs before fd writes, so foreign {@code printf}
   * output buffered by libc cannot overtake the line), then drains
   * coalesced stdout (DeviceWrite.flushStdout), serializes whole lines on
   * one lock, appends a newline only when missing, and flushes stderr
   * before returning, so trace001 interleavings hold even when fd 1 is a
   * pipe. A null message refuses closed with no output and no flush side
   * effect.
   */
  private static final Object TRACE_LOCK = new Object();

  /** Write one trace line to stderr, flushed; returns bytes written. */
  public static int traceToStderr(String message) {
    if (message == null) {
      throw new IllegalStateException("REFUSED: HsHandle traceToStderr with null message");
    }
    String line = message.endsWith("\n") ? message : message + "\n";
    byte[] bytes = line.getBytes(java.nio.charset.StandardCharsets.UTF_8);
    synchronized (TRACE_LOCK) {
      MallocOps.flushCStdioIfNeeded();
      DeviceWrite.flushStdout();
      System.err.write(bytes, 0, bytes.length);
      System.err.flush();
    }
    return bytes.length;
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

  /** The handle's current canonical encoding (default {@code UTF-8}). */
  public synchronized String encoding() {
    return handleEncoding;
  }

  /** The handle's current encoding error mode. */
  public synchronized IconvOps.ErrorMode encodingMode() {
    return handleEncodingMode;
  }

  /** A copy of the encoded bytes staged but not yet flushed. */
  public synchronized byte[] pendingEncoded() {
    return encodedPending.clone();
  }

  /**
   * Stage already-encoded bytes (in the current encoding) for the next
   * flush. Null and post-close calls refuse loudly; the input is copied.
   */
  public synchronized void bufferEncoded(byte[] bytes) {
    if (closed) {
      throw new IllegalStateException("REFUSED: HsHandle bufferEncoded after close");
    }
    if (bytes == null) {
      throw new IllegalStateException("REFUSED: HsHandle bufferEncoded with null bytes");
    }
    byte[] next = java.util.Arrays.copyOf(encodedPending, encodedPending.length + bytes.length);
    System.arraycopy(bytes, 0, next, encodedPending.length, bytes.length);
    encodedPending = next;
  }

  /**
   * Drain and return the staged encoded bytes (the {@code hFlush} /
   * {@code hGetContents} drain). The buffer is empty afterwards.
   */
  public synchronized byte[] flushEncodingBuffer() {
    byte[] flushed = encodedPending;
    encodedPending = new byte[0];
    return flushed.clone();
  }

  /**
   * Switch encoding ({@code hSetEncoding} semantics): flush first, so the
   * returned bytes -- encoded in the OLD encoding -- are written out before
   * anything is encoded in the new one. An unsupported name or a closed
   * handle refuses and leaves encoding and buffer untouched.
   *
   * @return the flushed pending bytes (possibly empty)
   */
  public synchronized byte[] setEncoding(String name) {
    if (closed) {
      throw new IllegalStateException("REFUSED: HsHandle setEncoding after close");
    }
    IconvOps.ParsedEncoding parsed = IconvOps.parseEncoding(name);
    byte[] flushed = flushEncodingBuffer();
    handleEncoding = parsed.codeset();
    handleEncodingMode = parsed.mode();
    return flushed;
  }

  /** Switch encoding with an explicit mode; flush semantics as {@link #setEncoding(String)}. */
  public synchronized byte[] setEncoding(String name, IconvOps.ErrorMode mode) {
    if (mode == null) {
      throw new IllegalStateException("REFUSED: HsHandle setEncoding with null error mode");
    }
    if (closed) {
      throw new IllegalStateException("REFUSED: HsHandle setEncoding after close");
    }
    String codeset = IconvOps.canonicalCodeset(name);
    byte[] flushed = flushEncodingBuffer();
    handleEncoding = codeset;
    handleEncodingMode = mode;
    return flushed;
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
      // w309: remove the root inside the claim, on the same monitor
      // invoke() fetches under, so a racing invoke either linearizes
      // before this claim (fetch succeeds) or after it (sees closed and
      // refuses) -- never fetches a root a completed close has dropped.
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
    Closure closure;
    synchronized (this) {
      // w309: check-and-fetch under the close claim's monitor (see
      // close()). The previous unsynchronized double-check still left a
      // window between the second closed read and evaluate() where a
      // racing close could complete yet the closure ran anyway.
      if (closed) {
        throw new IllegalStateException("HsHandle already closed");
      }
      closure = ROOTS.get(rootId);
      if (closure == null) {
        throw new IllegalStateException("HsHandle already closed");
      }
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
      // Note [HsHandle result lifetime]
      // runUntilIdle releases the terminal fiber's register banks. Capture
      // the single WHNF in this invocation's stop frame before that release.
      // The private scheduler has no other carrier running during setup.
      EnterRoot root = new EnterRoot(closure);
      fiber.popR();
      fiber.pushInfo(root.stop);
      fiber.next = root.entry();
      scheduler.runUntilIdle();
      finish(fiber);
      return root.result;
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
    private final Info stop = Info.block(this, 1, Abi.STOP, "hs-handle-stop", 0, 1, 0, 0);
    private Object result;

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
      if (label == 1) {
        f.popR();
        result = f.r[0];
        return Abi.DONE;
      }
      f.r[0] = closure;
      return Abi.ENTER;
    }

    @Override
    public int unwind(Fiber f) {
      f.popR();
      return f.uncaught();
    }

    @Override
    public Info info(int label) {
      return label == 1 ? stop : self;
    }
  }
}
