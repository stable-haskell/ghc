// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.IOException;
import java.util.List;

/**
 * Production event-manager attach for the single-capability {@code --io}
 * bootstrap (Goal 0024, post-R4 milestone).
 *
 * <p>Creates the real {@link TimerService} ({@link TimerService.Mode#REAL},
 * driven by {@link Scheduler#pollIngress} — no private driver thread) and the
 * sandboxed {@link NioWait} device on the scheduler's shared {@link
 * Scheduler#trace}, and attaches both through the existing {@link
 * Scheduler#attachTimers} / {@link Scheduler#attachNio} ingress contracts.
 * Wake/close semantics are exactly the attached services' own: {@link
 * Waker#postToOwner} ingress, owner-only apply, Decision-2 foreign close
 * ({@code RESOURCE_CLOSED} via {@link MessageBlockedIndefinitely}).
 *
 * <p>Teardown is owned by {@link Scheduler#shutdown} (timers shutdown, then
 * best-effort {@code nio.close}, then final drain and settle). The returned
 * handle is a read-only accessor for later primop wiring; it has no close
 * method so a second close path cannot be introduced.
 */
public final class StartupEvents {
  private StartupEvents() {}

  /*
   * Note [Cold-Start Silent Event Trace]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The production cold path (`ghcjvm.fastRuntime`, set by every real
   * `java -jar` launch before any scheduler exists) runs the event
   * services silent: timer and NIO events discard instead of retaining.
   * The previous shape passed `StmTxn.NO_TRACE` here, which forced the
   * whole STM subsystem (`StmTxn` plus its anonymous trace list) to load
   * and verify on EVERY cold fork — including programs that never touch
   * STM — adding class-load cost to the fixed ~300-700ms startup budget
   * for no behavioral effect (the trace was already discarded either
   * way). This file therefore owns a local silent list with the exact
   * `NO_TRACE` shape (identity-free: `add` returns false and retains
   * nothing, `get`/`size` describe an empty list, sharing across threads
   * needs no lock), so production attach stays silent without loading
   * STM. `TimerService.note` still consults its own `NO_TRACE` identity
   * check and simply appends the (already built) event string into the
   * discard list; `NioWait` appends directly exactly as it did into the
   * discarding scheduler trace. No event is retained, no exception or
   * return value changes, and the `recordsTrace()` branch keeps the real
   * scheduler trace untouched.
   */

  /**
   * Local silent trace for production attach (See Note [Cold-Start
   * Silent Event Trace]): the exact `StmTxn#NO_TRACE` discard shape,
   * without loading the STM subsystem on non-STM cold starts.
   *
   * <p>w291-e12: the discard list is a named nested class instead of an
   * anonymous inner class, so {@code StartupEvents} class initialization
   * no longer spins and verifies the synthetic {@code StartupEvents$1}
   * class on every cold fork. {@link #SILENT} is the named singleton
   * itself: same instance identity for every pre-existing reader, same
   * discard verdicts.
   */
  static final List<String> SILENT = SilentTrace.INSTANCE;

  /** Named discard-list singleton (See {@link #SILENT}): no synthetic class spin at load. */
  private static final class SilentTrace extends java.util.AbstractList<String> {
    static final SilentTrace INSTANCE = new SilentTrace();

    private SilentTrace() {}

    @Override
    public boolean add(String s) {
      return false;
    }

    @Override
    public String get(int index) {
      throw new IndexOutOfBoundsException();
    }

    @Override
    public int size() {
      return 0;
    }
  }

  /** Read-only view of the event services attached to a scheduler. */
  public static final class Handle {
    private final TimerService timers;
    private final NioWait nio;

    private Handle(TimerService timers, NioWait nio) {
      this.timers = timers;
      this.nio = nio;
    }

    /** The attached real-mode timer service. */
    public TimerService timers() {
      return timers;
    }

    /** The attached NIO wait device. */
    public NioWait nio() {
      return nio;
    }
  }

  /**
   * Deterministic startup init for the user-event log (native {@code
   * initEventLogging} analogue).
   *
   * <p>Sets the shared {@link TraceSink} gate to {@code enable} before any
   * fiber runs: the same input always yields the same gate state (enabling
   * twice, or disabling twice, is a no-op the second time), and while the
   * gate is off no event is recorded, dropped, or counted. Production still
   * starts disabled until flag plumbing passes the equivalent of native
   * {@code -l}; the launcher calls this exactly once with the parsed flag.
   * This class is outside the guest {@link Loader} allowlist, so the entry
   * stays host-only.
   *
   * @param enable true to record {@code traceEvent#} / {@code
   *     traceBinaryEvent#} / {@code traceMarker#} posts, false to discard them
   */
  public static void initEventLogging(boolean enable) {
    // See Note [Cold-Start Event-Logging Gate].
    if (eventLoggingOn == enable) {
      return;
    }
    synchronized (EVENT_GATE_LOCK) {
      if (eventLoggingOn == enable) {
        return;
      }
      TraceSink.setEnabled(enable);
      eventLoggingOn = enable;
    }
  }

  /*
   * Note [Cold-Start Event-Logging Gate]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * `RtsFlags` calls `initEventLogging` on EVERY launch (the `-l`
   * absent lane passes false), and the unconditional
   * `TraceSink.setEnabled` call loaded and initialized the whole
   * user-event sink (ring deque, counters, lock) on every cold fork --
   * including the overwhelmingly common no-event-logging launch -- for
   * a gate write that changes nothing. `TraceSink.enabled` defaults
   * to false and this class is its only toggle caller (guest bytecode
   * cannot reach the package-private setter), so the mirror below
   * starts in the sink's own default state: a same-value call returns
   * without touching `TraceSink` at all, and only a genuine transition
   * loads the sink and delegates. The mirror updates only after the
   * delegate returns, so a throwing delegate leaves the pre-call
   * state intact for a fail-closed retry; concurrent transitions
   * serialize on the class lock with a re-check inside. No event,
   * return value, or diagnostic changes on any lane. The transition
   * lock is the private {@code EVENT_GATE_LOCK}, never
   * {@code StartupEvents.class}: the Class-object monitor is the same
   * lock class-initialization bookkeeping contends on during cold
   * start, and a dedicated lock keeps the every-launch gate check
   * entirely off it (the same-value fast path never locks at all).
   */
  /** Mirror of the {@link TraceSink} gate (See Note [Cold-Start Event-Logging Gate]). */
  private static volatile boolean eventLoggingOn;

  /** Private transition lock (See Note [Cold-Start Event-Logging Gate]). */
  private static final Object EVENT_GATE_LOCK = new Object();

  /**
   * Attach real event services to {@code scheduler}.
   *
   * @param scheduler production scheduler, non-null
   * @return handle exposing the attached services
   * @throws NullPointerException if {@code scheduler} is null
   * @throws IOException if the NIO selector/pipe cannot be opened; the timer
   *     service is still attached (it cannot fail), so the caller must treat
   *     the scheduler as timer-only or fault the startup (R4 D4: internal
   *     startup faults map to {@link Abi#EXIT_FAULT})
   */
  public static Handle attach(Scheduler scheduler) throws IOException {
    if (scheduler == null) {
      throw new NullPointerException("scheduler");
    }
    TimerService timers = attachTimers(scheduler);
    NioWait nio = attachNio(scheduler);
    return new Handle(timers, nio);
  }

  /**
   * SLICE F phased attach, timers half: attach the real-mode {@link
   * TimerService} only (pure allocation, no OS channels). Cannot fail with
   * {@code IOException}; startup calls this first so the scan/link window
   * never pays for event resources. The scheduler runs no fiber between
   * this call and {@link #attachNio}, so no blocking point can observe
   * the timer-only interim.
   *
   * @param scheduler production scheduler, non-null
   * @return the attached timer service
   * @throws NullPointerException if {@code scheduler} is null
   */
  public static TimerService attachTimers(Scheduler scheduler) {
    if (scheduler == null) {
      throw new NullPointerException("scheduler");
    }
    TimerService timers =
        new TimerService(
            TimerService.Mode.REAL,
            scheduler.recordsTrace() ? scheduler.trace : SILENT);
    scheduler.attachTimers(timers);
    return timers;
  }

  /**
   * SLICE F phased attach, NIO half: create and attach the sandboxed
   * {@code NioWait} device (the {@code Selector}/{@code Pipe} pair) at the
   * last responsible moment before the run. Same failure contract as {@link
   * #attach}: a failed {@code NioWait} constructor publishes nothing (its
   * own constructor repair), timers stay attached, and the caller must
   * treat the scheduler as timer-only or fault the startup.
   *
   * @param scheduler production scheduler, non-null
   * @return the attached NIO wait device
   * @throws NullPointerException if {@code scheduler} is null
   * @throws IOException if the NIO selector/pipe cannot be opened
   */
  public static NioWait attachNio(Scheduler scheduler) throws IOException {
    if (scheduler == null) {
      throw new NullPointerException("scheduler");
    }
    // Mirror attachTimers (w288-e14): a non-recording scheduler's NIO
    // events discard into the silent trace instead of the scheduler
    // trace list. On every reachable shape both lists discard
    // identically (the committed fast runtime never retains), so no
    // event, return value, or close semantics change.
    NioWait nio =
        new NioWait(scheduler.recordsTrace() ? scheduler.trace : SILENT);
    scheduler.attachNio(nio);
    return nio;
  }
}
