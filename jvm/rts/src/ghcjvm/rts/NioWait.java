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
import java.util.Objects;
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
 *
 * <p>Blocker shape (Goal 0024 NIOWAIT-BLOCKER-ADOPTED): the per-wait {@link
 * Registration} is the {@link Blocker}, so {@code blockedOn} stays a {@code
 * Registration} and every instanceof classifier (interruptibility, thread
 * status, snapshot park class) keeps working. Parks validate before any
 * mutation via {@link Fiber#park} under {@link RtsLock#LOCK}; terminal and
 * cancel membership decisions run under that guard while completions post
 * outside it. MVar-style unlink-in-cancel for genuinely live waits; a
 * selected-but-unapplied completion (readiness, public cancel, close) is
 * settled at selection and stays in explicitly traced service state until
 * the owner applies it exactly via {@link Registration#afterWake} — never
 * pruned at selection, never from a late-async cancel.
 *
 * <p>Lock-order rule (three locks, never nested in any order — every
 * critical section holds exactly one): {@link RtsLock#LOCK} guards the
 * waiter registry ({@code regs}/{@code edges}), per-wait settlement,
 * park/link, and terminal/cancel membership. {@code creditLock} guards
 * only the wake budget ({@code pendingSignals} increment, consumption,
 * and failure rollback). {@code transportLock} serializes the transport
 * lifecycle ({@code register}, {@code selectNow}, selected-keys scan,
 * drain, close/teardown, {@code sourceKey} publish/null). {@link
 * #waitReadable} takes transport then waiter guard; {@link #close} claims
 * {@code closed}, selects waiters, then tears down; {@link #poll} takes
 * transport, credit, waiter guard in sequence; {@link #signal} holds only
 * {@code creditLock} (a concurrent close surfaces there as {@link
 * IOException} with rollback, as before).
 */
public final class NioWait implements AutoCloseable {
  public static final class Registration implements Blocker {
    /** Owning service; null only for direct-constructed orphans (tests). */
    final NioWait service;
    final long token;
    final Fiber fiber;
    final WaitEdge edge;
    /**
     * Selected or unlinked under {@link RtsLock#LOCK}. Set at readiness
     * selection, public cancel, owner/async unlink, and close selection;
     * never cleared. Read only under that guard.
     */
    boolean settled;
    /** True once {@link #link} counted this wait in {@code liveWaiters}. */
    boolean linked;

    Registration(long token, Fiber fiber, WaitEdge edge) {
      this(null, token, fiber, edge);
    }

    Registration(NioWait service, long token, Fiber fiber, WaitEdge edge) {
      this.service = service;
      this.token = token;
      this.fiber = fiber;
      this.edge = edge;
    }

    @Override
    public Interruptibility interruptibility() {
      return Interruptibility.INTERRUPTIBLE;
    }

    /**
     * Link this wait into the service registry and traced edges. Called by
     * {@link Fiber#park} under {@link RtsLock#LOCK} after all park
     * validation, so a refused park enqueues nothing.
     */
    @Override
    public void link(Fiber fiber, WaitEdge edge) {
      if (fiber != this.fiber || edge != this.edge) {
        throw new IllegalStateException("nio link without the parked (fiber, edge)");
      }
      if (service == null) {
        throw new IllegalStateException("nio link without a service");
      }
      service.regs.add(this);
      service.edges.add(edge);
      linked = true;
      service.liveWaiters.incrementAndGet();
    }

    /**
     * Owner/async cancel with exact {@code (fiber, token)} identity. A live
     * (BLOCKED-edge) wait is settled and unlinked from the registry and
     * traced state ({@link CancelResult#REMOVED}). Anything else — identity
     * mismatch, a settled edge (readiness-selected, publicly cancelled, or
     * close-selected), or an orphan registration — reports {@link
     * CancelResult#LOST} without mutation, so a selected-but-unapplied
     * completion is never undone and stays traced for the owner apply. The
     * owner wake/close apply's {@code cancel} likewise observes {@code LOST};
     * the accepted exact-token apply completes cleanup via {@link #afterWake}
     * after detach. A late-async cancel never calls {@code afterWake}.
     */
    @Override
    public CancelResult cancel(Fiber fiber, Object token) {
      NioWait svc = service;
      if (svc == null) {
        return CancelResult.LOST;
      }
      synchronized (RtsLock.LOCK) {
        if (fiber != this.fiber || token != this.edge) {
          return CancelResult.LOST;
        }
        if (edge.state() != WaitEdge.State.BLOCKED) {
          return CancelResult.LOST;
        }
        svc.markSettledLocked(this);
        edge.tryCancel();
        svc.regs.remove(this);
        svc.pruneEdgeLocked(edge);
        svc.trace.add("nio-cancel");
        return CancelResult.REMOVED;
      }
    }

    /**
     * Owner completion-application prune: removes exactly this {@code (fiber,
     * token)} wait from the registry and traced state. Invoked by the owner
     * after detach on both the wake path and the accepted exact-token close
     * path (a late-async cancel never calls this). Foreign identities are a
     * no-op.
     */
    @Override
    public void afterWake(Fiber fiber, Object token) {
      NioWait svc = service;
      if (svc == null || fiber != this.fiber || token != this.edge) {
        return;
      }
      synchronized (RtsLock.LOCK) {
        svc.regs.remove(this);
        svc.pruneEdgeLocked(this.edge);
      }
    }

    /**
     * Service cancel/driver settlement: settle without clearing blockedOn.
     * Caller holds {@link RtsLock#LOCK} (select/cancel/terminal-under-guard,
     * post-outside discipline).
     */
    boolean cancelSelf() {
      if (settled) {
        return false;
      }
      if (service != null) {
        service.markSettledLocked(this);
      } else {
        settled = true;
      }
      // Do not clear blockedOn (Decision 2); owner apply does.
      return edge.tryCancel();
    }
  }

  /**
   * Transport selector/pipe. Published safely by final-field semantics;
   * every post-construction lifecycle step (register, selectNow,
   * selected-keys scan, drain, teardown) runs under {@link #transportLock}
   * — except {@link #signal}'s credit-guarded sink write, which
   * deliberately stays outside it (nesting {@code transportLock} with
   * {@code creditLock} is forbidden) and treats a concurrent close as a
   * rolled-back {@link IOException}.
   */
  private final Selector selector;
  private final Pipe pipe;
  /**
   * Lazily registered source key. Guarded by {@link #transportLock}:
   * published by {@link #waitReadable}, cancelled and nulled by the single
   * close teardown, so concurrent closes cannot null-dereference into a
   * spurious {@link IOException} (F2).
   */
  private SelectionKey sourceKey;
  /**
   * Serializes the transport lifecycle (register/selectNow/scan/drain/
   * close/teardown, {@code sourceKey} publish/null). Never nested with
   * {@link RtsLock#LOCK} or {@code creditLock} in either order.
   * Mutual exclusion plus {@link #close}'s claim-before-teardown program
   * order give every transport step ordered after close teardown a
   * happens-before edge to the {@code closed} claim, so a park concurrent
   * with close either registers before teardown (and then links before
   * close selection and is picked up, or refuses at the waiter-guard
   * re-check) or observes {@code closed} and refuses with {@link
   * ClosedChannelException} before any register can observe a torn-down
   * selector — never an unchecked escape, never a stranded waiter (F1).
   */
  private final Object transportLock = new Object();
  private final List<String> trace;
  /**
   * Explicitly traced service state: live waits plus selected-but-unapplied
   * completions (readiness wakes, public-cancel wakes, posted closes).
   * Guarded by {@link RtsLock#LOCK}; pruned exactly at owner apply/unlink,
   * never at selection.
   */
  private final List<WaitEdge> edges = new ArrayList<>();
  /**
   * Waiter registry shadowing {@link #edges}: live waits plus
   * selected-but-unapplied completions. Guarded by {@link RtsLock#LOCK}
   * (same guard, same prune points). Selection skips settled entries, so a
   * retained completion is never reselected.
   */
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
   * in signal). Lock-order rule: never nested with {@link RtsLock#LOCK} or
   * {@link #transportLock} in either order — {@link #signal} holds only
   * this lock, waiter paths hold only {@link RtsLock#LOCK}, transport steps
   * hold only {@link #transportLock}, and {@link #poll} takes the three in
   * sequence (transport, consume, release, select).
   */
  private final Object creditLock = new Object();
  /**
   * D005 per-instance selectNow fault (null on every production path).
   * Final and set at construction; {@link #selectNowTransport} consults it
   * once per poll under {@link #transportLock}; the hook itself takes no
   * lock.
   */
  private final SelectNowFault selectNowFault;

  /**
   * Wave 10: live (registered but unsettled) waiter hint for the
   * zero-registration {@link #poll} fast path. Incremented at {@link
   * Registration#link}, decremented at every settled transition (readiness
   * selection, public cancel, owner/async cancel, close selection), all
   * under {@link RtsLock#LOCK}; the atomic makes the fast-path read
   * lock-free. A hint only: over-counting merely skips fewer fast paths,
   * under-counting is still safe because the fast path additionally
   * requires zero signal credits (every pipe byte pairs with a credit).
   * Allocation-free on the steady-state path; retains zero guest roots.
   */
  private final AtomicInteger liveWaiters = new AtomicInteger();
  /**
   * Wave 10: {@link #selectNowTransport} attempts since construction.
   * Guarded by {@link #transportLock} (every increment runs there); a
   * diagnostic counter only, allocation-free, retaining zero guest roots.
   */
  private long selectNowCalls;

  /**
   * Service closed flag. Claimed once (volatile write) at {@link #close}
   * entry, before waiter selection and before teardown: the claim's program
   * order ahead of close's own {@link RtsLock#LOCK} and {@link
   * #transportLock} sections gives every later waiter-guard re-check and
   * every transport step ordered after teardown a happens-before edge to
   * it. The unguarded fast-path reads ({@link #waitReadable}, {@link
   * #signal}, {@link #poll}) are fail-fast only; the authoritative
   * decisions are the guarded re-checks.
   */
  private volatile boolean closed;
  /**
   * Close-teardown once-guard. Guarded by {@link #transportLock}: the first
   * closer to reach teardown runs it, every concurrent or later close
   * skips it silently, so close is fully idempotent without races (F2).
   */
  private boolean teardownDone;

  /**
   * Failure-injectable acquisition step for the construction-ownership
   * probe. Production passes {@code Selector::open}/{@code Pipe::open};
   * the probe scripts acquisition and channel failures. Package-visible
   * for the in-package probe only.
   */
  interface ChannelOpener<T> {
    T open() throws IOException;
  }

  /**
   * D005 per-instance poll-transport fault for the deterministic regression
   * probe. Null on every production path; the probe installs a hook that
   * throws a terminal {@link IOException} from the selectNow step. Never a
   * global or mutable hook: a final per-instance field, consulted once per
   * poll under {@link #transportLock} (the hook itself takes no lock).
   * Package-visible for the in-package probe only.
   */
  interface SelectNowFault {
    int selectNow(Selector selector) throws IOException;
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
    this(trace, selOpen, pipeOpen, null);
  }

  /**
   * Full construction path with injectable acquisition and an optional
   * per-instance selectNow fault (D005 probe seam; production passes null).
   */
  NioWait(
      List<String> trace,
      ChannelOpener<Selector> selOpen,
      ChannelOpener<Pipe> pipeOpen,
      SelectNowFault selectNowFault)
      throws IOException {
    this.selectNowFault = selectNowFault;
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
   * Owner discipline for the park path (P1-4, O2T-2). A carrier that is
   * neither the capability owner nor the fiber's registered bound carrier
   * (See Note [Bound carrier park admission] in {@link Scheduler}) is
   * refused loudly with no mutation. The bound owner, the fiber's own
   * bound carrier, and the unbound/schedulerless legacy path park as
   * before.
   * RUNNING/ResumePoint preconditions are enforced by {@link Fiber#park}
   * (Goal 0024 NIO Blocker migration); O2T-2-era no-ResumePoint NIO parks now
   * observe the refusal.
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
      throw coldNoCap(cap);
    }
    Thread owner = s.caps.get(cap).carrier;
    Thread self = Thread.currentThread();
    if (owner == null || owner == self || s.isBoundCarrierFor(fiber, self)) {
      return;
    }
    refuseForeign(fiber);
  }

  /** Cold bad-cap refusal: message byte-identical, built off the park path. */
  private static IllegalStateException coldNoCap(int cap) {
    return new IllegalStateException("nio: fiber cap " + cap + " names no capability");
  }

  /** Cold foreign-carrier refusal: traces under the guard, then throws. Never returns. */
  private void refuseForeign(Fiber fiber) {
    synchronized (RtsLock.LOCK) {
      trace.add(coldForeignTrace(fiber.id));
    }
    throw coldForeignEx(fiber.id);
  }

  /** Cold foreign-carrier trace label: the concatenation lives off the park path. */
  private static String coldForeignTrace(long fiberId) {
    return "nio-refuse-foreign " + fiberId;
  }

  /** Cold foreign-carrier refusal: message byte-identical, built off the park path. */
  private static IllegalStateException coldForeignEx(long fiberId) {
    return new IllegalStateException("nio: foreign carrier parks fiber " + fiberId);
  }

  /**
   * Block {@code fiber} until the pipe source is readable. Validation
   * (foreign carrier, closed, ResumePoint, RUNNING) precedes every waiter
   * mutation: a refused park throws and leaves the run queue, the service
   * registry, and the fiber fields unchanged. A valid park links via {@link
   * Fiber#park} (BLOCKED + dequeue under {@link RtsLock#LOCK}). The lazy
   * selector registration runs under {@link #transportLock} before the
   * waiter guard; it is idempotent channel setup, not waiter state, and
   * its guarded {@code closed} check refuses with {@link
   * ClosedChannelException} before any register can observe a torn-down
   * selector. The closed re-check inside the waiter guard then linearizes
   * park against {@link #close}, so a park concurrent with close either
   * links before close selection (and is picked up) or refuses with {@link
   * ClosedChannelException} — never an unchecked escape, never stranded
   * (F1).
   */
  public Registration waitReadable(Fiber fiber) throws ClosedChannelException {
    // w287-p01: argument validation precedes the closed fast-fail, so a
    // null fiber always surfaces as NullPointerException (fail-fast)
    // instead of being masked as ClosedChannelException once closed.
    Objects.requireNonNull(fiber, "fiber");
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
    Registration reg = new Registration(this, token, fiber, edge);
    synchronized (transportLock) {
      if (closed) {
        throw new ClosedChannelException();
      }
      if (sourceKey == null || !sourceKey.isValid()) {
        sourceKey = pipe.source().register(selector, SelectionKey.OP_READ, null);
      }
    }
    synchronized (RtsLock.LOCK) {
      if (closed) {
        throw new ClosedChannelException();
      }
      Fiber.park(fiber, reg, edge);
      trace.add("nio-wait");
    }
    return reg;
  }

  /**
   * Shared single signal byte: every {@link #signal} writes the same value,
   * so the per-signal array allocation folds into this constant. Wrapping
   * creates a fresh position cursor per call over the shared array; the
   * sink write only reads, so concurrent signals are safe.
   */
  private static final byte[] SIGNAL_BYTE = {1};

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
      // Saturate instead of wrapping: a wrapped-negative credit is
      // clamped to a zero wake budget by poll, silently losing wakes
      // for a readable pipe. Credit mutation is serialized by this
      // lock, so the check-then-increment cannot race consumption.
      boolean credited = pendingSignals.get() < Integer.MAX_VALUE;
      if (credited) {
        pendingSignals.incrementAndGet();
      }
      ByteBuffer one = ByteBuffer.wrap(SIGNAL_BYTE);
      try {
        pipe.sink().write(one);
      } catch (IOException e) {
        if (credited) {
          pendingSignals.decrementAndGet();
        }
        throw e;
      }
    }
  }

  /**
   * Drain one readiness batch. Three phases in sequence, never nested:
   * transport (guarded {@code closed} re-check, {@code selectNow},
   * selected-keys scan, drain) under {@link #transportLock}; credit
   * consumption under {@code creditLock}; waiter selection under {@link
   * RtsLock#LOCK}; wake posts outside every guard. A poll concurrent with
   * close either scans before teardown (and its waiter race resolves by
   * settlement: woken or close-picked, exactly once) or observes {@code
   * closed} and returns 0.
   *
   * <p>D005 terminal transport failure: a transport {@link IOException}
   * that is not benign shutdown (anything other than {@link
   * ClosedSelectorException}, {@link CancelledKeyException}, or {@link
   * ClosedChannelException}, which keep their return-0 behavior) fails the
   * service closed via {@link #close} — exact-token {@code postClosed} /
   * {@code RESOURCE_CLOSED} owner messages for every live waiter — and the
   * original exception is rethrown (a fatal/invariant teardown failure from
   * the close propagates instead, with the original as suppressed evidence).
   * This is service failure, never successful readiness: no readiness winner
   * is selected on this path. Already-selected (settled) completions are
   * untouched ({@link #close} skips them) and selected-unapplied roots stay
   * traced until owner apply.
   */
  public int poll() throws IOException {
    if (closed) {
      return 0;
    }
    // Wave 10 zero-registration fast path: the selector watches only the
    // internal wakeup pipe, and every pipe byte pairs with exactly one
    // signal credit (a full pipe keeps its credit with the selector already
    // readable, P1-2). With no credits pending and no live waiters,
    // selectNow() cannot observe anything new, so skip the kernel syscall
    // entirely. Selected-but-unapplied completions stay in explicitly
    // traced service state until the owner applies them — nothing here
    // needs the transport step. A concurrent signal, registration, or
    // close is picked up by the next ingress poll under the bounded
    // per-capability cadence, so no wakeup is lost, only deferred.
    if (pendingSignals.get() == 0 && liveWaiters.get() == 0) {
      return 0;
    }
    boolean readable;
    // D005: recorded inside the transport section, acted on only after
    // leaving it. Failing the service closed calls close(), which takes
    // RtsLock then transportLock in sequence — invoking it under
    // transportLock here would reverse the lock order.
    IOException transportFailure = null;
    synchronized (transportLock) {
      if (closed) {
        return 0;
      }
      int n;
      try {
        n = selectNowTransport();
      } catch (ClosedSelectorException | CancelledKeyException e) {
        return 0;
      } catch (IOException e) {
        transportFailure = e;
        n = 0;
      }
      readable = false;
      if (transportFailure == null) {
        if (n == 0) {
          return 0;
        }
        try {
          for (Iterator<SelectionKey> it = selector.selectedKeys().iterator(); it.hasNext(); ) {
            SelectionKey key = it.next();
            it.remove();
            if (!isReadableKey(key)) {
              continue;
            }
            drainSource();
            readable = true;
            break;
          }
        } catch (ClosedChannelException | CancelledKeyException | ClosedSelectorException e) {
          return 0;
        } catch (IOException e) {
          transportFailure = e;
        }
      }
      if (transportFailure == null && !readable) {
        return 0;
      }
    }
    if (transportFailure != null) {
      failClosedTransport(transportFailure);
    }
    // One wake per observed signal (P1-2): the credit count — not the
    // drained byte count — is the budget. Surplus beyond the unsettled
    // waiters is dropped (Decision 1: no wake credits for later parks).
    // Consumption holds creditLock so a concurrently failing signal
    // rolls back before its credit can be observed (rollback fix).
    int budget;
    synchronized (creditLock) {
      // w287-p01: clamp at zero so a (practically unreachable) credit
      // counter overflow can never become a negative wake budget that
      // selection would misread; surplus handling stays in selectAndPost.
      budget = Math.max(0, pendingSignals.getAndSet(0));
    }
    // Selection (membership + settle + trace) runs under RtsLock; the
    // wake posts run outside the guard. A selected completion stays in
    // traced service state until the owner applies it exactly.
    return selectAndPost(budget);
  }

  /**
   * B3 selection tail of {@link #poll}: settles up to {@code budget}
   * unsettled waiters under {@link RtsLock#LOCK}, then posts their wakes
   * outside the guard. The winner list is allocated lazily, so an empty
   * selection costs no allocation.
   */
  private int selectAndPost(int budget) {
    List<Registration> chosen = null;
    synchronized (RtsLock.LOCK) {
      for (Registration reg : regs) {
        if (reg.settled) {
          continue;
        }
        if (chosen != null && chosen.size() >= budget) {
          break;
        }
        if (chosen == null && budget <= 0) {
          break;
        }
        if (!reg.edge.tryAwake()) {
          continue;
        }
        markSettledLocked(reg);
        trace.add("nio-ready");
        if (chosen == null) {
          chosen = new ArrayList<>();
        }
        chosen.add(reg);
      }
    }
    if (chosen == null) {
      return 0;
    }
    for (Registration reg : chosen) {
      postWake(reg);
    }
    return chosen.size();
  }

  /**
   * Per-thread drain buffer: the source drain runs synchronously inside one
   * {@link #poll} on the calling thread, so reusing a thread-local 64-byte
   * buffer removes the per-readable-poll allocation with no sharing.
   */
  private static final ThreadLocal<ByteBuffer> DRAIN_BUF =
      ThreadLocal.withInitial(() -> ByteBuffer.allocate(64));

  /**
   * Whether a selected key is genuinely readable (w287-p01): the key must
   * still be valid, and {@code OP_READ} must appear in <em>both</em> the
   * ready ops and the interest ops. Trusting ready ops alone would wake on
   * a write-ready or since-deregistered readable bit. Package-private for
   * the w287 triad probe. May throw {@link CancelledKeyException} from an
   * accessor when a concurrent cancel lands; {@link #poll} already maps
   * that shape to its return-0 quiet path.
   */
  static boolean isReadableKey(SelectionKey key) {
    if (!key.isValid()) {
      return false;
    }
    return (key.readyOps() & key.interestOps() & SelectionKey.OP_READ) != 0;
  }

  /**
   * Upper bound on one drain pass, in reads (w287-p01): the wakeup pipe
   * holds at most 64&nbsp;KiB, i.e. 1024 reads of the 64-byte {@link
   * #DRAIN_BUF}, so a full pass always fits the bound. The bound exists
   * only so a writer flooding {@link #signal} concurrently can never keep
   * one {@link #poll} draining forever: leftover bytes simply keep the
   * selector readable for the next poll.
   */
  private static final int MAX_DRAIN_READS = 1024;

  /**
   * Drain the source channel. Caller holds {@link #transportLock}, so a
   * concurrent close cannot tear the channel down mid-drain.
   */
  private void drainSource() throws IOException {
    ByteBuffer buf = DRAIN_BUF.get();
    buf.clear();
    for (int reads = 0; reads < MAX_DRAIN_READS; reads++) {
      if (pipe.source().read(buf) <= 0) {
        return;
      }
      buf.clear();
    }
  }

  /**
   * SelectNow step with the per-instance D005 probe fault. Production passes
   * a null fault and calls the selector directly (one final-field check);
   * the probe hook throws its terminal {@link IOException} instead. Caller
   * holds {@link #transportLock}; the hook itself takes no lock.
   */
  private int selectNowTransport() throws IOException {
    SelectNowFault fault = selectNowFault;
    selectNowCalls++;
    if (fault != null) {
      return fault.selectNow(selector);
    }
    return selector.selectNow();
  }

  /**
   * Wave 10: record one settled transition on {@code reg}. Caller holds
   * {@link RtsLock#LOCK}. Idempotent: an already-settled registration keeps
   * its state and the live-waiter hint is decremented exactly once.
   */
  private void markSettledLocked(Registration reg) {
    if (!reg.settled) {
      reg.settled = true;
      // Only a linked wait was counted; settling a never-linked reg
      // (public cancel of a direct-constructed registration) must not
      // drive the hint negative and disable the poll fast path forever.
      if (reg.linked) {
        liveWaiters.decrementAndGet();
      }
    }
  }

  /**
   * Wave 10: {@link #selectNowTransport} attempts since construction, for
   * scheduler-ingress regression probes. Takes only {@link #transportLock};
   * allocation-free, retains no guest roots.
   */
  long selectNowCalls() {
    synchronized (transportLock) {
      return selectNowCalls;
    }
  }

  /**
   * Wave 10: current live (registered, unsettled) waiter count, for
   * scheduler-ingress regression probes. Lock-free read of the hint;
   * allocation-free, retains no guest roots.
   */
  int liveWaiterCount() {
    return liveWaiters.get();
  }

  /**
   * D005 terminal transport failure: fail the service closed, then rethrow
   * the original failure. Runs strictly outside {@link #transportLock},
   * {@link RtsLock#LOCK}, and {@code creditLock} ({@link #close} takes
   * {@link RtsLock#LOCK} then {@link #transportLock} in sequence, so calling
   * it under any guard would reverse the lock order). The close posts
   * exact-token {@code postClosed} / {@code RESOURCE_CLOSED} owner messages
   * for every live waiter while skipping already-settled readiness/cancel
   * winners, so no pending waiter strands and no winner is duplicated. A
   * checked teardown failure from the close is suppressed onto the original,
   * which is then rethrown; a fatal/invariant teardown failure ({@link
   * RuntimeException} or {@link Error}) propagates instead — never suppressed
   * into the transport {@link IOException} that {@link
   * Scheduler#pollIngress} ignores — with the original preserved as
   * suppressed evidence. Either way the service stands failed closed: the
   * closed claim and the waiter closes precede teardown. Never returns
   * normally.
   */
  private void failClosedTransport(IOException failure) throws IOException {
    try {
      close();
    } catch (IOException closeFailure) {
      if (closeFailure != failure) {
        failure.addSuppressed(closeFailure);
      }
      throw failure;
    } catch (RuntimeException | Error teardownProblem) {
      teardownProblem.addSuppressed(failure);
      throw teardownProblem;
    }
    throw failure;
  }

  /**
   * Cancel a registration and post a wake so cancel cannot strand a fiber
   * (aligned with {@link TimerService#cancel}). Settlement runs under {@link
   * RtsLock#LOCK}; the wake posts outside the guard. The unapplied wake stays
   * in traced service state until the owner applies it ({@link
   * Registration#afterWake}); already-settled registrations report {@code
   * false} and post nothing (exactly-once completion).
   */
  public boolean cancel(Registration reg) {
    synchronized (RtsLock.LOCK) {
      if (!reg.cancelSelf()) {
        return false;
      }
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

  /**
   * Explicitly traced service state (M3 plus selected-unapplied retention):
   * live BLOCKED edges and completions selected but not yet applied by the
   * owner (readiness wakes, public-cancel wakes, posted closes). Pruned
   * exactly at owner apply/unlink.
   */
  public List<WaitEdge> waitEdges() {
    synchronized (RtsLock.LOCK) {
      return List.copyOf(edges);
    }
  }

  /**
   * Caller holds {@link RtsLock#LOCK}. Removes every {@code e} by identity.
   * Indexed loop instead of {@code removeIf}: no lambda, no capture, and no
   * per-call predicate allocation on the cancel/apply path.
   */
  private void pruneEdgeLocked(WaitEdge e) {
    for (int i = edges.size() - 1; i >= 0; i--) {
      if (edges.get(i) == e) {
        edges.remove(i);
      }
    }
  }

  /**
   * Tear down: post {@link HsException#RESOURCE_CLOSED} for every live waiter
   * via {@link Waker#postToOwner}; never clear {@code blockedOn} here.
   * Selection runs under {@link RtsLock#LOCK}, posts outside. Already-settled
   * waits are skipped, so each live wait posts exactly once and close is
   * idempotent. Selection settles the edge (BLOCKED to CANCELLED), so a
   * before-owner late-async cancel reports {@link CancelResult#LOST} with the
   * wait and the traced root retained; a selected close stays traced until
   * the owner close-apply prunes it via {@link Registration#afterWake}.
   * Selector and channel teardown runs under {@link #transportLock} after
   * selection and posts, exactly once per service (a concurrent or later
   * close skips it silently), so close is fully idempotent without races
   * (F2). Teardown never runs under {@link RtsLock#LOCK}.
   */
  @Override
  public void close() throws IOException {
    closed = true;
    List<Registration> pending = new ArrayList<>();
    synchronized (RtsLock.LOCK) {
      trace.add("nio-close");
      for (Registration reg : regs) {
        if (reg.settled) {
          continue;
        }
        markSettledLocked(reg);
        reg.edge.tryCancel();
        pending.add(reg);
      }
      // Retained in regs/edges until the owner close-apply prunes each wait
      // via Registration.afterWake; no prune or clear here.
    }
    for (Registration reg : pending) {
      postClosed(reg);
    }
    IOException first = null;
    synchronized (transportLock) {
      if (!teardownDone) {
        teardownDone = true;
        first = teardownLocked();
      }
    }
    if (first != null) {
      throw first;
    }
  }

  /**
   * Single teardown pass. Caller holds {@link #transportLock} with {@link
   * #teardownDone} freshly claimed, so this runs exactly once per service:
   * the key is read into a local before cancel-and-null, and every channel
   * close is attempted with the first failure returned for {@link #close}
   * to rethrow. Never throws itself.
   */
  private IOException teardownLocked() {
    IOException first = null;
    SelectionKey key = sourceKey;
    sourceKey = null;
    if (key != null) {
      try {
        key.cancel();
      } catch (RuntimeException e) {
        first = new IOException("sourceKey cancel", e);
      }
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
    return first;
  }
}
