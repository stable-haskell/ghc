// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.Arena;
import java.lang.foreign.FunctionDescriptor;
import java.lang.foreign.Linker;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.SymbolLookup;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.MethodHandle;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.NoSuchElementException;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.locks.LockSupport;

/**
 * Row-specific fd readiness service for {@code waitRead#} /
 * {@code waitWrite#} (Goal 0024 fd-wait row; ADR scope in Goal 0024).
 *
 * <p>Design (review-directed): ONE bounded multiplexing daemon worker
 * runs finite native {@code poll(2)} slices OFF capability. A
 * timeout-0 inline probe on capability is a real readiness
 * observation, not fiat: ready returns {@code CONTINUE} with no
 * park. Otherwise the fiber parks ({@code INTERRUPTIBLE} lane,
 * {@code FD_READ}/{@code FD_WRITE} edges) and the worker completes
 * it via {@link MessageFdComplete}. Poll slices repeat until ready,
 * bad, cancelled, or shut down; the wait itself is unbounded and no
 * product timeout is invented.
 *
 * <p>Readiness: {@code POLLIN} (read) / {@code POLLOUT} (write),
 * plus {@code POLLHUP}/{@code POLLERR} on both directions (EOF and
 * hangup are READY; poll never consumes bytes). The subsequent
 * read/write surfaces the real condition. Spurious wakeups are
 * allowed (level-triggered re-poll); missed wakeups are forbidden.
 *
 * <p>Bad fd: {@code POLLNVAL} on a closed fd, poll-{@code EBADF},
 * and negative or huge fd values raise the pinned {@code
 * awaitEvent} IOError synchronously (observed native shape {@code
 * awaitEvent: invalid argument (Bad file descriptor)}); mid-wait
 * invalidation (close/dup2/reuse) completes {@code BAD_FD} and the
 * owner raises at wake-apply, still regardless of mask.
 * Deliberate loud divergence from native's hang (closed fd >= 24)
 * and fatal belch (fd &lt; 0 or &gt;= 1024): {@code poll(2)} has no
 * {@code FD_SETSIZE} limit, and hanging or killing the JVM for a
 * bad fd is never acceptable.
 *
 * <p>Darwin quirk: {@code poll(2)} reports open-but-unpollable
 * nodes (notably {@code /dev/null}) as {@code POLLNVAL}, where
 * {@code select(2)} and the native oracle report them by true
 * readiness. Every {@code POLLNVAL} below {@code FD_SETSIZE} is
 * therefore disambiguated by a real zero-timeout {@code
 * select(2)} observation — never by fiat, never by mere
 * openness: select-ready means ready, select-empty parks,
 * select-{@code EBADF} raises. At or above 1024 the fallback
 * is unexpressible and {@code POLLNVAL} raises (explicit
 * limit, native-fatal-aligned).
 *
 * <p>Lifecycle: submit records the {@link PosixFdTable} mutation
 * epoch; the worker NEVER holds the lifecycle lock during poll.
 * Every slice revalidates every waiter (even on timeout), and a
 * final recheck precedes each publication: any epoch change
 * invalidates to {@code BAD_FD}. Unknown fds (stdio, test pipes)
 * consult the kernel via poll itself. Residual hole, explicit:
 * fd reuse purely outside recorded paths (unrecorded close plus
 * unrecorded reopen of the same number within one slice) is
 * invisible; tests control their fds, and Hello's stdio is
 * stable. Closing it needs either fstat identity (platform
 * struct layouts) or open-site recording; both are named
 * follow-ups, not this row.
 *
 * <p>Capacity: {@value #CAPACITY} concurrent waiters; beyond that
 * the submit faults loudly. Worker death faults nothing silently:
 * unsettled waiters receive {@code blockedIndefinitely} with
 * {@code RESOURCE_CLOSED} (NioWait/TimerService close shape).
 */
public final class FdWaitOps {
  private FdWaitOps() {}

  /** poll events (identical macOS/Linux). */
  private static final int POLLIN = 0x01;
  private static final int POLLOUT = 0x04;
  private static final int POLLERR = 0x08;
  private static final int POLLHUP = 0x10;
  private static final int POLLNVAL = 0x20;

  /** Errnos consulted (identical macOS/Linux). */
  private static final int EBADF = 9;
  private static final int EINTR = 4;

  /** {@code struct pollfd}: int fd + short events + short revents. */
  private static final long POLLFD_BYTES = 8L;

  /** Max concurrent waiters; beyond this submit faults loudly. */
  static final int CAPACITY = 64;

  /** One multiplexed worker slice; slices repeat until decided. */
  private static final int SLICE_MS = 50;

  private static final Object BIND_LOCK = new Object();

  /**
   * One immutable binding record published through a single
   * volatile: no thread can observe a bound {@code poll} with a
   * missing {@code select} (split-volatile publication hazard).
   */
  private record Binding(MethodHandle poll, MethodHandle select) {}

  private static volatile Binding BOUND = null;

  /**
   * {@code fd_set} for {@code FD_SETSIZE} 1024: 128 bytes both
   * platforms. Bit {@code n} lives at byte {@code n/8}, bit {@code
   * n%8}, LSB-first on both (the 32- vs 64-bit word size is
   * invisible at the bit level), so one layout serves macOS and
   * Linux for every fd below 1024.
   */
  private static final long FD_SET_BYTES = 128L;

  /**
   * Zero {@code struct timeval}: 16 zero bytes both platforms
   * (macOS arm64: 8-byte {@code time_t} + 4-byte {@code
   * suseconds_t} + 4 pad; Linux: 8 + 8). No field is written;
   * zero-initialization is the whole timeout semantic.
   */
  private static final long TIMEVAL_BYTES = 16L;

  /**
   * Binds {@code poll} + {@code select} from the frozen libc path
   * list (shared with {@link StrerrorOps#LIBRARY_SYMBOL_PAIRS}; one
   * symbol each everywhere, no ABI-variant fallthrough).
   * Self-checks (no fd effects): {@code poll(NULL, 0, 0)} and
   * {@code select(0, NULL, NULL, NULL, {0,0})} must both return 0.
   */
  @SuppressWarnings("restricted")
  private static Binding bind() {
    Linker linker = Linker.nativeLinker();
    FunctionDescriptor pollDesc = FunctionDescriptor.of(
        ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.JAVA_INT, ValueLayout.JAVA_INT);
    FunctionDescriptor selectDesc = FunctionDescriptor.of(ValueLayout.JAVA_INT,
        ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.ADDRESS, ValueLayout.ADDRESS,
        ValueLayout.ADDRESS);
    for (String[] row : StrerrorOps.LIBRARY_SYMBOL_PAIRS) {
      String candidate = row[0];
      SymbolLookup lookup;
      try {
        lookup = SymbolLookup.libraryLookup(candidate, Arena.global());
      } catch (IllegalArgumentException | UnsatisfiedLinkError | SecurityException e) {
        continue;
      }
      try {
        MethodHandle poll = linker.downcallHandle(
            lookup.findOrThrow("poll"), pollDesc, Linker.Option.captureCallState("errno"));
        MethodHandle select = linker.downcallHandle(lookup.findOrThrow("select"),
            selectDesc, Linker.Option.captureCallState("errno"));
        try (Arena arena = Arena.ofConfined()) {
          MemorySegment state = arena.allocate(Linker.Option.captureStateLayout());
          int rc = (int) poll.invokeExact(state, MemorySegment.NULL, 0, 0);
          if (rc != 0) {
            continue;
          }
          MemorySegment tv = arena.allocate(TIMEVAL_BYTES);
          tv.fill((byte) 0);
          int src = (int) select.invokeExact(state, 0, MemorySegment.NULL, MemorySegment.NULL,
              MemorySegment.NULL, tv);
          if (src != 0) {
            continue;
          }
        }
        return new Binding(poll, select);
      } catch (UnsatisfiedLinkError | SecurityException | NoSuchElementException e) {
        continue;
      } catch (Throwable t) {
        throw new IllegalStateException("FdWaitOps: bind self-check failed on " + candidate, t);
      }
    }
    throw new IllegalStateException(
        "FdWaitOps: no native poll(2)/select(2) binding (needs --enable-native-access=ALL-UNNAMED)");
  }

  private static Binding bound() {
    Binding b = BOUND;
    if (b == null) {
      synchronized (BIND_LOCK) {
        b = BOUND;
        if (b == null) {
          b = bind();
          BOUND = b;
        }
      }
    }
    return b;
  }

  /**
   * Disambiguates a {@code POLLNVAL} by a real zero-timeout {@code
   * select(2)} observation on the oracle's own substrate: Darwin
   * reports open-but-unpollable nodes (notably {@code /dev/null})
   * as {@code POLLNVAL} from {@code poll(2)}, where {@code
   * select(2)} reports them by true readiness. No fiat: select-
   * ready means {@code READY}, select-empty means {@code WAIT}
   * (park + re-slice), select-{@code EBADF} means {@code BAD_FD}.
   * Only defined below {@code FD_SETSIZE} (1024); at or above,
   * {@code POLLNVAL} stays {@code BAD_FD} (explicit limit,
   * native-fatal-aligned: native belches there too).
   */
  static Probe selectFallback(int fd, boolean write) {
    if (fd < 0 || fd >= 1024) {
      return Probe.BAD_FD;
    }
    MethodHandle select = bound().select();
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment state = arena.allocate(Linker.Option.captureStateLayout());
      MemorySegment set = arena.allocate(FD_SET_BYTES);
      set.fill((byte) 0);
      int at = fd / 8;
      byte bit = (byte) (1 << (fd % 8));
      set.set(ValueLayout.JAVA_BYTE, at, (byte) (set.get(ValueLayout.JAVA_BYTE, at) | bit));
      MemorySegment tv = arena.allocate(TIMEVAL_BYTES);
      tv.fill((byte) 0);
      MemorySegment nil = MemorySegment.NULL;
      int rc =
          write
              ? (int) select.invokeExact(state, fd + 1, nil, set, nil, tv)
              : (int) select.invokeExact(state, fd + 1, set, nil, nil, tv);
      if (rc > 0) {
        int got = set.get(ValueLayout.JAVA_BYTE, at) & 0xFF;
        return (got & (bit & 0xFF)) != 0 ? Probe.READY : Probe.WAIT;
      }
      if (rc == 0) {
        return Probe.WAIT;
      }
      int errno = state.get(ValueLayout.JAVA_INT, 0);
      if (errno == EBADF) {
        return Probe.BAD_FD;
      }
      if (errno == EINTR) {
        return Probe.WAIT;
      }
      throw new IllegalStateException("FdWaitOps: select errno " + errno + " on fd " + fd);
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw new IllegalStateException("FdWaitOps: select call failed on fd " + fd, t);
    }
  }

  /** Single poll observation: ready, keep waiting, or bad fd. */
  enum Probe {
    READY,
    WAIT,
    BAD_FD
  }

  /**
   * One {@code poll(2)} call over a single fd. {@code EINTR} (no
   * retry budget left) reports {@code WAIT}: readiness unobserved,
   * the waiter parks and the worker re-polls. Any other poll errno
   * is OUR bug (valid args never produce it) and throws loudly.
   */
  static Probe pollOnce(int fd, boolean write, int timeoutMs, int eintrBudget) {
    MethodHandle poll = bound().poll();
    int events = write ? POLLOUT : POLLIN;
    int budget = eintrBudget;
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment state = arena.allocate(Linker.Option.captureStateLayout());
      MemorySegment set = arena.allocate(POLLFD_BYTES);
      set.set(ValueLayout.JAVA_INT, 0, fd);
      set.set(ValueLayout.JAVA_SHORT, 4, (short) events);
      set.set(ValueLayout.JAVA_SHORT, 6, (short) 0);
      for (;;) {
        int rc = (int) poll.invokeExact(state, set, 1, timeoutMs);
        if (rc > 0) {
          short revents = set.get(ValueLayout.JAVA_SHORT, 6);
          if ((revents & POLLNVAL) != 0) {
            return selectFallback(fd, write);
          }
          int readyMask = write ? (POLLOUT | POLLHUP | POLLERR) : (POLLIN | POLLHUP | POLLERR);
          return (revents & readyMask) != 0 ? Probe.READY : Probe.WAIT;
        }
        if (rc == 0) {
          return Probe.WAIT;
        }
        int errno = state.get(ValueLayout.JAVA_INT, 0);
        if (errno == EBADF) {
          return Probe.BAD_FD;
        }
        if (errno == EINTR) {
          if (budget <= 0) {
            return Probe.WAIT;
          }
          budget--;
          continue;
        }
        throw new IllegalStateException("FdWaitOps: poll errno " + errno + " on fd " + fd);
      }
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw new IllegalStateException("FdWaitOps: poll call failed on fd " + fd, t);
    }
  }

  /** Raised synchronously: the pinned {@code awaitEvent} bad-fd IOError. */
  private static int raiseBadFd(Fiber f) {
    return f.raise(new HsException(HsException.USER, RtsExceptions.awaitEventBadFd()));
  }

  /**
   * {@code waitRead#} slow entry: fd readiness or park. Returns
   * {@code Abi.BLOCK} (parked), {@code Abi.CONTINUE} (observed
   * ready, no park), {@code Abi.RAISE} (bad fd, raised
   * synchronously), or {@code Abi.FAULT} (loud resource/config
   * failure, never silent).
   */
  public static int waitRead(Fiber f, long fdLong) {
    return waitOn(f, fdLong, false);
  }

  /** {@code waitWrite#} slow entry: same contract, write direction. */
  public static int waitWrite(Fiber f, long fdLong) {
    return waitOn(f, fdLong, true);
  }

  private static int waitOn(Fiber f, long fdLong, boolean write) {
    if (f == null) {
      throw new NullPointerException("FdWaitOps fiber");
    }
    // Negative fds are IGNORED by poll(2) (would hang); huge values
    // cannot be real fds. Both raise before any wait state exists.
    if (fdLong < 0L || fdLong > (long) Integer.MAX_VALUE) {
      return raiseBadFd(f);
    }
    int fd = (int) fdLong;
    // No known-closed fast path: validity always consults the
    // kernel below (a recorded close followed by an unrecorded
    // reopen must not mis-raise). The table is for lifecycle
    // (reuse-across-time), never for current validity.
    // Inline timeout-0 observation (real poll, not fiat). EINTR with
    // no budget reports WAIT: park and let the worker re-observe.
    final Probe observed;
    try {
      observed = pollOnce(fd, write, 0, 0);
    } catch (IllegalStateException e) {
      return f.fault(e.getMessage());
    }
    if (observed == Probe.READY) {
      return Abi.CONTINUE;
    }
    if (observed == Probe.BAD_FD) {
      return raiseBadFd(f);
    }
    // Park path: death + capacity + park + record are atomic under
    // RtsLock (no TOCTOU across capabilities, no rollback needed).
    synchronized (RtsLock.LOCK) {
      if (LANE.death != null) {
        return f.fault("FdWaitOps: worker dead: " + LANE.death);
      }
      if (LANE.shutdown) {
        return f.fault("FdWaitOps: service shut down");
      }
      if (LANE.sizeLocked() >= CAPACITY) {
        return f.fault("FdWaitOps: capacity " + CAPACITY + " waiters exceeded");
      }
      long incarnation = PosixFdTable.incarnationOf(fd);
      WaitEdge edge = new WaitEdge(
          write ? WaitEdge.Kind.FD_WRITE : WaitEdge.Kind.FD_READ,
          WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
          LANE,
          f,
          LANE.nextEdge.getAndIncrement());
      LANE.linking = new Waiter(f, edge, fd, write, incarnation);
      try {
        Fiber.park(f, LANE, edge);
      } finally {
        LANE.linking = null;
      }
      if (f.state != FiberState.BLOCKED) {
        throw new IllegalStateException("park must BLOCK without wakeCredits");
      }
      if (f.scheduler != null) {
        f.scheduler.block(f);
      }
      LockSupport.unpark(LANE.worker);
      return Abi.BLOCK;
    }
  }

  /** One parked fd wait: identity, direction, lifecycle generation, outcome. */
  static final class Waiter {
    final Fiber fiber;
    final WaitEdge edge;
    final int fd;
    final boolean write;
    long incarnation;
    boolean settled;
    MessageFdComplete.Outcome outcome;

    Waiter(Fiber fiber, WaitEdge edge, int fd, boolean write, long incarnation) {
      this.fiber = fiber;
      this.edge = edge;
      this.fd = fd;
      this.write = write;
      this.incarnation = incarnation;
    }
  }

  /** True while the lane links exactly this waiter (RtsLock held). */
  static boolean hasWaiter(FdWaitLane lane, Fiber f, WaitEdge e) {
    for (Waiter w : lane.waiters) {
      if (w.fiber == f && w.edge == e) {
        return true;
      }
    }
    return false;
  }

  /** Single process-wide fd-wait lane: the waiter set, one daemon worker. */
  static final FdWaitLane LANE = new FdWaitLane("device-fdwait");

  /**
   * Row-specific lane and {@link Blocker}. Poll slices are
   * recallable, so a live waiter unlinks with {@code REMOVED}
   * (unlike in-flight foreign calls); settled or absent reports
   * {@code LOST}; {@link #afterWake} unlinks exactly at owner
   * wake-apply. Never interrupted; never cleared from the worker.
   */
  static final class FdWaitLane implements Blocker {
    final ArrayDeque<Waiter> waiters = new ArrayDeque<>();
    final AtomicLong nextEdge = new AtomicLong(0L);
    final Thread worker;
    volatile Throwable death = null;
    volatile boolean shutdown = false;
    // Submit handoff: waitOn sets the full waiter record (fd,
    // direction, incarnation) before Fiber.park; link() moves it
    // into the deque while the guard is held. RtsLock only.
    Waiter linking = null;

    FdWaitLane(String name) {
      worker = new Thread(this::run, name);
      worker.setDaemon(true);
      worker.start();
    }

    int sizeLocked() {
      return waiters.size();
    }

    @Override
    public Interruptibility interruptibility() {
      return Interruptibility.INTERRUPTIBLE;
    }

    @Override
    public void link(Fiber fiber, WaitEdge edge) {
      Waiter w = linking;
      if (w == null || w.fiber != fiber || w.edge != edge) {
        throw new IllegalStateException("FdWaitLane.link without a submitted waiter");
      }
      waiters.addLast(w);
    }

    @Override
    public CancelResult cancel(Fiber fiber, Object token) {
      synchronized (RtsLock.LOCK) {
        for (Waiter w : waiters) {
          if (w.fiber == fiber && w.edge == token) {
            if (w.settled) {
              return CancelResult.LOST;
            }
            waiters.remove(w);
            return CancelResult.REMOVED;
          }
        }
        return CancelResult.LOST;
      }
    }

    @Override
    public void afterWake(Fiber fiber, Object token) {
      waiters.removeIf(w -> w.fiber == fiber && w.edge == token);
    }

    /** Missing-token fallback direction (ThreadOps): absent means settled. */
    int statusOf(Fiber f) {
      synchronized (RtsLock.LOCK) {
        for (Waiter w : waiters) {
          if (w.fiber == f) {
            return w.write ? ThreadOps.BLOCKED_ON_WRITE : ThreadOps.BLOCKED_ON_READ;
          }
        }
        return ThreadOps.NOT_BLOCKED;
      }
    }

    /**
     * Mark the lane shut down; the worker drain below fails every
     * still-unsettled waiter with a token-checked {@code CLOSED}
     * completion (never clearing {@code blockedOn} from this
     * thread; owners apply). Settled winners keep their outcome.
     */
    void close() {
      shutdown = true;
      LockSupport.unpark(worker);
    }

    /**
     * Detach one scheduler's linked waiters silently, settled or
     * not (shutdown path): their fibers are dying via scheduler
     * shutdown, so no completion is posted. Settled in-flight
     * records must go too: their completions refuse DONE at apply
     * and would otherwise retain the global record forever.
     * Other schedulers' waiters are untouched: the process-global
     * lane keeps serving them.
     */
    void detach(Scheduler s) {
      synchronized (RtsLock.LOCK) {
        waiters.removeIf(w -> w.fiber.scheduler == s);
      }
    }

    /**
     * True while {@code s} owns a linked fd wait, settled or not
     * (RtsLock). Settled requests deliberately remain linked until
     * owner {@code afterWake}, so linkage (not settled-ness) marks
     * pending-or-in-flight: a completion marked-settled but not
     * yet posted/applied still counts, closing the
     * settle-then-post window for idle roots.
     */
    boolean hasPendingFor(Scheduler s) {
      synchronized (RtsLock.LOCK) {
        for (Waiter w : waiters) {
          if (w.fiber.scheduler == s) {
            return true;
          }
        }
        return false;
      }
    }

    /**
     * Worker death: loud, and no waiter is ever stranded silently.
     * Only still-unsettled waiters fail (settled winners keep the
     * completion already posted or in flight — never followed by a
     * spurious failure). Linkage is retained until owner
     * wake-apply (snapshot invariant holds throughout); every
     * failure carries its park token.
     */
    void workerDied(Throwable cause) {
      death = cause;
      ArrayList<Waiter> owned;
      synchronized (RtsLock.LOCK) {
        owned = new ArrayList<>();
        for (Waiter w : waiters) {
          if (!w.settled) {
            w.settled = true;
            w.outcome = MessageFdComplete.Outcome.FAILED;
            w.fiber.fault("FdWaitOps: worker died: " + cause);
            owned.add(w);
          }
        }
      }
      for (Waiter w : owned) {
        w.fiber.scheduler.postToOwner(
            w.fiber, new MessageFdComplete(w.fiber, w.edge, w.outcome));
      }
    }

    /**
     * Multiplexed poll loop. Snapshot (brief RtsLock), revalidate
     * every waiter (brief lifecycle lock, never nesting RtsLock —
     * close/dup2 invalidate even on timeout slices, so a dup2 to
     * another nonready fd cannot strand a stale wait), poll (NO
     * lock), per-fd decide, settle + post (brief RtsLock). Idles
     * parked until submit/close; never interrupted.
     */
    void run() {
      try (Arena arena = Arena.ofConfined()) {
        MemorySegment state = arena.allocate(Linker.Option.captureStateLayout());
        MemorySegment set = arena.allocate(POLLFD_BYTES * (long) CAPACITY);
        MethodHandle poll = bound().poll();
        for (;;) {
          ArrayList<Waiter> snap;
          synchronized (RtsLock.LOCK) {
            if (shutdown) {
              break;
            }
            snap = new ArrayList<>(waiters);
          }
          if (snap.isEmpty()) {
            LockSupport.park(this);
            continue;
          }
          revalidate(snap);
          int live = 0;
          for (int i = 0; i < snap.size(); i++) {
            Waiter w = snap.get(i);
            boolean settled;
            synchronized (RtsLock.LOCK) {
              settled = w.settled;
            }
            if (!settled) {
              snap.set(live++, w);
            }
          }
          if (live == 0) {
            continue;
          }
          int n = Math.min(live, CAPACITY);
          for (int i = 0; i < n; i++) {
            Waiter w = snap.get(i);
            long base = (long) i * POLLFD_BYTES;
            set.set(ValueLayout.JAVA_INT, base, w.fd);
            set.set(ValueLayout.JAVA_SHORT, base + 4, (short) (w.write ? POLLOUT : POLLIN));
            set.set(ValueLayout.JAVA_SHORT, base + 6, (short) 0);
          }
          int rc;
          try {
            rc = (int) poll.invokeExact(state, set, n, SLICE_MS);
          } catch (Throwable t) {
            workerDied(t);
            return;
          }
          if (rc < 0) {
            int errno = state.get(ValueLayout.JAVA_INT, 0);
            if (errno == EINTR) {
              // Unobserved slice (the worker is never interrupted,
              // so this is hostile-environment only): re-slice.
              // Shutdown and new submissions are rechecked above.
              continue;
            }
            if (errno == EBADF) {
              // One of the set went bad: attribute per-fd with
              // zero probes (rare path; never guess which).
              attributeBad(snap, n);
              continue;
            }
            workerDied(new IllegalStateException("FdWaitOps: poll errno " + errno));
            return;
          }
          if (rc == 0) {
            continue;
          }
          for (int i = 0; i < n; i++) {
            short revents = set.get(ValueLayout.JAVA_SHORT, (long) i * POLLFD_BYTES + 6);
            if (revents == 0) {
              continue;
            }
            Waiter w = snap.get(i);
            MessageFdComplete.Outcome out;
            if ((revents & POLLNVAL) != 0) {
              Probe p = selectFallback(w.fd, w.write);
              if (p == Probe.WAIT) {
                continue;
              }
              out =
                  p == Probe.READY
                      ? MessageFdComplete.Outcome.READY
                      : MessageFdComplete.Outcome.BAD_FD;
            } else {
              int mask = w.write ? (POLLOUT | POLLHUP | POLLERR) : (POLLIN | POLLHUP | POLLERR);
              if ((revents & mask) == 0) {
                continue;
              }
              out = MessageFdComplete.Outcome.READY;
            }
            complete(w, out);
          }
        }
      } catch (Throwable t) {
        workerDied(t);
        return;
      }
      // Shutdown drain: still-unsettled waiters fail with a
      // token-checked CLOSED completion each; settled winners keep
      // theirs. Linkage stays until owner wake-apply.
      ArrayList<Waiter> owned;
      synchronized (RtsLock.LOCK) {
        owned = new ArrayList<>();
        for (Waiter w : waiters) {
          if (!w.settled) {
            w.settled = true;
            w.outcome = MessageFdComplete.Outcome.CLOSED;
            owned.add(w);
          }
        }
      }
      for (Waiter w : owned) {
        w.fiber.scheduler.postToOwner(
            w.fiber, new MessageFdComplete(w.fiber, w.edge, w.outcome));
      }
    }

    /**
     * Per-slice lifecycle revalidation over a snapshot (worker
     * only): any waiter whose fd epoch changed since submit
     * completes {@code BAD_FD} now, even when the coming poll
     * slice would time out. Poll stays outside both locks; the
     * epoch read takes the lifecycle lock briefly per waiter.
     */
    void revalidate(ArrayList<Waiter> snap) {
      for (Waiter w : snap) {
        boolean settled;
        long submit;
        synchronized (RtsLock.LOCK) {
          settled = w.settled;
          submit = w.incarnation;
        }
        if (settled) {
          continue;
        }
        long current = PosixFdTable.incarnationOf(w.fd);
        if (current != submit) {
          complete(w, MessageFdComplete.Outcome.BAD_FD);
        }
      }
    }

    /**
     * Attribute a multiplexed {@code EBADF} to exact fds via
     * individual zero probes. Bad ones complete {@code BAD_FD};
     * the rest keep waiting (their set entry was fine).
     */
    void attributeBad(ArrayList<Waiter> snap, int n) {
      for (int i = 0; i < n; i++) {
        Waiter w = snap.get(i);
        Probe p;
        try {
          p = pollOnce(w.fd, w.write, 0, 0);
        } catch (IllegalStateException e) {
          workerDied(e);
          return;
        }
        if (p == Probe.BAD_FD) {
          complete(w, MessageFdComplete.Outcome.BAD_FD);
        } else if (p == Probe.READY) {
          complete(w, MessageFdComplete.Outcome.READY);
        }
      }
    }

    /**
     * Settle one waiter and post its completion. Linkage recheck
     * (async cancel may have unlinked it) and a final incarnation
     * recheck (a mutation may have landed between the poll and
     * this post) both precede publication. Any epoch change
     * invalidates to {@code BAD_FD}; there is no adoption rule
     * (materialization never bumps, so -1 is just the starting
     * generation). Poll stays outside both locks throughout.
     */
    void complete(Waiter w, MessageFdComplete.Outcome out) {
      MessageFdComplete.Outcome published = out;
      if (out == MessageFdComplete.Outcome.READY) {
        long current = PosixFdTable.incarnationOf(w.fd);
        long submit;
        synchronized (RtsLock.LOCK) {
          submit = w.incarnation;
        }
        if (current != submit) {
          published = MessageFdComplete.Outcome.BAD_FD;
        }
      }
      boolean post = false;
      synchronized (RtsLock.LOCK) {
        if (!w.settled && hasWaiter(this, w.fiber, w.edge)) {
          w.settled = true;
          w.outcome = published;
          post = true;
        }
      }
      if (post) {
        w.fiber.scheduler.postToOwner(w.fiber, new MessageFdComplete(w.fiber, w.edge, published));
      }
    }
  }
}
