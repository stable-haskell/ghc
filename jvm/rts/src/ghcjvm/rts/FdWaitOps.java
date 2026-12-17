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
 * final epoch sample precedes settlement. Epoch bumps are
 * serialized with successful recorded close/dup2 operations under
 * the lifecycle lock; waiter settlement is serialized under
 * {@code RtsLock}. These locks are deliberately not nested. A
 * lifecycle mutation after the final sample but before settlement
 * can therefore race publication; this path does not claim native
 * equivalence for that interval. Unknown fds (stdio, test pipes)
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
 *
 * <p>B3 Posix-IO (See Note [B3 Posix IO Inline Budget] in {@link
 * PosixFdOps}): anchor: bind/classify/ready entries already carry their
 * cold candidates and phase helpers out of line, above.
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

  /** A finite timeout of zero, distinct from the no-deadline value 0. */
  private static final long ZERO_TIMEOUT_DEADLINE = Long.MIN_VALUE;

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
   * list ({@link PosixLibcLookup#candidates}, frozen order plus the
   * Linux nix-store fallback; one symbol each everywhere, no
   * ABI-variant fallthrough).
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
    for (String candidate : PosixLibcLookup.candidates()) {
      // B3 I/O hot-path cold outlining: each candidate probe rides
      // tryBindCandidate so bind stays under C2 FreqInlineSize.
      // Behavior is verbatim.
      Binding hit = tryBindCandidate(linker, pollDesc, selectDesc, candidate);
      if (hit != null) {
        return hit;
      }
    }
    throw new IllegalStateException(
        "FdWaitOps: no native poll(2)/select(2) binding (needs --enable-native-access=ALL-UNNAMED)");
  }

  /**
   * B3 I/O hot-path cold outlining: probe one libc candidate for {@link
   * #bind} (link plus self-checks), out of line so bind stays under C2
   * FreqInlineSize. Null when the candidate is unusable; same throws as
   * the inline probe on self-check failure.
   */
  @SuppressWarnings("restricted")
  private static Binding tryBindCandidate(
      Linker linker, FunctionDescriptor pollDesc, FunctionDescriptor selectDesc,
      String candidate) {
    SymbolLookup lookup;
    try {
      lookup = SymbolLookup.libraryLookup(candidate, Arena.global());
    } catch (IllegalArgumentException | UnsatisfiedLinkError | SecurityException e) {
      return null;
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
          return null;
        }
        MemorySegment tv = arena.allocate(TIMEVAL_BYTES);
        tv.fill((byte) 0);
        int src = (int) select.invokeExact(state, 0, MemorySegment.NULL, MemorySegment.NULL,
            MemorySegment.NULL, tv);
        if (src != 0) {
          return null;
        }
      }
      return new Binding(poll, select);
    } catch (UnsatisfiedLinkError | SecurityException | NoSuchElementException e) {
      return null;
    } catch (Throwable t) {
      throw failedBindCheck(candidate, t);
    }
  }

  /** B3 I/O hot-path cold outlining: cold bind-self-check-failure constructor. */
  private static IllegalStateException failedBindCheck(String candidate, Throwable cause) {
    return new IllegalStateException("FdWaitOps: bind self-check failed on " + candidate, cause);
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
      // B3 I/O hot-path cold outlining: classification rides
      // classifySelect so this entry stays under C2 FreqInlineSize.
      return classifySelect(rc, state, set, at, bit, fd);
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failedSelect(fd, t);
    }
  }

  /**
   * B3 I/O hot-path cold outlining: result classification for {@link
   * #selectFallback}, out of line so that entry stays under C2
   * FreqInlineSize. Verbatim motion: select-ready means ready,
   * select-empty parks, select-EBADF raises.
   */
  static Probe classifySelect(
      int rc, MemorySegment state, MemorySegment set, int at, byte bit, int fd) {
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
    throw failedSelectErrno(fd, errno);
  }

  /** B3 I/O hot-path cold outlining: cold select-failure constructor. */
  private static IllegalStateException failedSelect(int fd, Throwable cause) {
    return new IllegalStateException("FdWaitOps: select call failed on fd " + fd, cause);
  }

  /** B3 I/O hot-path cold outlining: cold unexpected-select-errno constructor. */
  private static IllegalStateException failedSelectErrno(int fd, int errno) {
    return new IllegalStateException("FdWaitOps: select errno " + errno + " on fd " + fd);
  }

  /**
   * Single poll observation: ready, keep waiting, bad fd, or
   * interrupted before any observation ({@code INTR} must retry,
   * never decide — C retries {@code EINTR} with recomputed
   * remaining rather than reporting timeout).
   */
  enum Probe {
    READY,
    WAIT,
    BAD_FD,
    INTR
  }

  /**
   * One {@code poll(2)} call over a single fd. {@code EINTR} (no
   * retry budget left) reports {@code WAIT}: readiness unobserved,
   * the waiter parks and the worker re-polls. Any other poll errno
   * is OUR bug (valid args never produce it) and throws loudly.
   */
  static Probe pollSingle(int fd, boolean write, int timeoutMs, boolean cLiteral) {
    return pollSingle(fd, write, timeoutMs, cLiteral, bound());
  }

  private static Probe pollSingle(
      int fd, boolean write, int timeoutMs, boolean cLiteral, Binding binding) {
    // B3 I/O hot-path cold outlining: the syscall rides invokePollExact
    // and the classification rides classifyPoll, so this entry stays under
    // C2 FreqInlineSize. Behavior is verbatim.
    MethodHandle poll = binding.poll();
    int events = write ? POLLOUT : POLLIN;
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment state = arena.allocate(Linker.Option.captureStateLayout());
      MemorySegment set = arena.allocate(POLLFD_BYTES);
      set.set(ValueLayout.JAVA_INT, 0, fd);
      set.set(ValueLayout.JAVA_SHORT, 4, (short) events);
      set.set(ValueLayout.JAVA_SHORT, 6, (short) 0);
      int rc = invokePollExact(poll, state, set, timeoutMs, fd);
      return classifyPoll(rc, state, set, fd, write, cLiteral);
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failedPollArena(fd, t);
    }
  }

  /**
   * B3 I/O hot-path cold outlining: the single {@code poll(2)} downcall of
   * {@link #pollSingle}, out of line so the entry above stays under C2
   * FreqInlineSize. Same call, same failure text.
   */
  private static int invokePollExact(
      MethodHandle poll, MemorySegment state, MemorySegment set, int timeoutMs, int fd) {
    try {
      return (int) poll.invokeExact(state, set, 1, timeoutMs);
    } catch (Throwable t) {
      throw failedPoll(fd, t);
    }
  }

  /**
   * B3 I/O hot-path cold outlining: result classification for {@link
   * #pollSingle}, out of line so the entry above stays under C2
   * FreqInlineSize. Verbatim motion: same revents masks, same
   * select-fallback rule, same errno mapping.
   */
  private static Probe classifyPoll(
      int rc, MemorySegment state, MemorySegment set, int fd, boolean write, boolean cLiteral) {
    if (rc > 0) {
      if (cLiteral) {
        // Tri-state fdReady row (w274/hReady002, w300 closed-fd parity):
        // rc>0 alone is not readiness. /dev/null poll answers
        // POLLHUP/POLLNVAL-only with no data and no error; claiming
        // ready there makes hWaitForInput throw EOF from hLookAhead,
        // where native-GHC-on-a-held-open-stdin answers False. Require
        // a data/error bit: POLLIN|POLLERR (read) or
        // POLLOUT|POLLHUP|POLLERR (write). Pipe EOF (POLLIN|POLLHUP)
        // stays ready, as does every data-bearing shape. A
        // HUP/NVAL-only hit is disambiguated by a real select(2)
        // observation: select-EBADF means the fd is closed, and
        // native C fdReady answers 1 there (poll res>0) while the
        // wait lane raises BAD_FD; select-readable/timeout (the
        // open /dev/null shape) stays WAIT.
        short revents = set.get(ValueLayout.JAVA_SHORT, 6);
        int readyMask = write ? (POLLOUT | POLLHUP | POLLERR) : (POLLIN | POLLERR);
        if ((revents & readyMask) != 0) {
          return Probe.READY;
        }
        if ((revents & (POLLHUP | POLLNVAL)) != 0) {
          return selectFallback(fd, write) == Probe.BAD_FD ? Probe.READY : Probe.WAIT;
        }
        return Probe.WAIT;
      }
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
      return Probe.INTR;
    }
    throw failedPollErrno(fd, errno);
  }

  /** B3 I/O hot-path cold outlining: cold unexpected-errno constructor. */
  private static IllegalStateException failedPollErrno(int fd, int errno) {
    return new IllegalStateException("FdWaitOps: poll errno " + errno + " on fd " + fd);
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

  /**
   * Synchronous {@code fdReady} leg (unsafe row): single-fd
   * {@code poll} loop over the POSIX branch of {@code inputReady.c}
   * {@code fdReady}, with one w274 divergence: a {@code res > 0}
   * hit carrying only {@code POLLHUP}/{@code POLLNVAL} and no data
   * or error bit (the {@code /dev/null} shape) is not readiness
   * (see {@link #classifyPoll}); pipe EOF ({@code POLLIN|POLLHUP})
   * stays ready. {@code res < 0} with non-{@code EINTR} errno means
   * failure with errno preserved, timeout means 0. {@code isSock}
   * is ignored on
   * POSIX (the C code only consults it in the Windows branch).
   * {@code msecs} above {@code INT_MAX} runs in capped slices
   * with the C endTime/EINTR discipline ("guaranteed syscall
   * time": a timeout is reported only after a poll returned at
   * or past the deadline); negative means infinite. Runs on the
   * calling capability (unsafe retains, exactly like native).
   *
   * @return 1 ready, 0 timeout, -1 failure with {@link DeviceErrno} set
   */
  public static int pollReady(long fdLong, long write, long msecs) {
    if (fdLong < 0L || fdLong > (long) Integer.MAX_VALUE) {
      // poll(2) ignores negative fds (C-identical timeout path);
      // unrepresentable fds cannot name open files.
      if (fdLong < 0L) {
        return pollReadyNegative(msecs);
      }
      DeviceErrno.set(EBADF);
      return -1;
    }
    int fd = (int) fdLong;
    boolean infinite = msecs < 0L;
    long endNanos = 0L;
    if (msecs > 0L) {
      long clamp = Math.min(msecs, Long.MAX_VALUE / 1_000_000L);
      endNanos = System.nanoTime() + clamp * 1_000_000L;
    }
    // B3 I/O hot-path cold outlining: the poll loop below rides
    // pollReadyLoop so this entry stays under C2 FreqInlineSize.
    // Behavior is verbatim.
    return pollReadyLoop(fd, write, infinite, endNanos, msecs);
  }

  // ---- w264: pinned GHC.Event poll/kqueue/kevent foreign legs ----

  private static final int ENOSYS = 78;
  private static final long MAX_NFDS = 1_000_000L;

  private record KqueueBinding(MethodHandle kqueue, MethodHandle kevent) {}

  private static volatile KqueueBinding KQUEUE_BOUND;
  private static volatile boolean KQUEUE_TRIED;

  private static MemorySegment segmentFor(Object arg, long bytes, String leg) {
    if (arg == null) {
      if (bytes == 0L) {
        return MemorySegment.NULL;
      }
      throw new IllegalStateException("REFUSED: " + leg + " null Addr with nonzero length");
    }
    if (!(arg instanceof Addr)) {
      throw new IllegalStateException("REFUSED: " + leg + " non-Addr argument");
    }
    MemorySegment seg = MallocOps.criticalNativeArg(arg, bytes);
    if (seg == null) {
      throw new IllegalStateException("REFUSED: " + leg + " Addr outside live native span");
    }
    return seg;
  }

  /**
   * w264: exact pinned {@code poll(2)} leg for {@code c_poll}: one native
   * call over the caller's {@code pollfd[]} buffer (8 bytes/entry), rc
   * verbatim (-1 with {@link DeviceErrno} on failure, EINTR included;
   * callers loop). {@code nfds==0} with a missing native binding falls
   * back to a pure-JDK sleep (null poll is a timeout sleep in C).
   */
  @SuppressWarnings("restricted")
  public static int nativePoll(Object addr, long nfds, long timeoutMs) {
    if (nfds < 0L || nfds > MAX_NFDS) {
      DeviceErrno.set(22);
      return -1;
    }
    if (timeoutMs < Integer.MIN_VALUE || timeoutMs > Integer.MAX_VALUE) {
      throw new IllegalStateException("REFUSED: nativePoll timeout outside int32 lane");
    }
    MethodHandle poll;
    try {
      poll = bound().poll();
    } catch (IllegalStateException noNative) {
      if (nfds != 0L) {
        throw noNative;
      }
      return sleepPollFallback(timeoutMs);
    }
    MemorySegment seg = nfds == 0L
        ? MemorySegment.NULL
        : segmentFor(addr, nfds * POLLFD_BYTES, "nativePoll");
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment state = arena.allocate(Linker.Option.captureStateLayout());
      int rc = (int) poll.invokeExact(state, seg, (int) nfds, (int) timeoutMs);
      if (rc < 0) {
        DeviceErrno.set(capturedErrno(state));
      }
      return rc;
    } catch (IllegalStateException ise) {
      throw ise;
    } catch (Throwable t) {
      throw new IllegalStateException("FdWaitOps: nativePoll call failed", t);
    }
  }

  private static int sleepPollFallback(long timeoutMs) {
    long remaining = timeoutMs;
    try {
      while (remaining < 0L) {
        Thread.sleep(50L);
      }
      while (remaining > 0L) {
        long slice = Math.min(remaining, 50L);
        Thread.sleep(slice);
        remaining -= slice;
      }
    } catch (InterruptedException interrupted) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(EINTR);
      return -1;
    }
    return 0;
  }

  @SuppressWarnings("restricted")
  private static int capturedErrno(MemorySegment state) {
    try {
      return state.get(ValueLayout.JAVA_INT, 0L);
    } catch (RuntimeException e) {
      return EINTR;
    }
  }

  @SuppressWarnings("restricted")
  private static KqueueBinding kqueueBound() {
    if (KQUEUE_TRIED) {
      return KQUEUE_BOUND;
    }
    synchronized (BIND_LOCK) {
      if (KQUEUE_TRIED) {
        return KQUEUE_BOUND;
      }
      KqueueBinding hit = null;
      Linker linker = Linker.nativeLinker();
      FunctionDescriptor kqDesc = FunctionDescriptor.of(ValueLayout.JAVA_INT);
      FunctionDescriptor keventDesc = FunctionDescriptor.of(ValueLayout.JAVA_INT,
          ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.JAVA_INT,
          ValueLayout.ADDRESS, ValueLayout.JAVA_INT, ValueLayout.ADDRESS);
      FunctionDescriptor closeDesc = FunctionDescriptor.of(
          ValueLayout.JAVA_INT, ValueLayout.JAVA_INT);
      outer:
      for (String candidate : PosixLibcLookup.candidates()) {
        SymbolLookup lookup;
        try {
          lookup = SymbolLookup.libraryLookup(candidate, Arena.global());
        } catch (RuntimeException e) {
          continue;
        }
        try {
          MethodHandle kqueue = linker.downcallHandle(
              lookup.findOrThrow("kqueue"), kqDesc, Linker.Option.captureCallState("errno"));
          MethodHandle kevent = null;
          try {
            kevent = linker.downcallHandle(lookup.findOrThrow("kevent"), keventDesc,
                Linker.Option.captureCallState("errno"));
          } catch (RuntimeException | Error absent) {
            kevent = null;
          }
          try (Arena arena = Arena.ofConfined()) {
            MemorySegment state = arena.allocate(Linker.Option.captureStateLayout());
            int fd = (int) kqueue.invokeExact(state);
            if (fd < 0) {
              continue outer;
            }
            try {
              MethodHandle close = linker.downcallHandle(
                  lookup.findOrThrow("close"), closeDesc);
              close.invokeExact(fd);
            } catch (Throwable ignored) {
              // Probe fd deliberately leaked only if close itself is absent.
            }
          }
          hit = new KqueueBinding(kqueue, kevent);
          break;
        } catch (RuntimeException | Error absent) {
          hit = null;
        } catch (Throwable t) {
          throw new IllegalStateException("FdWaitOps: kqueue bind self-check failed", t);
        }
      }
      KQUEUE_BOUND = hit;
      KQUEUE_TRIED = true;
      return hit;
    }
  }

  /** w264: pinned {@code kqueue()} leg; -1 (ENOSYS) where libc lacks it. */
  public static int nativeKqueue() {
    KqueueBinding b = kqueueBound();
    if (b == null) {
      DeviceErrno.set(ENOSYS);
      return -1;
    }
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment state = arena.allocate(Linker.Option.captureStateLayout());
      int fd = (int) b.kqueue().invokeExact(state);
      if (fd < 0) {
        DeviceErrno.set(capturedErrno(state));
      }
      return fd;
    } catch (Throwable t) {
      throw new IllegalStateException("FdWaitOps: nativeKqueue call failed", t);
    }
  }

  // Note [Darwin kevent spans]
  // On LP64 Darwin sys/event.h packs struct kevent to 4-byte alignment,
  // with field widths 8,2,2,4,8,8. A timespec is two 64-bit fields.
  // These sizes do not describe other BSDs. Only accept bounded native
  // spans, never a raw numeric address. No Haskell references may lie
  // in storage exposed to libc. The event list is an output buffer.
  /**
   * Wait-only capi kevent. Use the normal safe-fd worker and its owner
   * mailbox. The worker owns a snapshot of the optional timespec and a
   * lease on the writable event array until the native call finishes.
   */
  public static int nativeKeventSafe(Fiber f, long fd, Object changes, long nchanges,
      Object events, long nevents, Object timespec) {
    if (nchanges != 0 || (changes != null && changes != Addr.nullAddr())) {
      return f.fault("REFUSED: safe kevent requires an empty change list");
    }
    if (fd < Integer.MIN_VALUE || fd > Integer.MAX_VALUE || nevents < 0 || nevents > MAX_NFDS
        || nevents == 0 || !PosixOpenFlags.isDarwin(System.getProperty("os.name"))) {
      // An invalid request, an unsupported host or an empty event list
      // cannot sleep. Keep the exact errno semantics of the direct leg.
      f.w[0] = nativeKevent(fd, changes, nchanges, events, nevents, timespec);
      return Abi.CONTINUE;
    }
    try {
      keventSpan(events, nevents * 32L, true, "eventlist");
      Addr timeout = Addr.nullAddr();
      if (timespec != null && timespec != Addr.nullAddr()) {
        MemorySegment ts = keventSpan(timespec, 16L, false, "timespec");
        timeout = NativeSegment.readOnlyBytes(ts.toArray(ValueLayout.JAVA_BYTE)).addr(0);
      }
      return SafeIoOps.waitKevent(f, fd, (Addr) events, nevents, timeout);
    } catch (IllegalStateException invalid) {
      return f.fault(invalid.getMessage());
    }
  }

  private static MemorySegment keventSpan(Object arg, long bytes, boolean output, String leg) {
    if (bytes == 0L) {
      return MemorySegment.NULL;
    }
    if (!(arg instanceof Addr a) || a.profile() != Addr.Profile.NATIVE
        || !(a.owner instanceof NativeSegment owner) || owner.isClosed()) {
      throw new IllegalStateException("REFUSED: kevent invalid " + leg);
    }
    long offset = a.token;
    if (offset < 0 || offset > owner.byteSize() || bytes > owner.byteSize() - offset
        || (output && owner.segment().isReadOnly())) {
      throw new IllegalStateException("REFUSED: kevent invalid span for " + leg);
    }
    if (owner.hasLiftedCells()) {
      a.refuseIfLiftedIntersect(leg, offset, bytes);
    }
    return segmentFor(a, bytes, leg).asSlice(0, bytes);
  }

  /** Pass all six kevent arguments, preserving nevents independently of the timeout. */
  public static int nativeKevent(long kqfd, Object changelist, long nchanges,
      Object eventlist, long nevents, Object timespec) {
    if (kqfd < Integer.MIN_VALUE || kqfd > Integer.MAX_VALUE
        || nchanges < 0L || nchanges > MAX_NFDS
        || nevents < 0L || nevents > MAX_NFDS) {
      DeviceErrno.set(EBADF);
      return -1;
    }
    if (!PosixOpenFlags.isDarwin(System.getProperty("os.name"))) {
      DeviceErrno.set(ENOSYS);
      return -1;
    }
    KqueueBinding b = kqueueBound();
    if (b == null || b.kevent() == null) {
      DeviceErrno.set(ENOSYS);
      return -1;
    }
    MemorySegment changeSeg = keventSpan(changelist, nchanges * 32L, false, "changelist");
    MemorySegment eventSeg = keventSpan(eventlist, nevents * 32L, true, "eventlist");
    MemorySegment tsSeg = timespec == null || timespec == Addr.nullAddr()
        ? MemorySegment.NULL : keventSpan(timespec, 16L, false, "timespec");
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment state = arena.allocate(Linker.Option.captureStateLayout());
      int rc = (int) b.kevent().invokeExact(state, (int) kqfd, changeSeg,
          (int) nchanges, eventSeg, (int) nevents, tsSeg);
      if (rc < 0) {
        DeviceErrno.set(capturedErrno(state));
      }
      return rc;
    } catch (IllegalStateException ise) {
      throw ise;
    } catch (Throwable t) {
      throw new IllegalStateException("FdWaitOps: nativeKevent call failed", t);
    }
  }

  /**
   * Legacy five-argument leg: it dropped {@code nevents} (passing the
   * timespec pointer truncated as the event count), so it cannot
   * preserve kevent semantics and must never fabricate a result.
   * Retained only so retired callers still link; every call fails
   * closed. Use the six-argument leg above.
   */
  public static int nativeKevent(long kqfd, Object changelist, long nchanges,
      Object eventlist, Object timespec) {
    throw new IllegalStateException(
        "REFUSED: nativeKevent 5-arg leg drops nevents; use the 6-arg leg");
  }

  /**
   * B3 I/O hot-path cold outlining: the per-iteration poll body of {@link
   * #pollReady}, out of line so the entry above stays under C2
   * FreqInlineSize. Verbatim motion: same slice arithmetic, same
   * EINTR/endTime discipline, same errno contract.
   */
  private static int pollReadyLoop(
      int fd, long write, boolean infinite, long endNanos, long remainingMs) {
    for (;;) {
      int timeout;
      if (infinite) {
        timeout = -1;
      } else if (remainingMs <= 0L) {
        timeout = 0;
      } else {
        timeout = (int) Math.min(remainingMs, (long) Integer.MAX_VALUE);
      }
      int rc;
      int errno;
      short revents = 0;
      try (Arena arena = Arena.ofConfined()) {
        MemorySegment state = arena.allocate(Linker.Option.captureStateLayout());
        MemorySegment set = arena.allocate(POLLFD_BYTES);
        set.set(ValueLayout.JAVA_INT, 0, fd);
        set.set(ValueLayout.JAVA_SHORT, 4, (short) (write != 0L ? POLLOUT : POLLIN));
        set.set(ValueLayout.JAVA_SHORT, 6, (short) 0);
        try {
          rc = (int) bound().poll().invokeExact(state, set, 1, timeout);
        } catch (Throwable t) {
          throw failedPoll(fd, t);
        }
        if (rc > 0) {
          revents = set.get(ValueLayout.JAVA_SHORT, 6);
        }
        errno = state.get(ValueLayout.JAVA_INT, 0);
      } catch (IllegalStateException e) {
        throw e;
      } catch (Throwable t) {
        throw failedPollArena(fd, t);
      }
      if (rc < 0 && errno != EINTR) {
        DeviceErrno.set(errno);
        return -1;
      }
      if (rc > 0) {
        // Unsafe tri-state row (w274/hReady002, w300 closed-fd parity,
        // mirrors classifyPoll): a HUP/NVAL-only hit (the /dev/null
        // shape) is not readiness unless select(2) disambiguates it
        // as a closed fd (EBADF), where native C answers 1.
        int readyMask = write != 0L ? (POLLOUT | POLLHUP | POLLERR) : (POLLIN | POLLERR);
        if ((revents & readyMask) != 0) {
          return 1;
        }
        if ((revents & (POLLHUP | POLLNVAL)) != 0
            && selectFallback(fd, write != 0L) == Probe.BAD_FD) {
          return 1;
        }
        if (!infinite && remainingMs <= 0L) {
          return 0;
        }
        // Not ready yet: park briefly instead of spinning on an
        // instantly-returning HUP-only poll until the deadline.
        LockSupport.parkNanos(1_000_000L);
        if (!infinite) {
          remainingMs = remainingMillisCeil(endNanos, System.nanoTime());
        }
        continue;
      }
      if (rc == 0 && !infinite && remainingMs <= (long) Integer.MAX_VALUE) {
        return 0;
      }
      if (!infinite) {
        remainingMs = remainingMillisCeil(endNanos, System.nanoTime());
      }
    }
  }

  /**
   * B3 I/O hot-path cold outlining: cold poll-failure constructors for
   * {@link #pollReadyLoop}, so the hot entries above carry zero string
   * concatenation. Same messages as the inline throws they replace.
   */
  private static IllegalStateException failedPoll(int fd, Throwable cause) {
    return new IllegalStateException("FdWaitOps: poll call failed on fd " + fd, cause);
  }

  /** B3 I/O hot-path cold outlining: cold arena-failure constructor. */
  private static IllegalStateException failedPollArena(int fd, Throwable cause) {
    return new IllegalStateException("FdWaitOps: poll arena failed on fd " + fd, cause);
  }

  private static long remainingMillisCeil(long deadlineNanos, long nowNanos) {
    long remainingNanos = deadlineNanos - nowNanos;
    if (remainingNanos <= 0L) {
      return 0L;
    }
    return 1L + ((remainingNanos - 1L) / 1_000_000L);
  }

  private static long deadlineAfter(long msecs) {
    long clamp = Math.min(msecs, Long.MAX_VALUE / 1_000_000L);
    long deadline = System.nanoTime() + clamp * 1_000_000L;
    // Reserve zero (no deadline) and MIN_VALUE (queued timeout zero).
    return deadline == 0L || deadline == ZERO_TIMEOUT_DEADLINE ? deadline + 1L : deadline;
  }

  /**
   * Negative-fd {@code fdReady} (C-identical): {@code poll(2)}
   * ignores negative entries, so msecs 0 (or past) reports
   * timeout; positive msecs sleep to the deadline then report
   * timeout; infinite never returns on its own. No errno is set.
   */
  private static int pollReadyNegative(long msecs) {
    if (msecs == 0L) {
      return 0;
    }
    if (msecs < 0L) {
      for (;;) {
        LockSupport.parkNanos(50_000_000L);
      }
    }
    long endNanos = System.nanoTime() + Math.min(msecs, Long.MAX_VALUE / 1_000_000L) * 1_000_000L;
    for (;;) {
      long remaining = endNanos - System.nanoTime();
      if (remaining <= 0L) {
        return 0;
      }
      LockSupport.parkNanos(Math.min(remaining, 50_000_000L));
    }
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
    // Use only an already-published binding on the capability. A cold
    // binding queues directly to the shared worker, which binds off-capability.
    // Inline timeout-0 observation is a real poll (not fiat); EINTR
    // reports WAIT and parks for worker re-observation.
    Binding binding = BOUND;
    Probe observed = Probe.WAIT;
    if (binding != null) {
      try {
        observed = pollSingle(fd, write, 0, false, binding);
      } catch (IllegalStateException e) {
        return f.fault(e.getMessage());
      }
    }
    if (observed == Probe.READY) {
      return Abi.CONTINUE;
    }
    if (observed == Probe.BAD_FD) {
      return raiseBadFd(f);
    }
    // Park path: death + capacity + park + record are atomic under
    // RtsLock (no TOCTOU across capabilities, no rollback needed).
    // B3 I/O hot-path cold outlining: the park block below rides
    // blockWaitOn so this entry stays under C2 FreqInlineSize.
    return blockWaitOn(f, fd, write);
  }

  /**
   * B3 I/O hot-path cold outlining: the park half of {@link #waitOn}, out
   * of line so the entry above stays under C2 FreqInlineSize. Verbatim
   * motion: same lock discipline, same fault texts, same park contract.
   */
  private static int blockWaitOn(Fiber f, int fd, boolean write) {
    synchronized (RtsLock.LOCK) {
      // w276-s3c (INV-RTS-002): deliver a throwTo that landed while this
      // fiber was RUNNING before parking unboundedly on the fd; parking
      // anyway would strand it despite the committed raise (no safe
      // point polls async while it waits). Same RtsLock section as the
      // park below, so a concurrent throwTo is either seen here (RAISE)
      // or cancels the parked waiter promptly after it. The deferred
      // READY_LANE (fdReadySafe) keeps its DEFERRED_TO_CALL_RETURN
      // contract and is deliberately not covered here.
      if (preparkRaise(f) == Abi.RAISE) {
        return Abi.RAISE;
      }
      if (death != null) {
        return f.fault(workerDeadText());
      }
      if (shutdown) {
        return f.fault("FdWaitOps: service shut down");
      }
      if (totalWaitersLocked() >= CAPACITY) {
        return f.fault(capacityText());
      }
      long incarnation = PosixFdTable.incarnationOf(fd);
      WaitEdge edge = new WaitEdge(
          write ? WaitEdge.Kind.FD_WRITE : WaitEdge.Kind.FD_READ,
          WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
          LANE,
          f,
          LANE.nextEdge.getAndIncrement());
      LANE.linking = new Waiter(LANE, f, edge, fd, write, incarnation);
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
      LockSupport.unpark(WORKER);
      return Abi.BLOCK;
    }
  }

  /**
   * Pre-park async delivery for {@link #blockWaitOn} (see the w276-s3c
   * note there): {@link Abi#RAISE} when a committed raise or a
   * mask-deliverable pending request was delivered, else -1 (park
   * normally). Mirrors {@code Delay} prepark policy: UNMASKED via the
   * harness, MASKED_INTERRUPTIBLE plain-pending delivered because this
   * fd wait is interruptible (invisible to {@code maskAllows} pre-park),
   * masked-uninterruptible and LOST-deferred stay pending for wake-time
   * poll. Caller holds {@link RtsLock#LOCK}.
   */
  private static int preparkRaise(Fiber f) {
    if (f.raised != null) {
      return Abi.RAISE;
    }
    if (f.deferredAsync == null && !f.hasPendingAsync()) {
      return -1;
    }
    AsyncHarness h = f.asyncHarness;
    if (h == null && f.scheduler != null && f.capId >= 0 && f.capId < f.scheduler.caps.size()) {
      h = f.scheduler.caps.get(f.capId).async;
    }
    if (h == null) {
      return -1;
    }
    if (AsyncHarness.deliverable(f)) {
      return h.tryDeliver(f, "fdwait-prepark");
    }
    if (f.mask == Abi.MASKED_INTERRUPTIBLE && f.deferredAsync == null && f.hasPendingAsync()) {
      AsyncReq req = f.pollAsync();
      if (req == null || req.state() == AsyncReq.State.REVOKED) {
        return -1;
      }
      return Dispatcher.applyCancelResult(f, req, f.clearBlockForAsync(), "fdwait-prepark");
    }
    return -1;
  }

  /**
   * B3 I/O hot-path cold outlining: cold fault-text constructors for the
   * park blocks, so the hot entries above carry zero string concatenation.
   * Same messages as the inline faults they replace.
   */
  private static String workerDeadText() {
    return "FdWaitOps: worker dead: " + death;
  }

  /** B3 I/O hot-path cold outlining: cold capacity-fault text. */
  private static String capacityText() {
    return "FdWaitOps: capacity " + CAPACITY + " waiters exceeded";
  }

  /** B3 I/O hot-path cold outlining: cold worker-death text. */
  private static String deathText(Throwable cause) {
    return "FdWaitOps: worker died: " + cause;
  }

  /** One parked fd wait: identity, direction, lifecycle generation, outcome. */
  static final class Waiter {
    final FdWaitLane lane;
    final Fiber fiber;
    final WaitEdge edge;
    final int fd;
    final boolean write;
    long incarnation;
    boolean settled;
    MessageFdComplete.Outcome outcome;
    // fdReady-safe tri-state collection: deadlineNanos 0 means none
    // (plain wait or infinite msecs), MIN_VALUE requests one queued
    // timeout-zero observation, and other values are finite deadlines.
    // result/errno publish on completion.
    long deadlineNanos;
    boolean collectTri;
    int triResult;
    int triErrno;

    Waiter(FdWaitLane lane, Fiber fiber, WaitEdge edge, int fd, boolean write, long incarnation) {
      this.lane = lane;
      this.fiber = fiber;
      this.edge = edge;
      this.fd = fd;
      this.write = write;
      this.incarnation = incarnation;
    }
  }

  /**
   * {@code fdReady} safe entry: fd readiness with timeout and
   * tri-state result, parking with capability release. Returns
   * {@code Abi.BLOCK} (parked), {@code Abi.CONTINUE} with the
   * decision in {@code w[0]} (and {@link DeviceErrno} set on -1),
   * or {@code Abi.FAULT} (loud resource/config failure). Never
   * raises: bad fd reports -1 like the C routine. A warm msecs 0
   * probe decides inline; a cold binding uses an off-capability
   * queued zero-timeout observation. Negative msecs parks unboundedly;
   * isSock is ignored on POSIX (native-identical).
   */
  public static int fdReadySafe(Fiber f, long fdLong, long write, long msecs) {
    if (f == null) {
      throw new NullPointerException("FdWaitOps fiber");
    }
    if (fdLong > (long) Integer.MAX_VALUE) {
      f.w[0] = -1L;
      DeviceErrno.set(EBADF);
      return Abi.CONTINUE;
    }
    // Negative fds ride poll(2) itself, which ignores them
    // (C-identical: never ready, never an error here).
    // W185-06: a zero-timeout probe on a negative fd is a synchronous
    // timeout (C-identical), answered inline with errno preserved and no
    // park — binding-independent, so a cold binding (no published poll
    // handle yet) matches the warm inline answer instead of parking for
    // a worker round-trip that can only observe the same timeout.
    // Positive timeouts keep the park-to-deadline path (native sleeps
    // to the deadline); negative timeouts keep the unbounded park.
    if (fdLong < 0L && msecs == 0L) {
      f.w[0] = 0L;
      return Abi.CONTINUE;
    }
    int fd = (int) fdLong;
    long deadline = msecs > 0L ? deadlineAfter(msecs) : 0L;
    // Never perform the first native bind on a capability. The shared
    // worker binds off-capability; until it publishes the handle, this
    // request takes the ordinary queued completion path.
    Binding binding = BOUND;
    Probe observed = Probe.WAIT;
    if (binding != null) {
      try {
        // Keep the capability-side path bounded: EINTR is not an
        // observation, so defer it to the shared off-capability worker.
        observed = pollSingle(fd, write != 0L, 0, true, binding);
      } catch (IllegalStateException e) {
        return f.fault(e.getMessage());
      }
    }
    if (observed == Probe.READY) {
      f.w[0] = 1L;
      return Abi.CONTINUE;
    }
    if (observed == Probe.BAD_FD) {
      f.w[0] = -1L;
      DeviceErrno.set(EBADF);
      return Abi.CONTINUE;
    }
    // D-125: a zero-timeout probe that was interrupted (EINTR) reports
    // not-ready like a WAIT: EINTR is not an observation, and a
    // non-blocking call must not park for another poll.
    if (msecs == 0L && binding != null && (observed == Probe.WAIT || observed == Probe.INTR)) {
      f.w[0] = 0L;
      return Abi.CONTINUE;
    }
    if (msecs == 0L) {
      deadline = ZERO_TIMEOUT_DEADLINE;
    }
    // B3 I/O hot-path cold outlining: the park block below rides
    // blockFdReadySafe so this entry stays under C2 FreqInlineSize.
    // Behavior is verbatim.
    return blockFdReadySafe(f, fd, write, deadline);
  }

  /**
   * B3 I/O hot-path cold outlining: the park half of {@link #fdReadySafe},
   * out of line so the entry above stays under C2 FreqInlineSize. Verbatim
   * motion: same lock discipline, same fault texts, same park contract.
   */
  private static int blockFdReadySafe(Fiber f, int fd, long write, long deadline) {
    synchronized (RtsLock.LOCK) {
      if (death != null) {
        return f.fault(workerDeadText());
      }
      if (shutdown) {
        return f.fault("FdWaitOps: service shut down");
      }
      if (totalWaitersLocked() >= CAPACITY) {
        return f.fault(capacityText());
      }
      long incarnation = PosixFdTable.incarnationOf(fd);
      WaitEdge edge = new WaitEdge(
          write != 0L ? WaitEdge.Kind.FD_WRITE : WaitEdge.Kind.FD_READ,
          WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
          READY_LANE,
          f,
          READY_LANE.nextEdge.getAndIncrement());
      Waiter w = new Waiter(READY_LANE, f, edge, fd, write != 0L, incarnation);
      w.deadlineNanos = deadline;
      w.collectTri = true;
      READY_LANE.linking = w;
      try {
        Fiber.park(f, READY_LANE, edge);
      } finally {
        READY_LANE.linking = null;
      }
      if (f.state != FiberState.BLOCKED) {
        throw new IllegalStateException("park must BLOCK without wakeCredits");
      }
      if (f.scheduler != null) {
        f.scheduler.block(f);
      }
      LockSupport.unpark(WORKER);
      return Abi.BLOCK;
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

  /**
   * Process-wide fd-wait lane for {@code waitRead#}/{@code
   * waitWrite#}: mask-permitting async cancel recalls the
   * waiter (native waits are interruptible).
   */
  static final FdWaitLane LANE = new FdWaitLane(false);

  /**
   * Process-wide fd lane for safe {@code fdReady}: plain safe
   * FFI defers async cancel until the call completes
   * (DEFERRED_TO_CALL_RETURN, Strerror precedent), exactly
   * unlike interruptible waits. One shared worker serves both
   * lanes (one multiplexed poll set, one shared capacity).
   */
  static final FdWaitLane READY_LANE = new FdWaitLane(true);

  static volatile Throwable death = null;

  static volatile boolean shutdown = false;

  /** Blocker token for the shared worker's idle park (diagnostics only). */
  private static final Object PARK_BLOCKER = new Object();

  static final Thread WORKER = startWorker();

  private static Thread startWorker() {
    Thread worker = new Thread(FdWaitOps::run, "device-fdwait");
    worker.setDaemon(true);
    worker.start();
    return worker;
  }

  /** Shared waiter count across both lanes (RtsLock held). */
  static int totalWaitersLocked() {
    return LANE.waiters.size() + READY_LANE.waiters.size();
  }

  /**
   * Row-specific lane and {@link Blocker}. Poll slices are
   * recallable. Interruptible lanes unlink a live waiter with
   * {@code REMOVED} (unlike in-flight foreign calls); deferred
   * lanes report {@code NOT_INTERRUPTIBLE} while live (the async
   * stays queued for post-completion delivery, Strerror
   * precedent); settled or absent reports {@code LOST}; {@link
   * #afterWake} unlinks exactly at owner wake-apply. Never
   * cleared from the worker.
   */
  static final class FdWaitLane implements Blocker {
    final ArrayDeque<Waiter> waiters = new ArrayDeque<>();
    final AtomicLong nextEdge = new AtomicLong(0L);
    final boolean deferCancel;
    // Submit handoff: the submitter sets the full waiter record
    // (fd, direction, incarnation) before Fiber.park; link()
    // moves it into the deque while the guard is held. RtsLock
    // only.
    Waiter linking = null;

    FdWaitLane(boolean deferCancel) {
      this.deferCancel = deferCancel;
    }

    @Override
    public Interruptibility interruptibility() {
      return deferCancel
          ? Interruptibility.DEFERRED_TO_CALL_RETURN
          : Interruptibility.INTERRUPTIBLE;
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
            if (deferCancel) {
              return CancelResult.NOT_INTERRUPTIBLE;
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
      // B3 event-IO hot-path: explicit loop, no capturing lambda
      // (one Predicate alloc per wake otherwise). Owner wake-apply runs this
      // on every completion; RtsLock discipline unchanged (caller-held).
      for (java.util.Iterator<Waiter> it = waiters.iterator(); it.hasNext(); ) {
        Waiter w = it.next();
        if (w.fiber == fiber && w.edge == token) {
          it.remove();
        }
      }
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
  }

  /**
   * Mark the shared service shut down; the worker drain below
   * fails every still-unsettled waiter of both lanes with a
   * token-checked {@code CLOSED} completion (never clearing
   * {@code blockedOn} from this thread; owners apply). Settled
   * winners keep their outcome.
   */
  static void close() {
    shutdown = true;
    LockSupport.unpark(WORKER);
  }

  /**
   * Detach one scheduler's linked waiters from both lanes
   * silently, settled or not (shutdown path): their fibers are
   * dying via scheduler shutdown, so no completion is posted.
   * Settled in-flight records must go too: their completions
   * refuse DONE at apply and would otherwise retain the global
   * record forever. Other schedulers' waiters are untouched.
   */
  static void detach(Scheduler s) {
    synchronized (RtsLock.LOCK) {
      // B3 event-IO hot-path: explicit loops, no capturing lambdas
      // (two Predicate allocs per detach otherwise). Shutdown path;
      // unlink semantics verbatim.
      detachLane(LANE, s);
      detachLane(READY_LANE, s);
    }
  }

  /** B3 event-IO hot-path cold outlining: one lane's detach unlink, shared by both lanes. */
  private static void detachLane(FdWaitLane lane, Scheduler s) {
    for (java.util.Iterator<Waiter> it = lane.waiters.iterator(); it.hasNext(); ) {
      if (it.next().fiber.scheduler == s) {
        it.remove();
      }
    }
  }

  /**
   * True while {@code s} owns a linked fd wait on either lane,
   * settled or not (RtsLock). Settled requests deliberately
   * remain linked until owner {@code afterWake}, so linkage (not
   * settled-ness) marks pending-or-in-flight: a completion
   * marked-settled but not yet posted/applied still counts,
   * closing the settle-then-post window for idle roots.
   */
  static boolean hasPendingFor(Scheduler s) {
    synchronized (RtsLock.LOCK) {
      for (Waiter w : LANE.waiters) {
        if (w.fiber.scheduler == s) {
          return true;
        }
      }
      for (Waiter w : READY_LANE.waiters) {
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
  static void workerDied(Throwable cause) {
    death = cause;
    // B3 I/O hot-path cold outlining: cold death text, zero
    // concatenation in the death-path header above.
    String failureText = deathText(cause);
    ArrayList<Waiter> owned = new ArrayList<>();
    synchronized (RtsLock.LOCK) {
      for (FdWaitLane lane : new FdWaitLane[] {LANE, READY_LANE}) {
        for (Waiter w : lane.waiters) {
          if (!w.settled) {
            w.settled = true;
            w.outcome = MessageFdComplete.Outcome.FAILED;
            owned.add(w);
          }
        }
      }
    }
    for (Waiter w : owned) {
      w.fiber.scheduler.postToOwner(
          w.fiber, new MessageFdComplete(w.fiber, w.edge, w.outcome, failureText));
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
  static void run() {
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment state = arena.allocate(Linker.Option.captureStateLayout());
      MemorySegment set = arena.allocate(POLLFD_BYTES * (long) CAPACITY);
      MethodHandle poll = bound().poll();
      // B3 I/O hot-path cold outlining: each slice phase below rides a
      // phase helper so this loop stays under C2 FreqInlineSize.
      // Behavior is verbatim.
      for (;;) {
        if (shutdown) {
          break;
        }
        ArrayList<Waiter> snap = snapshotLive();
        if (snap == null) {
          continue;
        }
        int n = Math.min(snap.size(), CAPACITY);
        fillPollSet(set, snap, n);
        long sliceStart = System.nanoTime();
        int sliceTimeout = sliceTimeoutFor(snap, n, sliceStart);
        long coverageEnd = sliceStart + (long) sliceTimeout * 1_000_000L;
        int rc;
        try {
          rc = (int) poll.invokeExact(state, set, n, sliceTimeout);
        } catch (Throwable t) {
          workerDied(t);
          return;
        }
        if (rc < 0) {
          if (handleSliceError(state, snap, n)) {
            return;
          }
          continue;
        }
        if (rc == 0) {
          // The full timeout elapsed with nothing ready: every
          // waiter in the set was observed across it, so tri-state
          // deadlines at or before coverage end expire now (C
          // "guaranteed syscall time" discipline, structurally).
          expireDeadlines(snap, n, coverageEnd);
          continue;
        }
        dispatchHits(snap, n, set);
      }
    } catch (Throwable t) {
      workerDied(t);
      return;
    }
    // Shutdown drain: still-unsettled waiters fail with a
    // token-checked CLOSED completion each; settled winners keep
    // theirs. Linkage stays until owner wake-apply.
    for (Waiter w : drainShutdown()) {
      w.fiber.scheduler.postToOwner(
          w.fiber, new MessageFdComplete(w.fiber, w.edge, w.outcome));
    }
  }

  /**
   * B3 I/O hot-path cold outlining: snapshot plus live-filter for {@link
   * #run}, out of line so the loop above stays under C2 FreqInlineSize.
   * Returns the unsettled waiters (compacted in place), or null after
   * parking when nothing is live. The shutdown check stays inline in
   * the loop (a volatile read, equally fresh); a shutdown racing the
   * snapshot parks once (close unparks) and breaks on recheck.
   */
  private static ArrayList<Waiter> snapshotLive() {
    ArrayList<Waiter> snap;
    synchronized (RtsLock.LOCK) {
      snap = new ArrayList<>(LANE.waiters);
      snap.addAll(READY_LANE.waiters);
    }
    if (snap.isEmpty()) {
      LockSupport.park(PARK_BLOCKER);
      return null;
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
      // D-124: every waiter in the snapshot is settled (the owner
      // unlinks them in afterWake): park like the empty-deque branch
      // instead of busy-spinning on the revalidate/snapshot locks.
      LockSupport.park(PARK_BLOCKER);
      return null;
    }
    snap.subList(live, snap.size()).clear();
    return snap;
  }

  /**
   * B3 I/O hot-path cold outlining: poll-set fill for {@link #run}.
   * Verbatim motion.
   */
  private static void fillPollSet(MemorySegment set, ArrayList<Waiter> snap, int n) {
    for (int i = 0; i < n; i++) {
      Waiter w = snap.get(i);
      long base = (long) i * POLLFD_BYTES;
      set.set(ValueLayout.JAVA_INT, base, w.fd);
      set.set(ValueLayout.JAVA_SHORT, base + 4, (short) (w.write ? POLLOUT : POLLIN));
      set.set(ValueLayout.JAVA_SHORT, base + 6, (short) 0);
    }
  }

  /**
   * B3 I/O hot-path cold outlining: slice-timeout computation for {@link
   * #run} (nearest tri-state deadline). Verbatim motion: a fixed 50ms
   * poll could otherwise accept data arriving after a 1ms timeout (C
   * passes the remaining time). Coverage stays arithmetic, never a
   * post-return clock read.
   */
  private static int sliceTimeoutFor(ArrayList<Waiter> snap, int n, long sliceStart) {
    long minRemainingNanos = 0L;
    boolean hasDeadline = false;
    boolean zeroTimeout = false;
    for (int i = 0; i < n; i++) {
      Waiter w = snap.get(i);
      if (!w.collectTri || w.deadlineNanos == 0L) {
        continue;
      }
      if (w.deadlineNanos == ZERO_TIMEOUT_DEADLINE) {
        zeroTimeout = true;
      } else {
        // Compare relative durations, not absolute nanoTime values:
        // the absolute deadline may wrap while the duration remains
        // within the supported signed-difference interval.
        long remaining = w.deadlineNanos - sliceStart;
        if (remaining < 0L) {
          remaining = 0L;
        }
        if (!hasDeadline || remaining < minRemainingNanos) {
          minRemainingNanos = remaining;
          hasDeadline = true;
        }
      }
    }
    int sliceTimeout = zeroTimeout ? 0 : SLICE_MS;
    if (!zeroTimeout && hasDeadline) {
      long remMs = 0L;
      if (minRemainingNanos > 0L) {
        remMs = 1L + ((minRemainingNanos - 1L) / 1_000_000L);
      }
      sliceTimeout = (int) Math.min((long) SLICE_MS, remMs);
    }
    return sliceTimeout;
  }

  /**
   * B3 I/O hot-path cold outlining: negative-slice classification for
   * {@link #run}. EINTR re-slices (unobserved slice), EBADF attributes
   * per-fd with zero probes, anything else kills the worker. True when
   * the caller must return.
   */
  private static boolean handleSliceError(MemorySegment state, ArrayList<Waiter> snap, int n) {
    int errno = state.get(ValueLayout.JAVA_INT, 0);
    if (errno == EINTR) {
      // Unobserved slice (the worker is never interrupted,
      // so this is hostile-environment only): re-slice.
      // Shutdown and new submissions are rechecked above.
      return false;
    }
    if (errno == EBADF) {
      // One of the set went bad: attribute per-fd with
      // zero probes (rare path; never guess which).
      attributeBad(snap, n);
      return false;
    }
    workerDied(failedSliceErrno(errno));
    return true;
  }

  /** B3 I/O hot-path cold outlining: cold unexpected-slice-errno constructor. */
  private static IllegalStateException failedSliceErrno(int errno) {
    return new IllegalStateException("FdWaitOps: poll errno " + errno);
  }

  /**
   * B3 I/O hot-path cold outlining: hit dispatch for {@link #run} plus
   * the starvation guard. Verbatim motion: tri-state hits complete by
   * the C literal rule, POLLNVAL disambiguates via select, other hits
   * complete by the direction mask, and each due tri-state non-hit gets
   * its own real zero-timeout observation.
   */
  private static void dispatchHits(ArrayList<Waiter> snap, int n, MemorySegment set) {
    for (int i = 0; i < n; i++) {
      short revents = set.get(ValueLayout.JAVA_SHORT, (long) i * POLLFD_BYTES + 6);
      if (revents == 0) {
        continue;
      }
      Waiter w = snap.get(i);
      if (w.collectTri) {
        // Tri-state row (w274/hReady002, w300 closed-fd parity): a
        // HUP/NVAL-only hit is not readiness unless select(2)
        // disambiguates it as a closed fd (EBADF -> native ready 1;
        // see classifyPoll); due waiters still get their own
        // zero-timeout observation in observeDueTriWaiters below.
        int triMask = w.write ? (POLLOUT | POLLHUP | POLLERR) : (POLLIN | POLLERR);
        if ((revents & triMask) != 0) {
          completeTri(w, 1, 0);
        } else if ((revents & (POLLHUP | POLLNVAL)) != 0
            && selectFallback(w.fd, w.write) == Probe.BAD_FD) {
          completeTri(w, 1, 0);
        }
        continue;
      }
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
    // A hit on another fd cannot starve an expired tri-state
    // waiter. Each due non-hit gets its own real zero-timeout
    // observation after the deadline; clock passage alone
    // never produces TIMEOUT.
    observeDueTriWaiters(snap, n);
  }

  /**
   * B3 I/O hot-path cold outlining: shutdown drain for {@link #run}.
   * Returns the still-unsettled waiters (settled winners keep theirs);
   * the caller posts outside. Verbatim motion.
   */
  private static ArrayList<Waiter> drainShutdown() {
    ArrayList<Waiter> owned = new ArrayList<>();
    synchronized (RtsLock.LOCK) {
      for (FdWaitLane lane : new FdWaitLane[] {LANE, READY_LANE}) {
        for (Waiter w : lane.waiters) {
          if (!w.settled) {
            w.settled = true;
            w.outcome = MessageFdComplete.Outcome.CLOSED;
            owned.add(w);
          }
        }
      }
    }
    return owned;
  }

  /**
   * Per-slice lifecycle revalidation over a snapshot (worker
   * only): any waiter whose fd epoch changed since submit
   * completes {@code BAD_FD} now, even when the coming poll
   * slice would time out. Poll stays outside both locks; the
   * epoch read takes the lifecycle lock briefly per waiter.
   */
  static void revalidate(ArrayList<Waiter> snap) {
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
        // Lifecycle invalidation fails closed in each API's
        // error channel: raise for waits, -1/EBADF for fdReady.
        if (w.collectTri) {
          completeTri(w, -1, EBADF);
        } else {
          complete(w, MessageFdComplete.Outcome.BAD_FD);
        }
      }
    }
  }

  /**
   * Attribute a multiplexed {@code EBADF} to exact fds via
   * individual zero probes. Bad ones complete {@code BAD_FD};
   * the rest keep waiting (their set entry was fine).
   */
  static void attributeBad(ArrayList<Waiter> snap, int n) {
    for (int i = 0; i < n; i++) {
      Waiter w = snap.get(i);
      Probe p;
      try {
        p = pollSingle(w.fd, w.write, 0, w.collectTri);
      } catch (IllegalStateException e) {
        workerDied(e);
        return;
      }
      if (w.collectTri) {
        if (p == Probe.BAD_FD) {
          completeTri(w, -1, EBADF);
        } else if (p == Probe.READY) {
          completeTri(w, 1, 0);
        }
      } else if (p == Probe.BAD_FD) {
        complete(w, MessageFdComplete.Outcome.BAD_FD);
      } else if (p == Probe.READY) {
        complete(w, MessageFdComplete.Outcome.READY);
      }
    }
  }

  /**
   * Expire tri-state deadlines covered by a returned all-quiet
   * slice (worker only): {@code coverageEnd} is the pre-poll
   * start plus the used timeout, so only deadlines a completed
   * syscall actually spanned can expire — no post-return clock
   * is consulted (a deschedule between return and any such read
   * cannot fabricate coverage). Never called on EINTR slices
   * or hit slices, mirroring the C loop. Timeout reports 0 and
   * leaves errno untouched.
   */
  static void expireDeadlines(ArrayList<Waiter> snap, int n, long coverageEnd) {
    for (int i = 0; i < n; i++) {
      Waiter w = snap.get(i);
      if (!w.collectTri
          || w.deadlineNanos == 0L
          || (w.deadlineNanos != ZERO_TIMEOUT_DEADLINE
              && w.deadlineNanos - coverageEnd > 0L)) {
        continue;
      }
      completeTri(w, 0, 0);
    }
  }

  /**
   * A hit on one descriptor can make poll return before another tri-state
   * waiter's deadline. Once due, take a fresh real zero-timeout observation
   * for that descriptor; only its result may publish READY, TIMEOUT, or
   * BAD_FD. EINTR has no observation and is retried without deciding.
   */
  private static void observeDueTriWaiters(ArrayList<Waiter> snap, int n) {
    long now = System.nanoTime();
    for (int i = 0; i < n; i++) {
      Waiter w = snap.get(i);
      long deadline = w.deadlineNanos;
      if (!w.collectTri
          || deadline == 0L
          || (deadline != ZERO_TIMEOUT_DEADLINE && deadline - now > 0L)) {
        continue;
      }
      synchronized (RtsLock.LOCK) {
        if (w.settled || !hasWaiter(w.lane, w.fiber, w.edge)) {
          continue;
        }
      }
      Probe observed;
      observed = pollSingle(w.fd, w.write, 0, true);
      if (observed == Probe.INTR) {
        // No observation means no decision. Re-enter the outer loop
        // so shutdown, cancellation, and other waiters are rechecked.
        return;
      }
      if (observed == Probe.READY) {
        completeTri(w, 1, 0);
      } else if (observed == Probe.BAD_FD) {
        completeTri(w, -1, EBADF);
      } else {
        completeTri(w, 0, 0);
      }
    }
  }

  /**
   * Settle one waiter and post its completion. Linkage recheck
   * (async cancel may have unlinked it) and a final incarnation
   * sample precede settlement. The sample detects mutations that
   * linearized before it; a later mutation can race the separately
   * locked settlement (the lifecycle and {@code RtsLock} are not
   * nested). There is no atomic cross-lock publication point here,
   * and no native-equivalence claim for that interval. There is no
   * adoption rule (materialization never bumps, so -1 is just the
   * starting generation). Poll stays outside both locks.
   */
  static void complete(Waiter w, MessageFdComplete.Outcome out) {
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
      if (!w.settled && hasWaiter(w.lane, w.fiber, w.edge)) {
        w.settled = true;
        w.outcome = published;
        post = true;
      }
    }
    if (post) {
      w.fiber.scheduler.postToOwner(w.fiber, new MessageFdComplete(w.fiber, w.edge, published));
    }
  }

  /**
   * Settle one tri-state waiter and post its {@code (result,
   * errno)} completion. Same linkage discipline as {@link
   * #complete}: settle + post only for still-linked waiters;
   * linkage stays until owner wake-apply.
   */
  static void completeTri(Waiter w, int result, int errno) {
    // Final incarnation sample (mirrors complete()): a recorded
    // close/dup2/reuse before this sample fails closed to -1/EBADF.
    // The sample and settlement below use separate locks by design;
    // a mutation after this sample can race settlement. Poll stays
    // outside both locks, and lifecycle/RtsLock are never nested.
    int published = result;
    int publishedErrno = errno;
    long submit;
    synchronized (RtsLock.LOCK) {
      submit = w.incarnation;
    }
    if (PosixFdTable.incarnationOf(w.fd) != submit) {
      published = -1;
      publishedErrno = EBADF;
    }
    boolean post = false;
    synchronized (RtsLock.LOCK) {
      if (!w.settled && hasWaiter(w.lane, w.fiber, w.edge)) {
        w.settled = true;
        w.triResult = published;
        w.triErrno = publishedErrno;
        post = true;
      }
    }
    if (post) {
      w.fiber.scheduler.postToOwner(
          w.fiber, new MessageFdReadyComplete(w.fiber, w.edge, published, publishedErrno));
    }
  }
}
