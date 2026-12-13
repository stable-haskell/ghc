// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.Arena;
import java.lang.foreign.FunctionDescriptor;
import java.lang.foreign.Linker;
import java.lang.foreign.MemoryLayout;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.SymbolLookup;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.MethodHandle;
import java.util.concurrent.atomic.AtomicBoolean;

/**
 * Carrier-verified single-owner drain for the signal self-pipe (Goal 0028
 * signal delivery acceptance).
 *
 * <p>This is the ingress DISCIPLINE helper, not the scheduler-owner ingress
 * itself: one consumer, zero-timeout readiness, bounded read, fiber errno
 * preserved. It is NOT an unconditional {@code Scheduler.pollIngress} (which
 * drains timers/NIO only and never touches the signal pipe): every drain
 * here verifies the calling carrier is the claimed owner, probes readiness
 * with a zero-timeout {@code poll(2)}, and performs at most one bounded
 * {@code read(2)}. It never blocks, never spins, and never touches {@link
 * DeviceErrno} — delivery failures are reported in the returned {@link
 * Outcome}, never in the fiber cell.
 *
 * <p>Ownership is explicit and one-way: {@link #claimOwner} records the
 * calling thread as the single drain owner for the JVM lifetime (a second
 * distinct claimant refuses loudly); {@link #drain} refuses when called
 * from any other carrier. At most one drain is ever in flight (a
 * concurrent drain refuses loudly). Ownership is about carrier identity,
 * not fd validity: after the terminal {@link PosixSignalOps#close} detach,
 * {@link #drain} refuses loudly through the frozen {@link
 * PosixSignalOps#pipeReadFd} accessor (the managed ingress is gone), while
 * the owner claim itself stands.
 *
 * <p>Readiness is a real zero-timeout {@code poll(2)} ({@code POLLIN},
 * timeout 0) on the process-lifetime read fd from the frozen {@link
 * PosixSignalOps#pipeReadFd} API: {@code 0} returns {@link Outcome#EMPTY}
 * without reading; {@code >0} performs exactly one {@code read(2)} of at
 * most {@code maxBytes} bytes clamped to {@link #MAX_DRAIN_BYTES}; {@code
 * <0} returns an {@link Outcome#ERROR} carrying the native errno. The
 * {@code revents} bits are intentionally uninterpreted: the single bounded
 * read is the classifier. A {@code 0}-byte read (write end closed, which
 * the process-lifetime contract says never happens) is an {@link
 * Outcome#ERROR} with the EOF marker, never a spin. A {@code -1} read with
 * {@code EINTR}/{@code EAGAIN} (spurious readiness, or a second delivery
 * interrupting the read — {@code SA_RESTART} is never set) returns {@link
 * Outcome#EMPTY} so the owner retries at its next safe point; any other
 * read errno is an {@link Outcome#ERROR}. No path loops, blocks, or
 * retries internally.
 *
 * <p>Fiber errno is preserved by construction: native errnos are captured
 * only into the FFM call-state segment, and no method in this file calls
 * {@code DeviceErrno.set} (grep-verifiable). The delivery fixtures assert
 * {@code DeviceErrno.get()} is unchanged across drains, both unbound
 * (host cell) and with a scratch fiber bound.
 *
 * <p>FFM discipline mirrors {@link PosixSignalOps}: explicit {@code
 * libraryLookup} against {@link PosixLibcLookup#candidates} (frozen
 * absolute libc paths plus the Linux nix-store fallback), a fail-closed
 * native-access
 * gate, one-way idempotent {@link #selectNativeProfile}, and downcalls
 * with errno capture. The pure profile (before selection) refuses
 * loudly. Only {@code poll} and {@code read} are bound; the {@code
 * pollfd} layout ({@code int fd; short events; short revents}, 8 bytes)
 * and {@code POLLIN=0x1} are POSIX pins shared by both profiles, and the
 * OS gate ({@code EAGAIN}/{@code EWOULDBLOCK} identity, {@code nfds_t}
 * width) admits Darwin and Linux only. No C is compiled at run time.
 *
 * <p>PAYLOAD LIMIT (frozen contract): bytes crossing here are delivered
 * signo octets only — the C trampoline emits one signo byte per delivery.
 * A well-shaped {@code ForeignPtr(nullAddr,FinalPtr)} suffices ONLY for
 * the bounded Hello default path; full siginfo support is OWED and no
 * sentinel-compat beyond that path is claimed. The runHandlers-table
 * bridge, the signal-store binding, and the Admission/Codegen row/leg are
 * integrator-owned and are not stubbed here: this helper stops at bytes —
 * plus the one sigsuspend dispatch: every delivered payload is forwarded
 * to {@code SignalWaitOps.onDeliveredBytes} at the read site, so
 * {@code sigsuspend} waiters wake only from genuinely
 * drained deliveries, never from a timer or a synthetic post.
 * Every drained byte is range-gated to a plausible signo ({@code
 * 1..nsig()-1}) before delivery; a corrupt byte refuses loudly instead
 * of crossing to the bridge.
 *
 * <p>Ordering (INV-RTS-004): the owner claim serializes on one private
 * lock; the in-flight guard is a lock-free {@link AtomicBoolean} (single
 * CAS, no spin); no other RTS lock participates. This helper is regular-
 * thread only and is never called from async context.
 *
 * <p>Note [B3 Signals Conc Inline Budget]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * The ingress fast path ({@link #drain}, {@link #claimOwner}), the
 * eligibility verdicts ({@link BoundTaskEligibility}), the park classifier
 * ({@link BoundTaskPark#classify}), the delay entry ({@link Delay#delayUs}),
 * and the store hot entries ({@link SignalHandlerStore}) keep zero string
 * concatenation: every refusal message, every diagnostic, and every
 * slow/error arm is built in cold out-of-line helpers, so the hot entries
 * stay compact and inlinable under the HotSpot C2 {@code FreqInlineSize}
 * (325 B) budget. ({@link SignalInstallOps#installNullMask} keeps its
 * inline refusals by design: its committed surface test pins a
 * single-method shape, and at 169 B it is already under budget.)
 * Messages and verdicts are byte-identical to the pre-B3 inline shape; only
 * code layout changed. The non-delivered outcomes share one empty payload
 * array (no per-drain {@code new byte[0]}), and the delivered outcome
 * copies exactly the delivered bytes once. JMM/lock ordering is untouched.
 */
public final class SignalIngressDrain {
  private SignalIngressDrain() {}

  /**
   * Hard cap on bytes per {@link #drain} call. Larger requests are clamped,
   * never honored: every drain is one bounded read.
   */
  public static final int MAX_DRAIN_BYTES = 4096;

  /** Drain outcome kinds (see {@link Outcome#kind}). */
  public static final int EMPTY = 0;

  /** Drain outcome kinds (see {@link Outcome#kind}). */
  public static final int DELIVERED = 1;

  /** Drain outcome kinds (see {@link Outcome#kind}). */
  public static final int ERROR = 2;

  /**
   * A single drain result. {@link #EMPTY}: nothing ready (no read, no
   * errno); {@link #DELIVERED}: {@link #payload} holds the signo bytes;
   * {@link #ERROR}: {@link #errno} holds the native errno (0 with {@link
   * #eof} for the impossible EOF). The fiber errno cell is never involved.
   */
  public static final class Outcome {
    /** One of {@link #EMPTY}, {@link #DELIVERED}, {@link #ERROR}. */
    public final int kind;

    /** Delivered signo bytes (non-null; non-empty exactly when DELIVERED). */
    public final byte[] payload;

    /** Native errno when {@link #ERROR} (0 otherwise, and 0 with EOF). */
    public final int errno;

    /** True only for the impossible 0-byte read on the live pipe. */
    public final boolean eof;

    private Outcome(int kind, byte[] payload, int errno, boolean eof) {
      this.kind = kind;
      this.payload = payload;
      this.errno = errno;
      this.eof = eof;
    }

    /**
     * Shared non-delivered payload (See Note [B3 Signals Conc Inline Budget]):
     * every {@link #EMPTY}/{@link #ERROR} outcome carries this one array, so
     * the empty/error fast paths allocate only the outcome shell, never a
     * per-drain byte array.
     */
    private static final byte[] EMPTY_BYTES = new byte[0];

    static Outcome empty() {
      return new Outcome(EMPTY, EMPTY_BYTES, 0, false);
    }

    static Outcome delivered(byte[] payload) {
      return new Outcome(DELIVERED, payload, 0, false);
    }

    static Outcome error(int errno) {
      return new Outcome(ERROR, EMPTY_BYTES, errno, false);
    }

    static Outcome eof() {
      return new Outcome(ERROR, EMPTY_BYTES, 0, true);
    }

    @Override
    public String toString() {
      return "Outcome(kind=" + kind + " bytes=" + payload.length
          + " errno=" + errno + " eof=" + eof + ")";
    }
  }

  /** {@code POLLIN}: {@code 0x1} on both profiles (POSIX). */
  private static final short POLLIN = 0x1;

  /** {@code struct pollfd} is 8 bytes: {@code int fd}, {@code short events}, {@code short revents}. */
  private static final int POLLFD_BYTES = 8;

  private static final long POLLFD_OFF_FD = 0;
  private static final long POLLFD_OFF_EVENTS = 4;

  /**
   * Frozen libc candidates, delegated to {@link PosixLibcLookup#frozenLibcCandidates}
   * (OS-aware: Darwin libSystem alone; Linux frozen {@code libc.so.6} rows).
   * Selection itself goes through {@link PosixLibcLookup#candidates} (nix fallback
   * on Linux applies there too). See Note [W294 OS-Aware Libc Libm Lookup].
   */
  private static final String[] LIBRARY_CANDIDATES = PosixLibcLookup.frozenLibcCandidates();

  /** Interrupted call (4 on Linux and Darwin). */
  private static final int EINTR = 4;

  /**
   * Try-again (35 Darwin, 11 Linux). {@code EWOULDBLOCK} equals {@code
   * EAGAIN} on both profiles, so one pin covers both spellings.
   */
  private static int eagain() {
    String os = System.getProperty("os.name", "");
    if (os.startsWith("Mac")) {
      return 35;
    }
    if (os.equals("Linux")) {
      return 11;
    }
    throw unknownOsEagain(os);
  }

  /** Cold unknown-OS refusal (See Note [B3 Signals Conc Inline Budget]). */
  private static IllegalStateException unknownOsEagain(String os) {
    return new IllegalStateException(
        "REFUSED: SignalIngressDrain unknown os.name '" + os + "': no EAGAIN pinned");
  }

  /** Captured-state layout ({@code struct{int errno}}); the state segment leads each call. */
  private static final MemoryLayout ERRNO_LAYOUT = Linker.Option.captureStateLayout();

  /** Downcall descriptors for the lazy {@code poll} + {@code read} lanes. */
  private static final FunctionDescriptor DESC_POLL =
      FunctionDescriptor.of(
          ValueLayout.JAVA_INT,
          ValueLayout.ADDRESS,
          ValueLayout.JAVA_LONG,
          ValueLayout.JAVA_INT);
  private static final FunctionDescriptor DESC_READ =
      FunctionDescriptor.of(
          ValueLayout.JAVA_LONG,
          ValueLayout.JAVA_INT,
          ValueLayout.ADDRESS,
          ValueLayout.JAVA_LONG);

  /**
   * Wave 33H lazy native binding: resolved {@code poll} + {@code read}
   * addresses + provenance. Startup selection resolves both symbols
   * eagerly (fail-closed); the two {@code downcallHandle} adapters
   * link on first use.
   */
  private static final class Binding {
    final MemorySegment pollAddr;
    final MemorySegment readAddr;
    volatile MethodHandle hPoll;
    volatile MethodHandle hRead;
    final Object handleLock = new Object();
    final String libc;

    Binding(MemorySegment pollAddr, MemorySegment readAddr, String libc) {
      this.pollAddr = pollAddr;
      this.readAddr = readAddr;
      this.libc = libc;
    }
  }

  private static final Object SELECT_LOCK = new Object();

  /** Null until {@link #selectNativeProfile} succeeds; never cleared. */
  private static volatile Binding nativeBinding;

  /**
   * True once {@link #selectNativeProfile} has succeeded. Never unsets.
   * Package-private: trusted in-package callers only.
   */
  static boolean isNativeProfile() {
    return nativeBinding != null;
  }

  /**
   * The bound libc path (provenance). Requires the native profile.
   * Package-private: checks and records only.
   */
  static String boundLibrary() {
    Binding binding = nativeBinding;
    if (binding == null) {
      throw new IllegalStateException(
          "REFUSED: SignalIngressDrain boundLibrary requires the native profile");
    }
    return binding.libc;
  }

  /**
   * Fail-closed native-access gate. Package-private: trusted in-package
   * callers only.
   */
  static void requireNativeAccess() {
    if (!SignalIngressDrain.class.getModule().isNativeAccessEnabled()) {
      throw new IllegalStateException(
          "REFUSED: SignalIngressDrain requires JVM native access for this module"
              + " (--enable-native-access=ALL-UNNAMED); refusing to bind libc"
              + " without the grant");
    }
  }

  /**
   * One-way, idempotent native-profile selection. Passes the gate and the
   * OS gate, then binds libc ({@code poll}+{@code read}) all-or-nothing,
   * or throws leaving the pure profile (and its refusal behavior) in
   * force. Package-private: startup selection and same-package checks
   * only.
   */
  static void selectNativeProfile() {
    if (nativeBinding != null) {
      return;
    }
    synchronized (SELECT_LOCK) {
      if (nativeBinding != null) {
        return;
      }
      requireNativeAccess();
      eagain();
      nativeBinding = bind();
    }
  }

  // The restricted call below (explicit library load) is part of the
  // native surface of this helper; the downcall links moved to linkLane
  // (lazy, on first use). The suppression is scoped to these methods
  // only, and the JVM still requires --enable-native-access at run time.
  @SuppressWarnings("restricted")
  private static Binding bind() {
    RuntimeException last = null;
    String winLibc = null;
    MemorySegment pollAddr = null;
    MemorySegment readAddr = null;
    for (String candidate : PosixLibcLookup.candidates()) {
      SymbolLookup lookup;
      try {
        lookup = SymbolLookup.libraryLookup(candidate, Arena.global());
      } catch (RuntimeException e) {
        last = e;
        continue;
      }
      var poll = lookup.find("poll");
      var read = lookup.find("read");
      if (poll.isEmpty() || read.isEmpty()) {
        continue;
      }
      winLibc = candidate;
      pollAddr = poll.get();
      readAddr = read.get();
      break;
    }
    if (winLibc == null) {
      throw new IllegalStateException(
          "SignalIngressDrain native-profile selection failed: no frozen libc candidate"
              + " provided poll+read"
              + (last == null ? "" : ": " + last),
          last);
    }
    // Wave 33H: symbols resolved (fail-closed above); adapters link on
    // first use, so selection pays no downcallHandle cost.
    return new Binding(pollAddr, readAddr, winLibc);
  }

  /** Lazily links (and memoizes) one downcall adapter; thread-safe per lane. */
  @SuppressWarnings("restricted")
  private static MethodHandle linkLane(
      MemorySegment address, FunctionDescriptor descriptor, String name) {
    try {
      // int poll(struct pollfd *fds, nfds_t nfds, int timeout):
      // nfds_t is 64-bit unsigned on both profiles.
      return Linker.nativeLinker()
          .downcallHandle(address, descriptor, Linker.Option.captureCallState("errno"));
    } catch (IllegalStateException e) {
      throw e;
    } catch (RuntimeException e) {
      throw new IllegalStateException(
          "SignalIngressDrain downcall linking failed: " + name + ": " + e, e);
    } catch (Throwable t) {
      throw new IllegalStateException(
          "SignalIngressDrain downcall linking failed: " + name + ": " + t, t);
    }
  }

  private static MethodHandle hPoll(Binding binding) {
    MethodHandle h = binding.hPoll;
    if (h != null) {
      return h;
    }
    synchronized (binding.handleLock) {
      h = binding.hPoll;
      if (h == null) {
        h = linkLane(binding.pollAddr, DESC_POLL, "poll");
        binding.hPoll = h;
      }
      return h;
    }
  }

  private static MethodHandle hRead(Binding binding) {
    MethodHandle h = binding.hRead;
    if (h != null) {
      return h;
    }
    synchronized (binding.handleLock) {
      h = binding.hRead;
      if (h == null) {
        h = linkLane(binding.readAddr, DESC_READ, "read");
        binding.hRead = h;
      }
      return h;
    }
  }

  private static int capturedErrno(MemorySegment state) {
    return state.get(ValueLayout.JAVA_INT, 0);
  }

  private static IllegalStateException failed(String symbol, Throwable cause) {
    return new IllegalStateException(
        "SignalIngressDrain downcall failed: " + symbol + ": " + cause, cause);
  }

  /** Serializes the one-way owner claim. */
  private static final Object OWNER_LOCK = new Object();

  /** The claimed drain owner; null until {@link #claimOwner}. Never unset. */
  private static Thread owner;

  /** True while a drain is in flight (single CAS guard, no spin). */
  private static final AtomicBoolean IN_FLIGHT = new AtomicBoolean(false);

  /**
   * Claim the calling thread as the single drain owner for the JVM
   * lifetime. Idempotent for the owning carrier; a distinct second
   * claimant refuses loudly. Total in every profile (claim is carrier
   * identity, not native contact).
   */
  public static void claimOwner() {
    synchronized (OWNER_LOCK) {
      Thread self = Thread.currentThread();
      if (owner == null) {
        owner = self;
        return;
      }
      if (owner != self) {
        throw refuseForeignOwner(owner, self);
      }
    }
  }

  /** Cold foreign-owner refusal (See Note [B3 Signals Conc Inline Budget]). */
  private static IllegalStateException refuseForeignOwner(Thread owner, Thread self) {
    return new IllegalStateException(
        "REFUSED: SignalIngressDrain owner is " + owner.getName()
            + "; carrier " + self.getName() + " is not the drain owner");
  }

  /**
   * Whether the calling carrier is the claimed owner. Package-private:
   * checks assert the negative leg without draining.
   */
  static boolean isOwner() {
    synchronized (OWNER_LOCK) {
      return owner != null && owner == Thread.currentThread();
    }
  }

  /**
   * Carrier-verified single-owner drain: at most one bounded read, only
   * when a zero-timeout {@code poll(2)} reports ready. Empty when nothing
   * is ready; the delivered signo bytes when ready; a native-errno error
   * otherwise. Never blocks, never spins, never touches {@link
   * DeviceErrno}.
   *
   * <p>Refuses loudly (no {@link Outcome}, an exception) when the native
   * profile is unselected, when the caller is not the claimed owner, when
   * another drain is in flight, when {@code maxBytes} is non-positive, or
   * when the facility has terminally detached (via the frozen {@link
   * PosixSignalOps#pipeReadFd} refusal). Requests larger than {@link
   * #MAX_DRAIN_BYTES} are clamped to the cap.
   *
   * @param maxBytes upper bound on bytes read by this call (positive;
   *     clamped to {@link #MAX_DRAIN_BYTES})
   * @return the drain outcome (never null)
   */
  public static Outcome drain(int maxBytes) {
    // Hot entry (See Note [B3 Signals Conc Inline Budget]): guard checks
    // plus one clamped delegation; every refusal and the native poll/read
    // body live out of line, so this entry carries zero string concatenation
    // and stays under the C2 inline budget.
    Binding binding = nativeBinding;
    if (binding == null) {
      throw refuseNoProfile();
    }
    if (maxBytes <= 0) {
      throw refuseBadMaxBytes(maxBytes);
    }
    synchronized (OWNER_LOCK) {
      if (owner == null || owner != Thread.currentThread()) {
        throw refuseNonOwner();
      }
    }
    if (!IN_FLIGHT.compareAndSet(false, true)) {
      throw refuseInFlight();
    }
    try {
      int want = Math.min(maxBytes, MAX_DRAIN_BYTES);
      return drainNative(binding, want);
    } finally {
      IN_FLIGHT.set(false);
    }
  }

  /** Cold pure-profile refusal (See Note [B3 Signals Conc Inline Budget]). */
  private static IllegalStateException refuseNoProfile() {
    return new IllegalStateException(
        "REFUSED: SignalIngressDrain drain requires the native profile;"
            + " pure profile has no libc binding");
  }

  /** Cold bad-bound refusal (See Note [B3 Signals Conc Inline Budget]). */
  private static IllegalStateException refuseBadMaxBytes(int maxBytes) {
    return new IllegalStateException(
        "REFUSED: SignalIngressDrain drain maxBytes=" + maxBytes + " is not positive");
  }

  /** Cold non-owner refusal (See Note [B3 Signals Conc Inline Budget]). */
  private static IllegalStateException refuseNonOwner() {
    return new IllegalStateException(
        "REFUSED: SignalIngressDrain drain from non-owner carrier"
            + " (claimOwner first, drain only on the owner)");
  }

  /** Cold concurrent-drain refusal (See Note [B3 Signals Conc Inline Budget]). */
  private static IllegalStateException refuseInFlight() {
    return new IllegalStateException(
        "REFUSED: SignalIngressDrain drain already in flight (one consumer only)");
  }

  /**
   * Native poll/read body of {@link #drain}, outlined so the hot entry stays
   * under the C2 inline budget. One zero-timeout {@code poll(2)}, then at
   * most one bounded {@code read(2)}; identical verdicts, identical errno
   * discipline, never blocking or spinning.
   */
  private static Outcome drainNative(Binding binding, int want) {
    // Frozen public API only: stable for the JVM lifetime; refuses loudly
    // after the terminal detach (the managed ingress is gone).
    int rfd = PosixSignalOps.pipeReadFd();
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment state = arena.allocate(ERRNO_LAYOUT);
      MemorySegment pfd = arena.allocate(POLLFD_BYTES);
      pfd.fill((byte) 0);
      pfd.set(ValueLayout.JAVA_INT, POLLFD_OFF_FD, rfd);
      pfd.set(ValueLayout.JAVA_SHORT, POLLFD_OFF_EVENTS, POLLIN);
      int prc = pollOnce(binding, state, pfd);
      if (prc < 0) {
        return Outcome.error(capturedErrno(state));
      }
      if (prc == 0) {
        return Outcome.empty();
      }
      // Ready: exactly one bounded read classifies. The revents bits are
      // intentionally uninterpreted.
      return readReady(binding, state, arena, rfd, want);
    }
  }

  /** One zero-timeout readiness {@code poll(2)}; the state segment carries errno. */
  private static int pollOnce(Binding binding, MemorySegment state, MemorySegment pfd) {
    try {
      return (int) hPoll(binding).invokeExact(state, pfd, 1L, 0);
    } catch (Throwable t) {
      throw failed("poll", t);
    }
  }

  /**
   * Memoized valid-signo bound ({@code 1..bound-1}); {@code 0} until the
   * first delivered drain resolves it via {@link SignalHandlerStore#nsig}.
   * The value is OS-pinned and identical on every resolution, so a benign
   * memoization race is impossible to observe. Resolved lazily (never at
   * class init) so pure-profile class loading never touches the OS gate.
   */
  private static volatile int signoBound;

  /**
   * Fail-closed ingress queuing gate: every drained byte must be a plausible
   * signo octet ({@code 1..nsig()-1}). The async trampoline emits valid
   * signi only, so a corrupt byte (a synthetic-writer error or pipe
   * corruption — never a real delivery) refuses loudly with the named range
   * instead of being delivered to the staged owner bridge, which would
   * index the signal table out of range. The bounded chunk is consumed by
   * the classifying read but never delivered; the refusal names the first
   * corrupt byte, so nothing is misdelivered and nothing is silent. The
   * owner treats the refusal as fatal, exactly like every other loud
   * refusal here.
   */
  private static void checkSignoBytes(byte[] bytes) {
    int bound = signoBound;
    if (bound == 0) {
      bound = SignalHandlerStore.nsig();
      signoBound = bound;
    }
    for (int i = 0; i < bytes.length; i++) {
      int signo = bytes[i] & 0xFF;
      if (signo < 1 || signo >= bound) {
        throw refuseCorruptSigno(bytes[i], i, bound);
      }
    }
  }

  /** Cold corrupt-ingress refusal (See Note [B3 Signals Conc Inline Budget]). */
  private static IllegalStateException refuseCorruptSigno(byte raw, int index, int bound) {
    return new IllegalStateException(
        "REFUSED: SignalIngressDrain corrupt signo byte " + (raw & 0xFF) + " at index " + index
            + " outside 1.." + (bound - 1)
            + " (the trampoline emits valid signi only; refusing corrupt ingress)");
  }

  /** Exactly one bounded {@code read(2)} after readiness; classifies the result. */
  private static Outcome readReady(
      Binding binding, MemorySegment state, Arena arena, int rfd, int want) {
    MemorySegment buf = arena.allocate(want);
    long rrc;
    try {
      rrc = (long) hRead(binding).invokeExact(state, rfd, buf, (long) want);
    } catch (Throwable t) {
      throw failed("read", t);
    }
    if (rrc > 0) {
      byte[] bytes = buf.asSlice(0, rrc).toArray(ValueLayout.JAVA_BYTE);
      checkSignoBytes(bytes);
      // Wave 19 Track 4: a delivered OS signal (e.g. SIGINT) is an
      // interrupt of the unbounded lane; invalidate before the owner
      // applies the payload, so timeout/Ctrl-C never hangs a loop that
      // skipped its fuel checks while the guard held.
      RtsSwitchPoints.invalidateSingleFiberUnbounded();
      // Single ingress -> sigsuspend-waiter dispatch point: only bytes
      // actually drained from the pipe reach SignalWaitOps, exactly once,
      // here. The integrator's owner drain loop must NOT re-feed the
      // payload to SignalWaitOps (settled edges would refuse the echo as
      // stale); this call is the whole bridge.
      SignalWaitOps.onDeliveredBytes(bytes);
      return Outcome.delivered(bytes);
    }
    if (rrc == 0) {
      // Write end closed: impossible under the process-lifetime
      // contract. An error, never a spin.
      return Outcome.eof();
    }
    int errno = capturedErrno(state);
    if (errno == EINTR || errno == eagain()) {
      // Spurious readiness, or a second delivery interrupting this
      // read (SA_RESTART is never set): no data, no error, no errno
      // touch. The owner retries at its next safe point.
      return Outcome.empty();
    }
    return Outcome.error(errno);
  }
}
