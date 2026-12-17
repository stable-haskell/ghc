// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Objects;
import java.util.Optional;

/**
 * The user-event sink for {@code traceEvent#}, {@code traceBinaryEvent#} and
 * {@code traceMarker#} (Goal 0024 Etc trace trio; table 715-717).
 *
 * <p>Pinned native (GHC 2c2ebfa8): out-of-line ccalls
 * {@code stg_traceEventzh} / {@code stg_traceBinaryEventzh} /
 * {@code stg_traceMarkerzh} ({@code rts/PrimOps.cmm:2562-2621}) into
 * {@code traceUserMsg} / {@code traceUserBinaryMsg} / {@code traceUserMarker}
 * ({@code rts/Trace.c:815-865}). The gate is native-defined: {@code
 * if (eventlog_enabled && TRACE_user)} guards the post, so a disabled sink
 * never dereferences {@code msg}, and an enabled post copies the payload.
 * This file mirrors the TRACING-way arm only: the DEBUG-way stderr arm, the
 * {@code .eventlog} file writer, DTrace, flag parsing, wall-clock stamps,
 * and scheduler/GC/system events are explicit non-goals.
 *
 * <p>Oversize is native-defined too ({@code
 * rts/eventlog/EventLog.c:1045-1074}, {@code
 * rts/include/rts/EventLogFormat.h:145}): {@code postUserBinaryEvent}
 * rejects {@code size > EVENT_PAYLOAD_SIZE_MAX} before any {@code msg}
 * read, and {@code postUserEvent} strlen-checks then likewise drops
 * oversize strings. {@code EVENT_PAYLOAD_SIZE_MAX} is {@code
 * STG_WORD16_MAX}, 65535. A rejected emit posts no event; the rejection
 * is observable here through the {@link #rejectedOversize} counter
 * (native reports it via {@code errorBelch}; this sink has no stderr
 * arm, so the counter is the observable; M1: it saturates at {@code
 * Long.MAX_VALUE}, never wraps). A negative Haskell {@code
 * Int#} length arrives natively as a huge {@code size_t} and hits this
 * same check, so it is likewise rejected, never posted.
 *
 * <p>Contract (frozen):
 *
 * <ul>
 *   <li>Payload cap: 65535 bytes for strings and binary alike. The
 *   string NUL-scan window is 65536 bytes, one past the cap: a NUL at
 *   length {@code <= 65535} emits that many bytes; a scan that finds no
 *   NUL in the window drops the event and bumps the rejection counter.
 *   The window bound is the only target-defined part, and it is
 *   drop-equivalent to native (a string without a terminator in {@code
 *   [0, 65536)} is longer than 65535 either way).
 *   <li>{@code enabled} is a process-global volatile boolean, default
 *   false, toggled programmatically only ({@link #setEnabled}; flag
 *   plumbing is an explicit followup). The disabled path is one volatile
 *   check and then a return with zero {@link Addr} contact: a disabled
 *   emit never faults, whatever the address.
 *   <li>Records are {@code (seq, kind, cap, bytes)}: a monotonic
 *   sequence number, the emitting fiber's {@code capId}, and a private
 *   {@code byte[]} copy taken at emit (copy-on-emit: post-emit guest
 *   mutation never reaches a drained record). There is no wall-clock
 *   field. The sequence counts admitted records only: drops and
 *   rejections consume none. It is a {@code long} with no wrap (M1):
 *   the admit path refuses with {@code IllegalStateException} when
 *   the next sequence is {@code Long.MAX_VALUE}, so {@code MAX_VALUE}
 *   is never assigned (last admitted is {@code MAX_VALUE - 1}), never
 *   duplicates, never wraps to negative.
 *   <li>Ring-full (4096 events) drops the newest event and bumps the
 *   observable dropped counter (M1: saturates at {@code
 *   Long.MAX_VALUE}, never wraps). Ring-full order is validate-first: an
 *   invalid address faults even when the ring is full; only a valid
 *   emit past capacity drops the newest and counts. Bugs stay loud;
 *   pressure affects valid events only.
 *   <li>{@link #drain} returns and clears the ring, transferring {@code
 *   byte[]} ownership to the caller: records are cleared on drain, a
 *   live queued array is never exposed, and there is no peek API. The
 *   event drain and each counter drain ({@link #drainDropped}, {@link
 *   #drainRejectedOversize}) are individually atomic; there is no
 *   combined events-plus-counters snapshot.
 * </ul>
 *
 * <p>Reads go through the profile's existing checked per-byte readers
 * ({@link Addr#readCharOff} with the virtual-terminator rule for static
 * literals, {@link Addr#readInt8Off} FFM span checks for native
 * memory); the bounded NUL scanner itself lives in this file. The
 * static loops never materialize the whole suffix: the NUL scan reads
 * at most indices {@code 0..65535} (65536 non-NUL bytes drop without
 * ever reading index 65536), and the binary copy reads at most the
 * already range-checked length. Enabled-path order per entry: fiber
 * validation, then the binary length check (a rejection returns with
 * no event and no {@link Addr} contact), then address validation and
 * the bounded read, then the post-or-drop under the sink lock.
 * Fail-closed mappings:
 *
 * <ul>
 *   <li>Null {@link Fiber} or {@link Addr}, and a PURE (opaque-token)
 *   address, refuse with {@code IllegalStateException} when enabled.
 *   Sole exception: a zero-length binary emit posts empty with no
 *   {@code Addr} contact at all (native zero-byte {@code memcpy}
 *   parity; the fiber is still validated).
 *   <li>A native scan or copy that runs past its segment end faults via
 *   FFM ({@code IndexOutOfBoundsException}): GHC would read adjacent
 *   object bytes there, which this runtime cannot observe honestly (the
 *   H2a read rule). A static binary length past the payload plus its
 *   virtual terminator likewise refuses. Neither is oversize: both are
 *   unobservable reads, so they fault rather than drop.
 * </ul>
 *
 * <p>Ordering: a dedicated sink lock guards the ring, the sequence
 * counter and both counters (never {@code RtsLock}). Payload bytes are
 * copied before the lock is taken, so guest reads never run under it.
 * Publication and drain both hold the lock; {@code enabled} is a plain
 * volatile toggle.
 *
 * <p>Guest visibility: the {@link Loader} allowlist is class-only, so
 * allowlisting this class exposes every {@code public} member to guest
 * bytecode. Only the three primop facades ({@link #traceEvent}, {@link
 * #traceBinaryEvent}, {@link #traceMarker}), the eventlog flush facade
 * ({@link #flushEventLog}) and the guest flag read
 * {@link #userTraceFlag} are public. Every sink
 * control (enable, drain, counters, caps) is package-private: trusted
 * same-package code ({@code ghcjvm.rts.Main}, the RTS checks) keeps
 * direct access, while a guest-packaged reference to a control fails
 * closed at linkage with {@code IllegalAccessError}. The {@link Kind}
 * and {@link Event} types stay public for host-side drains, but they
 * are separate classes ({@code TraceSink$Kind}, {@code
 * TraceSink$Event}); the Loader entry names only {@code
 * ghcjvm/rts/TraceSink}, so guest bytecode cannot name them.
 */
public final class TraceSink {
  private TraceSink() {}

  /**
   * Payload cap in bytes, both strings and binary: native {@code
   * EVENT_PAYLOAD_SIZE_MAX} ({@code STG_WORD16_MAX}). Package-private:
   * a manifest constant, not a guest capability (see the class
   * visibility note).
   */
  static final int MAX_PAYLOAD_BYTES = 65535;
  /** String NUL-scan window in bytes: one past {@link #MAX_PAYLOAD_BYTES}. */
  static final int STRING_SCAN_BYTES = 65536;
  /** Ring capacity in events; ring-full drops the newest. */
  static final int RING_CAP_EVENTS = 4096;

  /** Which trio member posted the event. */
  public enum Kind {
    /** {@code traceEvent#}: NUL-terminated bytes, terminator excluded. */
    EVENT,
    /** {@code traceBinaryEvent#}: exactly the requested bytes. */
    BINARY,
    /** {@code traceMarker#}: NUL-terminated bytes, terminator excluded. */
    MARKER
  }

  /**
   * One drained user event. {@code bytes} is the sink's private copy,
   * owned by this record and transferred to the drainer; guest memory
   * reachable through the emitting {@link Addr} is never aliased.
   */
  public record Event(long seq, Kind kind, int cap, byte[] bytes) {
    public Event {
      Objects.requireNonNull(kind, "kind");
      Objects.requireNonNull(bytes, "bytes");
    }
  }

  /** Dedicated sink lock: guards the ring, the sequence and both counters. */
  private static final Object LOCK = new Object();
  /** Process-global enable, default false; programmatic toggle only. */
  private static volatile boolean enabled;
  /**
   * Test seam: when non-null, every entry runs it once immediately after
   * passing the enabled gate (before validation, reads and the post).
   * Lets a test park an admitted emit mid-flight and prove {@link
   * #setEnabled} neither fences nor revokes it (C1). Production code
   * never sets it; {@link #resetForTest} clears it.
   */
  static volatile Runnable gateHookForTest;
  /**
   * Test seam: STATIC bytes obtained through the checked reader, since
   * the last {@link #resetForTest}. Incremented once per successful
   * {@link Addr#readCharOff} call in the static scan/copy loops, so a
   * single-threaded leg can assert the exact bounded read count (a
   * whole-suffix copy would bypass it; the class-bytes probe in the
   * check separately proves no such copy is referenced). Plain long:
   * exact only under single-threaded legs; concurrent smoke legs may
   * lose increments, and never assert on it.
   */
  static long staticBytesReadForTest;
  /** Bounded ring; full drops the newest (never overwrites the oldest). */
  private static final ArrayDeque<Event> RING = new ArrayDeque<>();
  /** Next sequence number; monotonic within and across drains. M1: refuses at MAX (never assigned). */
  private static long nextSeq;
  /** Ring-full drops since the last {@link #drainDropped}. M1: saturates at MAX. */
  private static long dropped;
  /** Oversize rejections since the last {@link #drainRejectedOversize}. M1: saturates at MAX. */
  private static long rejectedOversize;
  /**
   * Highest sequence admitted at the last enabled {@link #flushEventLog},
   * or -1 when no enabled flush has run (or the ring was empty then).
   * Written only under {@link #LOCK} by the flush; read host-side
   * through {@link #flushedThroughSeq()}.
   */
  private static volatile long flushedThroughSeq = -1;

  /**
   * Enables or disables the sink (programmatic toggle only). Disabling
   * neither fences nor revokes in-flight emits: an emit that passed the
   * gate before {@code setEnabled(false)} may still validate, read and
   * post afterwards. No quiescence is claimed: after disable plus {@link
   * #drain} both return, a later drain may still show an admitted emit.
   * Package-private: guest bytecode must not toggle the sink (see the
   * class visibility note).
   */
  static void setEnabled(boolean on) {
    enabled = on;
  }

  /** The guest TraceFlags.user byte. Host-only sink state remains private. */
  public static boolean userTraceFlag() {
    return RtsFlags.userTraceFlag();
  }

  /** Whether the sink currently posts. Package-private: see {@link #setEnabled}. */
  static boolean isEnabled() {
    return enabled;
  }

  /**
   * {@code traceEvent#}: post the NUL-terminated bytes at {@code msg},
   * terminator excluded. Disabled: one volatile check, then return. A
   * string without a terminator in the scan window is oversize: no
   * event, and the rejection counter goes up.
   */
  public static void traceEvent(Fiber f, Addr msg) {
    if (!enabled) {
      return;
    }
    fireGateHookForTest();
    int cap = requireFiber(f, "traceEvent#").capId;
    scanString(requireAddr(msg, "traceEvent#"), "traceEvent#")
        .ifPresent(bytes -> post(cap, Kind.EVENT, bytes));
  }

  /**
   * {@code traceBinaryEvent#}: post {@code len} bytes from {@code msg}.
   * Disabled: one volatile check, then return. A length outside {@code
   * [0, MAX_PAYLOAD_BYTES]} is rejected with no event and no {@link Addr}
   * contact, and the rejection counter goes up. A zero length posts an
   * empty event with no {@link Addr} contact either (native parity: a
   * zero-byte {@code memcpy} never dereferences the pointer, so even a
   * null or PURE address posts empty instead of faulting; this aligns
   * the code with the empty-copy rule already documented on the static
   * copy leg).
   */
  public static void traceBinaryEvent(Fiber f, Addr msg, long len) {
    if (!enabled) {
      return;
    }
    fireGateHookForTest();
    int cap = requireFiber(f, "traceBinaryEvent#").capId;
    if (len < 0 || len > MAX_PAYLOAD_BYTES) {
      rejectOversize();
      return;
    }
    if (len == 0L) {
      post(cap, Kind.BINARY, new byte[0]);
      return;
    }
    post(cap, Kind.BINARY, readBinary(requireAddr(msg, "traceBinaryEvent#"), len,
        "traceBinaryEvent#"));
  }

  /**
   * {@code traceMarker#}: post the NUL-terminated marker bytes at {@code
   * msg}, terminator excluded. Disabled: one volatile check, then
   * return. Oversize strings drop like {@link #traceEvent} strings.
   */
  public static void traceMarker(Fiber f, Addr msg) {
    if (!enabled) {
      return;
    }
    fireGateHookForTest();
    int cap = requireFiber(f, "traceMarker#").capId;
    scanString(requireAddr(msg, "traceMarker#"), "traceMarker#")
        .ifPresent(bytes -> post(cap, Kind.MARKER, bytes));
  }

  /*
   * Note [Eventlog Flush in an In-Memory Sink]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Native {@code flushEventLog} pushes the buffered {@code .eventlog}
   * writer out to the file, gated on {@code eventlog_enabled}. This
   * sink has no writer buffer: emits already copy their payload and
   * admit it into the ring under {@link #LOCK} (copy-on-emit), so ring
   * admission is the durability point and there is nothing staged
   * behind it to push. The enabled flush is therefore the lock-ordered
   * publication of that point: it takes {@link #LOCK} -- waiting out
   * any in-flight post -- and records the highest admitted sequence
   * in {@link #flushedThroughSeq}. After it returns, every event
   * admitted before the flush is in the ring and visible to a later
   * host {@link #drain} on any thread, and no event is drained,
   * dropped, or altered by the flush itself. While disabled, no
   * event was ever admitted, so the flush returns at the volatile
   * gate exactly like the native disabled flush. The {@code Addr}
   * operand is the pinned corpus dummy (the {@code nullAddr#} the
   * Haskell binding passes); like the native entry it is never
   * dereferenced or validated, so even a PURE zero address is safe.
   */
  /**
   * {@code flushEventLog}: publish every event admitted so far (See
   * Note [Eventlog Flush in an In-Memory Sink]). Disabled: one
   * volatile check, then return. Enabled: under the sink lock, the
   * flush watermark advances to the last admitted sequence (-1 when
   * the ring is empty). The dummy operand is ignored.
   */
  public static void flushEventLog(Addr ignored) {
    if (!enabled) {
      return;
    }
    synchronized (LOCK) {
      flushedThroughSeq = nextSeq - 1;
    }
  }

  /**
   * Highest sequence admitted at the last enabled flush, or -1 when
   * no enabled flush has run since reset. Package-private: see
   * {@link #drain}.
   */
  static long flushedThroughSeq() {
    return flushedThroughSeq;
  }

  /**
   * Returns the queued events oldest-first and clears the ring. Both
   * counters are untouched: they drain separately. Package-private:
   * guest bytecode must not observe the sink (see the class visibility
   * note).
   */
  static List<Event> drain() {
    synchronized (LOCK) {
      List<Event> out = new ArrayList<>(RING);
      RING.clear();
      return out;
    }
  }

  /** Ring-full drops since the last {@link #drainDropped}. Package-private: see {@link #drain}. */
  static long dropped() {
    synchronized (LOCK) {
      return dropped;
    }
  }

  /** Returns the ring-full drop count and resets it to zero. Package-private: see {@link #drain}. */
  static long drainDropped() {
    synchronized (LOCK) {
      long out = dropped;
      dropped = 0;
      return out;
    }
  }

  /**
   * Oversize rejections since the last {@link #drainRejectedOversize}.
   * Package-private: see {@link #drain}.
   */
  static long rejectedOversize() {
    synchronized (LOCK) {
      return rejectedOversize;
    }
  }

  /**
   * Returns the oversize-rejection count and resets it to zero.
   * Package-private: see {@link #drain}.
   */
  static long drainRejectedOversize() {
    synchronized (LOCK) {
      long out = rejectedOversize;
      rejectedOversize = 0;
      return out;
    }
  }

  /**
   * Test support: clears the ring, both counters, the sequence, the
   * flush watermark, the static-read counter and the gate hook, and
   * disables.
   */
  static void resetForTest() {
    synchronized (LOCK) {
      RING.clear();
      dropped = 0;
      rejectedOversize = 0;
      nextSeq = 0;
      flushedThroughSeq = -1;
    }
    gateHookForTest = null;
    staticBytesReadForTest = 0;
    enabled = false;
  }

  /** Runs the installed gate hook, if any (test seam; see {@link #gateHookForTest}). */
  private static void fireGateHookForTest() {
    Runnable hook = gateHookForTest;
    if (hook != null) {
      hook.run();
    }
  }

  private static Fiber requireFiber(Fiber f, String op) {
    if (f == null) {
      throw new IllegalStateException("REFUSED: " + op + " with null Fiber");
    }
    return f;
  }

  private static Addr requireAddr(Addr a, String op) {
    if (a == null) {
      throw new IllegalStateException("REFUSED: " + op + " with null Addr");
    }
    return a;
  }

  private static void post(int cap, Kind kind, byte[] bytes) {
    synchronized (LOCK) {
      if (RING.size() >= RING_CAP_EVENTS) {
        // M1: drops consume no sequence, so they never refuse; the loss
        // counter saturates at MAX (at least MAX dropped), never wraps.
        if (dropped != Long.MAX_VALUE) {
          dropped++;
        }
        return;
      }
      // M1: seq counts admitted records only (frozen C2). Refuse the admit
      // that would need MAX, so MAX is never assigned, never duplicates,
      // never wraps to negative. Loud fail-closed, like other REFUSED legs.
      if (nextSeq == Long.MAX_VALUE) {
        throw new IllegalStateException(
            "REFUSED: TraceSink sequence exhausted (M1: no wrap, MAX never assigned)");
      }
      RING.addLast(new Event(nextSeq++, kind, cap, bytes));
    }
  }

  private static void rejectOversize() {
    synchronized (LOCK) {
      // M1: saturate (at least MAX rejected), never wrap; rejections consume
      // no sequence, so they never refuse even when the sequence is exhausted.
      if (rejectedOversize != Long.MAX_VALUE) {
        rejectedOversize++;
      }
    }
  }

  /**
   * Bounded NUL scan (this file owns the scanner): at most {@link
   * #STRING_SCAN_BYTES} bytes are read. A NUL at length {@code <=
   * MAX_PAYLOAD_BYTES} emits that many bytes; no NUL in the window
   * means the string is oversize, so the event drops and the rejection
   * counter goes up (empty result).
   */
  private static Optional<byte[]> scanString(Addr a, String op) {
    switch (a.profile()) {
      case STATIC:
        return scanStatic(a);
      case NATIVE:
        return scanNative(a);
      case PURE:
        throw new IllegalStateException(
            "REFUSED: " + op + " on a PURE Addr (opaque token, no bytes)");
      default:
        throw new IllegalStateException("REFUSED: " + op + " on " + a.profile() + " Addr");
    }
  }

  /**
   * Static scan through the checked per-byte reader: the first
   * in-window NUL ends the string, otherwise the virtual terminator at
   * the suffix end does (the H2a read rule: {@link Addr#readCharOff}
   * yields {@code '\0'} there), so an in-range token never faults here.
   * At most {@link #STRING_SCAN_BYTES} indices ({@code 0..65535}) are
   * read: 65536 non-NUL bytes mean the string is past the cap, so the
   * event drops and the rejection counter goes up without ever reading
   * index 65536. The whole suffix is never materialized. An
   * out-of-range token refuses on the first read.
   *
   * <p>B3 empty-string fast path: a leading NUL posts empty with one checked
   * read and zero 64 KiB buffer allocation (same bytes, same counter).
   */
  private static Optional<byte[]> scanStatic(Addr a) {
    char first = a.readCharOff(0);
    staticBytesReadForTest++;
    if (first == '\0') {
      return Optional.of(new byte[0]);
    }
    byte[] buf = new byte[STRING_SCAN_BYTES];
    buf[0] = (byte) first;
    for (int i = 1; i < STRING_SCAN_BYTES; i++) {
      char c = a.readCharOff(i);
      staticBytesReadForTest++;
      if (c == '\0') {
        return Optional.of(Arrays.copyOf(buf, i));
      }
      buf[i] = (byte) c;
    }
    rejectOversize();
    return Optional.empty();
  }

  /**
   * Native scan through the existing span-checked byte reader: running
   * past the segment end without a NUL faults via FFM (adjacent object
   * bytes are unobservable here, the H2a rule). A full window without a
   * NUL is oversize and drops. Each loop read is one checked load; at
   * most {@link #STRING_SCAN_BYTES} are read.
   *
   * <p>B3 empty-string fast path: a leading NUL posts empty with one checked
   * load and zero 64 KiB buffer allocation (same bytes as the full scan).
   */
  private static Optional<byte[]> scanNative(Addr a) {
    byte first = a.readInt8Off(0);
    if (first == 0) {
      return Optional.of(new byte[0]);
    }
    byte[] buf = new byte[STRING_SCAN_BYTES];
    buf[0] = first;
    for (int i = 1; i < STRING_SCAN_BYTES; i++) {
      byte b = a.readInt8Off(i);
      if (b == 0) {
        return Optional.of(Arrays.copyOf(buf, i));
      }
      buf[i] = b;
    }
    rejectOversize();
    return Optional.empty();
  }

  /**
   * Binary copy of an already range-checked length ({@code 0 <= len <=
   * MAX_PAYLOAD_BYTES}): exactly {@code len} bytes are read.
   */
  private static byte[] readBinary(Addr a, long len, String op) {
    switch (a.profile()) {
      case STATIC:
        return copyStatic(a, len, op);
      case NATIVE:
        return copyNative(a, len);
      case PURE:
        throw new IllegalStateException(
            "REFUSED: " + op + " on a PURE Addr (opaque token, no bytes)");
      default:
        throw new IllegalStateException("REFUSED: " + op + " on " + a.profile() + " Addr");
    }
  }

  /**
   * Static binary copy through the checked per-byte reader: exactly
   * {@code len} bytes are read, and the whole suffix is never
   * materialized. The length may include the virtual terminator (length
   * {@code == suffix + 1} reads {@code 0x00} last, the {@code FdWrite}
   * H2F-1 rule); past the terminator the reader refuses, since native
   * {@code memcpy} there would read adjacent object bytes. A zero length
   * reads nothing and posts empty (the native parity: no address contact
   * for an empty copy).
   */
  private static byte[] copyStatic(Addr a, long len, String op) {
    int n = (int) len;
    byte[] buf = new byte[n];
    for (int i = 0; i < n; i++) {
      try {
        buf[i] = (byte) a.readCharOff(i);
      } catch (IllegalStateException e) {
        throw new IllegalStateException(
            "REFUSED: " + op + " length " + len + " past static payload", e);
      }
      staticBytesReadForTest++;
    }
    return buf;
  }

  /**
   * Native binary copy through the existing span-checked byte reader:
   * running past the segment end faults via FFM.
   */
  private static byte[] copyNative(Addr a, long len) {
    int n = (int) len;
    byte[] buf = new byte[n];
    for (int i = 0; i < n; i++) {
      buf[i] = a.readInt8Off(i);
    }
    return buf;
  }
}
