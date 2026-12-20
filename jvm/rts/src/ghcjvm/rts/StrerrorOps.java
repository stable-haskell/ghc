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
import java.util.Arrays;
import java.util.NoSuchElementException;
import java.util.concurrent.ConcurrentLinkedQueue;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.locks.LockSupport;

/**
 * FFI-A {@code base_strerror_r} leg (Goal 0028): the exact Hello row
 * {@code (int32, addr, word64-lit, void#) -> int32} over the real libc
 * XSI {@code strerror_r} through the pinned JDK Foreign Function &amp;
 * Memory API (INV-FFI-001): no JNI, no {@code Unsafe}, no private APIs.
 *
 * <p>Semantics replicate the pinned GHC shim
 * ({@code libraries/ghc-internal/cbits/strerror.c}, which selects
 * POSIX/XSI via {@code _POSIX_C_SOURCE 200112L}): the libc call runs
 * against the caller's span; on {@code ERANGE} the leg writes
 * {@code '.'} at {@code buflen-4/-3/-2} and returns 0; every other
 * return (0, {@code EINVAL}) passes through with libc's bytes
 * untouched. Ground truth for the replication is the native-oracle
 * probe ({@code /tmp/shimprobe-20261015}): normal
 * {@code "No such file or directory"}, ERANGE-8
 * {@code "No s..."} with {@code '.'} at 4/5/6 and NUL at 7, invalid
 * errnum {@code rc=22} with {@code "Unknown error: N"}. The leg writes
 * nothing except the libc call's own bytes plus the three shim dots;
 * the trailing NUL rides from the same underlying XSI call, so output
 * is byte-identical to the shim by construction.
 *
 * <p>Binding discipline follows {@link NativeMath}: frozen absolute
 * libc candidates, one-way idempotent selection, fail-closed. Two
 * bind-time self-checks run against a private scratch span before any
 * session can use the handle: (a) a normal call must return 0 with a
 * NUL-terminated message (this also discriminates the XSI variant: a
 * GNU {@code char*} return reads back nonzero); (b) a tiny-span call
 * must return {@link #ERANGE}, pinning the value empirically on every
 * platform instead of trusting a compiled-in constant. Either check
 * failing refuses the binding loudly.
 *
 * <p>Call contract: {@code buf} must be a NATIVE {@link Addr} with an
 * open owner over writable, non-lifted storage (read-only segments
 * and lifted-intersecting spans refuse before any native call, as in
 * {@code PosixFdOps.storageSlice}); {@code buflen} must satisfy
 * {@code 4 <= buflen <= size - offset} (below 4 the C shim is
 * undefined — a negative index write — so the leg refuses rather
 * than replicate UB; the observed Hello row always passes literal
 * 512). All validation precedes binding: refusal paths perform no
 * native activity. The call itself performs no I/O and never blocks
 * on a wait, with errno untouched (XSI returns errors; it never sets
 * errno).
 *
 * <p>SAFE path: generated code never calls {@link #strerror} directly.
 * It calls {@link #request}, which validates, enqueues one rooted
 * request on the private lane, and parks the fiber, releasing the
 * capability per ADR 0005 ('safe releases'). The lane worker binds on
 * first use and runs the validated leg off the capability; completion
 * hands the single INT32 answer back through the scheduler. There is
 * no synchronous fast path. {@link #strerror} stays as the worker
 * leg and the directly tested contract.
 */
public final class StrerrorOps {
  private StrerrorOps() {}

  /** Range error; the bind-time ERANGE check verifies this value on every platform. */
  static final int ERANGE = DeviceErrno.ERANGE;

  /** File-exists errno (17 on Linux and Darwin); the bind-time EEXIST text check pins it. */
  static final int EEXIST = DeviceErrno.EEXIST;

  /**
   * Frozen (library, symbols) pairs. FFM {@code dlsym} does not apply C
   * source {@code _POSIX} macros, so glibc libraries offer ONLY
   * {@code __xpg_strerror_r} (glibc {@code string.h} redirects POSIX
   * {@code strerror_r} there): a failed {@code __xpg} validation must
   * never fall through to a bare {@code strerror_r} resolved through
   * the {@code int}-return descriptor, which on glibc may be the GNU
   * {@code char*} variant. The bare {@code strerror_r} symbol appears
   * only on the Darwin row, where the XSI profile is established. Every
   * pair still runs the full self-check before acceptance.
   */
  static final String[][] LIBRARY_SYMBOL_PAIRS = PosixLibcLookup.strerrorSymbolPairs();

  private static final Object BIND_LOCK = new Object();
  private static volatile MethodHandle BOUND = null;
  private static volatile String BOUND_LIBRARY = null;

  static String boundLibrary() {
    String bound = BOUND_LIBRARY;
    if (bound == null) {
      throw new IllegalStateException(
          "REFUSED: StrerrorOps boundLibrary requires a bound strerror_r");
    }
    return bound;
  }

  static void requireNativeAccess() {
    if (!StrerrorOps.class.getModule().isNativeAccessEnabled()) {
      throw new IllegalStateException(
          "REFUSED: StrerrorOps requires JVM native access for this module"
              + " (--enable-native-access=ALL-UNNAMED)");
    }
  }

  private static MethodHandle handle() {
    MethodHandle h = BOUND;
    if (h != null) {
      return h;
    }
    synchronized (BIND_LOCK) {
      h = BOUND;
      if (h == null) {
        requireNativeAccess();
        h = bind();
        BOUND = h;
      }
      return h;
    }
  }

  private static volatile String BOUND_SYMBOL = null;

  static String boundSymbol() {
    String bound = BOUND_SYMBOL;
    if (bound == null) {
      throw new IllegalStateException(
          "REFUSED: StrerrorOps boundSymbol requires a bound strerror_r");
    }
    return bound;
  }

  // The two restricted calls below (explicit library load + downcall
  // link) are the entire native surface of this seam; the suppression
  // is scoped to this method only, and the JVM still requires
  // --enable-native-access at run time.
  @SuppressWarnings("restricted")
  private static MethodHandle bind() {
    Linker linker = Linker.nativeLinker();
    FunctionDescriptor desc =
        FunctionDescriptor.of(
            ValueLayout.JAVA_INT, ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.JAVA_LONG);
    for (String[] row : PosixLibcLookup.extendedPairs(LIBRARY_SYMBOL_PAIRS)) {
      String candidate = row[0];
      SymbolLookup lookup;
      try {
        lookup = SymbolLookup.libraryLookup(candidate, Arena.global());
      } catch (IllegalArgumentException e) {
        continue;
      }
      for (int i = 1; i < row.length; i++) {
        String symbol = row[i];
        MethodHandle h;
        try {
          h = linker.downcallHandle(lookup.findOrThrow(symbol), desc);
        } catch (NoSuchElementException | IllegalArgumentException e) {
          continue;
        }
        try {
          selfCheck(h);
        } catch (IllegalStateException e) {
          continue;
        }
        BOUND_LIBRARY = candidate;
        BOUND_SYMBOL = symbol;
        return h;
      }
    }
    throw new IllegalStateException(
        "REFUSED: StrerrorOps selection failed: no frozen libc pair provides a checked XSI strerror_r");
  }

  private static void selfCheck(MethodHandle h) {
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment probe = arena.allocate(512, 1);
      probe.fill((byte) 0xA5);
      int rc = (int) h.invokeExact(2, probe, 512L);
      boolean nul = false;
      for (long i = 0; i < 512L; i++) {
        if (probe.get(ValueLayout.JAVA_BYTE, i) == 0) {
          nul = true;
          break;
        }
      }
      if (rc != 0 || !nul) {
        throw new IllegalStateException(
            "REFUSED: StrerrorOps variant check: strerror_r(ENOENT, 512) returned "
                + rc
                + " nul="
                + nul
                + " (not XSI)");
      }
      MemorySegment tiny = arena.allocate(8, 1);
      int tinyRc = (int) h.invokeExact(2, tiny, 8L);
      if (tinyRc != ERANGE) {
        throw new IllegalStateException(
            "REFUSED: StrerrorOps ERANGE check: strerror_r(ENOENT, 8) returned "
                + tinyRc
                + ", want "
                + ERANGE);
      }
      // (c) EEXIST text pin (w303, mkdirExists golden): a second mkdir
      // publishes errno 17 and the Haskell IOError renders
      // "already exists (File exists)" from this exact libc text on both
      // pinned platforms (Darwin and glibc agree in the C locale).
      byte[] wantExists = "File exists".getBytes(java.nio.charset.StandardCharsets.UTF_8);
      MemorySegment exists = arena.allocate(512, 1);
      exists.fill((byte) 0xA5);
      int existsRc = (int) h.invokeExact(EEXIST, exists, 512L);
      boolean existsOk = existsRc == 0;
      for (int i = 0; existsOk && i < wantExists.length; i++) {
        existsOk = exists.get(ValueLayout.JAVA_BYTE, i) == wantExists[i];
      }
      existsOk = existsOk && exists.get(ValueLayout.JAVA_BYTE, wantExists.length) == 0;
      if (!existsOk) {
        throw new IllegalStateException(
            "REFUSED: StrerrorOps EEXIST check: strerror_r(EEXIST, 512) returned "
                + existsRc
                + ", want \"File exists\"");
      }
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw new IllegalStateException("REFUSED: StrerrorOps self-check failed: " + t, t);
    }
  }

  /**
   * {@code int base_strerror_r(int errnum, char *buf, size_t buflen)}:
   * the libc XSI call plus the exact shim ellipsis rule.
   *
   * @param errnum platform errno value
   * @param buf NATIVE {@link Addr} of the caller span (base + offset)
   * @param buflen usable length; must satisfy {@code 4 <= buflen <= size - offset}
   * @return 0 (or 0 after the ellipsis rule), or the libc error ({@code EINVAL})
   */
  public static int strerror(int errnum, Addr buf, long buflen) {
    Validated v = validated(buf, buflen);
    // Sync span lease: pins the caller segment across the downcall AND
    // the ERANGE ellipsis writes, so a racing close cannot win between
    // validation, invoke, and applyShim. Released in the finally; no
    // handoff-gap claim is made beyond this call's own extent.
    NativeOpLease lease = NativeOpLease.acquireSpan(buf, buflen);
    try {
      int rc = invoke(handle(), errnum, v.slice(), buflen);
      return applyShim(rc, v.slice(), buflen);
    } finally {
      lease.release();
    }
  }

  /** A validated caller span: the root segment, offset, and writable slice. */
  private record Validated(NativeSegment seg, long offset, MemorySegment slice) {}

  /**
   * Shared validation for the direct leg and the fiber request path.
   * Refusals precede binding and any native activity, so the fiber
   * path calls this before parking and never parks on a caller error.
   */
  private static Validated validated(Addr buf, long buflen) {
    if (buf == null) {
      throw new IllegalStateException("REFUSED: StrerrorOps strerror with null Addr");
    }
    if (buf.profile() != Addr.Profile.NATIVE) {
      throw new IllegalStateException("REFUSED: StrerrorOps strerror address is not a NATIVE Addr");
    }
    if (!(buf.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw new IllegalStateException("REFUSED: StrerrorOps strerror owner closed or missing");
    }
    long offset = buf.token;
    long size = seg.byteSize();
    if (offset < 0L
        || Long.compareUnsigned(offset, size) > 0
        || buflen < 4L
        || Long.compareUnsigned(buflen, size - offset) > 0) {
      // B3: the span diagnostic (including the unsigned renderings) lives in
      // a cold builder so the hot validation carries zero string concats.
      throw spanOutOfRange(offset, buflen, size);
    }
    if (seg.segment().isReadOnly()) {
      throw new IllegalStateException(
          "REFUSED: StrerrorOps strerror on read-only native storage");
    }
    buf.refuseIfLiftedIntersect("StrerrorOps strerror", offset, buflen);
    return new Validated(seg, offset, seg.segment().asSlice(offset, buflen));
  }

  /** One XSI downcall against an already-validated slice. */
  private static int invoke(MethodHandle h, int errnum, MemorySegment slice, long buflen) {
    try {
      return (int) h.invokeExact(errnum, slice, buflen);
    } catch (Throwable t) {
      // B3: the downcall diagnostic lives in a cold builder.
      throw downcallFailed(t);
    }
  }

  /**
   * B3 cold refusal builders: the span and downcall diagnostics (including
   * the unsigned renderings) live here so the hot entries carry zero
   * invokedynamic string concats. Messages are byte-identical to pre-B3.
   */
  private static IllegalStateException spanOutOfRange(long offset, long buflen, long size) {
    return new IllegalStateException(
        "REFUSED: StrerrorOps strerror span "
            + Long.toUnsignedString(offset)
            + "+"
            + Long.toUnsignedString(buflen)
            + " over segment of "
            + size);
  }

  private static IllegalStateException downcallFailed(Throwable t) {
    return new IllegalStateException("StrerrorOps downcall failed: strerror_r: " + t, t);
  }

  // ---------------------------------------------------------------
  // Unsafe strerror row: bounded private snapshot of the libc text.
  // ---------------------------------------------------------------

  /**
   * Hard cap on one unsafe-{@code strerror} snapshot, NUL included.
   * C-locale messages on both pinned profiles (including the
   * {@code "Unknown error: N"} / {@code "Unknown error N"} forms for
   * arbitrary host errnos) are a few hundred bytes at most; 4096 is
   * generous headroom while keeping the scan strictly bounded.
   */
  static final int STRERROR_CSTRING_MAX_BYTES = 4096;

  private static final Object STRERROR_BIND_LOCK = new Object();
  private static volatile MethodHandle STRERROR_BOUND = null;

  /**
   * The unsafe {@code char *strerror(int errnum)} leg: one downcall
   * into the already-bound frozen libc, then an immediate bounded
   * byte-exact snapshot of the returned text into private read-only
   * storage.
   *
   * <p>Hazard replaced: the generic {@code int32->addr} downcall
   * exposed libc's process-lifetime static buffer itself as a
   * writable, {@code Long.MAX_VALUE}-span borrowed segment — guest
   * stores could fault or corrupt libc storage, the span was
   * unbounded, and a later {@code strerror} call (unknown errnos
   * format into a reusable static buffer) could silently overwrite
   * an earlier result. This leg never exposes that memory: the
   * bytes (NUL included, no charset decode/re-encode) are copied
   * into a fresh {@link NativeSegment#readOnlyCString} owner before
   * returning, so each result is independent, read-only, and
   * exactly {@code strlen + 1} bytes.
   *
   * <p>Resolution reuses only the trusted pinned binding: the
   * {@code strerror_r} handle is bound first (frozen absolute libc
   * candidates via {@link PosixLibcLookup}, full self-checks), and
   * {@code strerror} is then resolved in that same bound library —
   * no additional libraries, no loader search, no arbitrary
   * symbols, no user-shadowable lookup. Binding additionally
   * cross-checks this symbol's bytes against the checked XSI leg
   * for ENOENT and EEXIST, so a wrong-profile symbol refuses the
   * binding instead of serving text.
   *
   * <p>The libc buffer is process-lifetime shared storage: unknown
   * errnos are formatted into a reusable static buffer, so the
   * downcall and the snapshot copy are serialized as one operation
   * under {@code STRERROR_BIND_LOCK} (the existing private bind lock,
   * reentered by the bind-time self-check). Without that pairing a
   * concurrent call on another capability thread could overwrite
   * the buffer mid-copy and yield the other caller's text or a
   * hybrid. The snapshot-to-private-storage step runs after the
   * lock is released; the per-thread RTS errno cell is saved before
   * and restored after (outside the lock): libc may set the C
   * {@code errno} (EINVAL) for unknown errnos, but that never leaks
   * into {@link DeviceErrno}. Real host unknown errnos succeed with
   * libc's own text. A null return, a missing terminator within
   * {@link #STRERROR_CSTRING_MAX_BYTES}, or a non-NATIVE result
   * refuses fail-closed with no fabricated text.
   *
   * @param errnum platform errno value (any int; unknown values use
   *     libc's own formatting)
   * @return a NATIVE {@link Addr} at offset 0 of a fresh read-only
   *     snapshot holding the message bytes plus the terminating NUL
   */
  @SuppressWarnings("restricted")
  public static Addr strerrorCString(int errnum) {
    int savedErrno = DeviceErrno.get();
    try {
      MethodHandle h = strerrorHandle();
      final byte[] bytes;
      // Serialize downcall + snapshot as one operation: libc's
      // buffer backs the returned pointer and a concurrent
      // unknown-errno call would overwrite it mid-copy. The
      // snapshot bytes are a private copy once this block exits.
      synchronized (STRERROR_BIND_LOCK) {
        MemorySegment ptr;
        try {
          ptr = (MemorySegment) h.invokeExact(errnum);
        } catch (Throwable t) {
          throw new IllegalStateException(
              "StrerrorOps downcall failed: strerror: " + t, t);
        }
        bytes = snapshotCStringBytes(scanView(ptr), STRERROR_CSTRING_MAX_BYTES);
      }
      Addr result = NativeSegment.readOnlyCString(bytes).addr(0);
      if (result.profile() != Addr.Profile.NATIVE) {
        throw new IllegalStateException(
            "REFUSED: StrerrorOps strerrorCString result is not NATIVE");
      }
      return result;
    } finally {
      DeviceErrno.set(savedErrno);
    }
  }

  /**
   * The bound libc returns a NUL-terminated string, but a plain ADDRESS
   * result has a zero-byte view. Keep this bounded view inside the copy
   * and stop at the first terminator. Never pass it to guest code.
   */
  @SuppressWarnings("restricted")
  private static MemorySegment scanView(MemorySegment ptr) {
    if (ptr != null
        && !ptr.equals(MemorySegment.NULL)
        && ptr.byteSize() == 0L
        && ptr.address() != 0L) {
      return ptr.reinterpret(STRERROR_CSTRING_MAX_BYTES);
    }
    return ptr;
  }

  /**
   * Bounded byte-exact snapshot of a NUL-terminated string: copies
   * {@code [0, nul]} (terminator included) from {@code ptr} with no
   * charset decode/re-encode. The scan never exceeds
   * {@code min(bound, ptr.byteSize())}, so a finite segment is never
   * read past its own end and an unbounded external segment is
   * still capped by {@code bound}. Package-visible for hermetic
   * boundary checks on finite arena segments (no arbitrary
   * pointers, no dangerous access).
   *
   * @throws IllegalStateException {@code REFUSED} on a null/NULL
   *     segment, an out-of-range bound, or no terminator within the
   *     bound
   */
  static byte[] snapshotCStringBytes(MemorySegment ptr, long bound) {
    if (ptr == null || ptr.equals(MemorySegment.NULL)) {
      throw new IllegalStateException(
          "REFUSED: StrerrorOps strerrorCString null result segment");
    }
    if (bound < 1L || bound > STRERROR_CSTRING_MAX_BYTES) {
      throw new IllegalStateException(
          "REFUSED: StrerrorOps strerrorCString bound " + bound + " outside 1.."
              + STRERROR_CSTRING_MAX_BYTES);
    }
    long limit = Math.min(bound, ptr.byteSize());
    if (limit < 1L) {
      throw new IllegalStateException(
          "REFUSED: StrerrorOps strerrorCString unterminated within bound " + bound);
    }
    byte[] buf = new byte[(int) limit];
    for (int i = 0; i < buf.length; i++) {
      byte b = ptr.get(ValueLayout.JAVA_BYTE, i);
      buf[i] = b;
      if (b == 0) {
        return i + 1 == buf.length ? buf : Arrays.copyOf(buf, i + 1);
      }
    }
    throw new IllegalStateException(
        "REFUSED: StrerrorOps strerrorCString unterminated within bound " + bound);
  }

  /** Checked XSI bytes for one errnum, for the strerror cross-check. */
  private static byte[] strerrorRBytesForCheck(int errnum) {
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment probe = arena.allocate(512, 1);
      probe.fill((byte) 0xA5);
      int rc = (int) handle().invokeExact(errnum, probe, 512L);
      if (rc != 0) {
        throw new IllegalStateException(
            "REFUSED: StrerrorOps strerror cross-check: strerror_r(" + errnum
                + ") returned " + rc);
      }
      byte[] buf = new byte[512];
      for (int i = 0; i < buf.length; i++) {
        byte b = probe.get(ValueLayout.JAVA_BYTE, i);
        buf[i] = b;
        if (b == 0) {
          return Arrays.copyOf(buf, i + 1);
        }
      }
      throw new IllegalStateException(
          "REFUSED: StrerrorOps strerror cross-check: strerror_r(" + errnum
              + ") unterminated");
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw new IllegalStateException(
          "REFUSED: StrerrorOps strerror cross-check failed: " + t, t);
    }
  }

  /**
   * The {@code strerror} handle in the bound frozen libc. Binding
   * the XSI leg first (see {@link #handle()}) makes {@link #BOUND_LIBRARY}
   * the one pinned, self-checked provider; this symbol is resolved
   * only there and cross-checked byte-for-byte against that leg.
   */
  @SuppressWarnings("restricted")
  private static MethodHandle strerrorHandle() {
    MethodHandle h = STRERROR_BOUND;
    if (h != null) {
      return h;
    }
    synchronized (STRERROR_BIND_LOCK) {
      h = STRERROR_BOUND;
      if (h == null) {
        requireNativeAccess();
        handle();
        String library = BOUND_LIBRARY;
        Linker linker = Linker.nativeLinker();
        FunctionDescriptor desc =
            FunctionDescriptor.of(ValueLayout.ADDRESS, ValueLayout.JAVA_INT);
        MethodHandle bound;
        try {
          SymbolLookup lookup = SymbolLookup.libraryLookup(library, Arena.global());
          bound = linker.downcallHandle(lookup.findOrThrow("strerror"), desc);
        } catch (Throwable t) {
          throw new IllegalStateException(
              "REFUSED: StrerrorOps strerror resolution failed in bound libc "
                  + library + ": " + t, t);
        }
        strerrorSelfCheck(bound);
        STRERROR_BOUND = bound;
        h = bound;
      }
      return h;
    }
  }

  /**
   * Cross-check {@code strerror} against the checked XSI leg (ENOENT, EEXIST).
   * Every {@code strerror} downcall-plus-snapshot pair runs under
   * {@code STRERROR_BIND_LOCK}, exactly like the serving path (the
   * bind caller already holds it, so this reenters): no concurrent
   * serving call can overwrite libc's shared buffer between a
   * self-check downcall and its snapshot.
   */
  @SuppressWarnings("restricted")
  private static void strerrorSelfCheck(MethodHandle h) {
    try {
      synchronized (STRERROR_BIND_LOCK) {
        for (int errnum : new int[] {2, EEXIST}) {
          MemorySegment ptr = (MemorySegment) h.invokeExact(errnum);
          byte[] viaStrerror =
              snapshotCStringBytes(scanView(ptr), STRERROR_CSTRING_MAX_BYTES);
          byte[] viaStrerrorR = strerrorRBytesForCheck(errnum);
          if (!Arrays.equals(viaStrerror, viaStrerrorR)) {
            throw new IllegalStateException(
                "REFUSED: StrerrorOps strerror check: strerror(" + errnum
                    + ") disagrees with strerror_r");
          }
        }
        MemorySegment unknown = (MemorySegment) h.invokeExact(0x3FFF_FFFF);
        byte[] unknownBytes =
            snapshotCStringBytes(scanView(unknown), STRERROR_CSTRING_MAX_BYTES);
        if (unknownBytes.length < 2 || unknownBytes[unknownBytes.length - 1] != 0) {
          throw new IllegalStateException(
              "REFUSED: StrerrorOps strerror check: unknown-errno text malformed");
        }
      }
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw new IllegalStateException(
          "REFUSED: StrerrorOps strerror self-check failed: " + t, t);
    }
  }

  /** The exact shim ellipsis rule on the libc return. */
  private static int applyShim(int rc, MemorySegment slice, long buflen) {
    if (rc == ERANGE) {
      slice.set(ValueLayout.JAVA_BYTE, buflen - 4, (byte) '.');
      slice.set(ValueLayout.JAVA_BYTE, buflen - 3, (byte) '.');
      slice.set(ValueLayout.JAVA_BYTE, buflen - 2, (byte) '.');
      return 0;
    }
    return rc;
  }

  // ---------------------------------------------------------------
  // SAFE row: rooted request/completion through the scheduler.
  // ---------------------------------------------------------------

  /**
   * Fiber entry for the captured SAFE row. Validates first (a caller
   * error throws before any wait state exists), then enqueues one
   * rooted request on the private strerror lane and parks the fiber
   * on it, releasing the capability per ADR 0005 ('safe releases').
   * The lane worker binds on first use and runs the call off the
   * capability; completion writes the INT32 answer to {@code f.w[0]}
   * and wakes the fiber through {@link MessageHandOffComplete}, and
   * the {@code ContinueResume} return point delivers it. Always
   * returns {@link Abi#BLOCK}: there is no synchronous fast path.
   *
   * <p>Rooting: the request holds the {@link NativeSegment} root from
   * enqueue until completion, so the caller span stays alive across
   * the hop; nothing else crosses (scalar errnum/offset/buflen only).
   * A span-only {@link NativeOpLease} acquired after validation pins the
   * segment against close across the hop; the worker releases it after
   * the last buffer use, before publishing completion or fault. A task
   * drained from the queue by lane death releases the SAME lease
   * before its fault publishes; the claimed/current pin stays with
   * the executor until its last use. Task-construction failure
   * releases (construction-only cleanup); past enqueue the worker
   * owns the lease. The task implements {@link BoundTask.NativeRequest}
   * directly: fixed {@code POOL} owner, fiber, edge (constructed before
   * the task), and the SAME span lease, with the one authoritative
   * settlement latch (BOUND routing stays integrator-owned).
   * Cancel is {@link Interruptibility#DEFERRED_TO_CALL_RETURN}: an
   * in-flight native call is never unlinked, and a request that
   * already completed reports {@link CancelResult#LOST} so the value
   * delivers first.
   *
   * @return {@link Abi#BLOCK} with the fiber parked off the run queue
   */
  public static int request(Fiber f, int errnum, Addr buf, long buflen) {
    Validated v = validated(buf, buflen);
    if (Thread.currentThread() == LANE.worker) {
      throw new IllegalStateException("REFUSED: StrerrorOps request from the strerror worker");
    }
    // Span lease AFTER all validation: pins the caller segment against
    // close while the request is queued or in flight. The SAME lease
    // travels in the task; the worker releases it after the last buffer
    // use, before publishing completion or fault.
    NativeOpLease lease = NativeOpLease.acquireSpan(buf, buflen);
    // Edge BEFORE task/enqueue: the task captures its fixed park token
    // (the BoundTask.NativeRequest identity) at construction, mirroring
    // SafeIoOps submit.
    WaitEdge edge =
        new WaitEdge(
            WaitEdge.Kind.SAFE_STRERROR,
            WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
            LANE,
            f,
            LANE.nextEdge.getAndIncrement());
    StrerrorTask task;
    try {
      task =
          new StrerrorTask(
              BoundTask.OwnerKind.POOL, f, edge, errnum, v.seg(), v.offset(), buflen, lease);
    } catch (Throwable th) {
      // Construction-only cleanup: the task never existed, so no
      // worker can own the lease yet. Never release after
      // enqueue/claim, where ownership is ambiguous.
      lease.release();
      throw th;
    }
    synchronized (RtsLock.LOCK) {
      try {
        LANE.submitTask(task);
      } catch (RuntimeException e) {
        // Definitely-not-started: the pre-check refused before enqueue,
        // or the recheck removed the task before any worker claim. The
        // only early release; past this point the worker owns the lease.
        lease.release();
        throw e;
      }
      LANE.linkingTask = task;
      try {
        Fiber.park(f, LANE, edge);
      } finally {
        LANE.linkingTask = null;
      }
      if (f.state != FiberState.BLOCKED) {
        throw new IllegalStateException("park must BLOCK without wakeCredits");
      }
      if (f.scheduler != null) {
        f.scheduler.block(f);
      }
      return Abi.BLOCK;
    }
  }

  /** The private strerror lane: one FIFO, one daemon worker, the waiter set. */
  static final StrerrorLane LANE = new StrerrorLane("device-strerror", true);

  /**
   * Row-specific lane and {@link Blocker}. Mirrors the {@link FdReadySafe}
   * lane shape (FIFO, daemon worker, dead-lane loud failure, post-enqueue
   * recheck) but completes through the scheduler: no carrier parking, no
   * continuation held here — the parked fiber's return point is the only
   * continuation. Package-visible for deterministic tests.
   */
  static final class StrerrorLane implements Blocker {
    /** Lock-free FIFO of pending requests for this lane. */
    final ConcurrentLinkedQueue<StrerrorTask> queue = new ConcurrentLinkedQueue<>();

    /** The lane's daemon worker, never interrupted, owning its FFM calls. */
    final Thread worker;

    /** The dequeued task whose completion is not yet posted, if any. */
    volatile StrerrorTask current;

    /** Non-null once the lane is dead; read by every submitter. */
    volatile Throwable death;

    /**
     * In-flight waiters, linked at park, settled at completion/fault,
     * removed at owner unlink. Guard: RtsLock.
     */
    final ArrayDeque<Waiter> waiters = new ArrayDeque<>();

    /** Task being linked by the current park; read by {@link #link}. Guard: RtsLock. */
    StrerrorTask linkingTask;

    final AtomicLong nextEdge = new AtomicLong();

    StrerrorLane(String name, boolean startWorker) {
      if (!startWorker) {
        Thread w = new Thread(() -> {
          while (true) {
            LockSupport.park();
          }
        }, name);
        w.setDaemon(true);
        w.setUncaughtExceptionHandler((t, e) -> workerDied(e));
        w.start();
        worker = w;
        return;
      }
      Thread w = new Thread(this::loop, name);
      w.setDaemon(true);
      w.setUncaughtExceptionHandler((t, e) -> workerDied(e));
      w.start();
      worker = w;
    }

    @Override
    public Interruptibility interruptibility() {
      return Interruptibility.DEFERRED_TO_CALL_RETURN;
    }

    /**
     * Links the submitted task's waiter, validating the linking-task
     * binding (task/edge/fiber correspondence, mirroring {@code
     * SafeIoLane.link}). Validates only, never settles, so link order
     * relative to arbitration cannot create a second winner.
     */
    @Override
    public void link(Fiber fiber, WaitEdge edge) {
      StrerrorTask task = linkingTask;
      if (task == null || task.fiber != fiber || task.edge != edge) {
        throw new IllegalStateException("StrerrorLane.link without a submitted task");
      }
      waiters.addLast(new Waiter(task, fiber, edge));
    }

    /**
     * Deferred cancel, strictly nonmutating: a live linked waiter is
     * never unlinked (the native call cannot be recalled), so it
     * reports {@link CancelResult#NOT_INTERRUPTIBLE} and the delivery
     * retries after completion. A settled waiter (completion/fault
     * posted, owner has not applied the wake yet) is KEPT and
     * reports {@link CancelResult#LOST}, so the handed value
     * delivers first: this method is also reached through {@link
     * Fiber#clearBlockForAsync} before owner wake application, and a
     * late async cancel must not strand the fiber BLOCKED with its
     * token but no request. Exact-token unlink happens only in {@link
     * #afterWake}. A fiber with no linked waiter already completed
     * and likewise reports {@link CancelResult#LOST}.
     */
    @Override
    public CancelResult cancel(Fiber fiber, Object token) {
      synchronized (RtsLock.LOCK) {
        for (Waiter w : waiters) {
          if (w.fiber == fiber && w.edge == token) {
            return w.task.settled() ? CancelResult.LOST : CancelResult.NOT_INTERRUPTIBLE;
          }
        }
        return CancelResult.LOST;
      }
    }

    /**
     * Owner wake-application unlink: removes the exact {@code (fiber,
     * token)} waiter after the owner transitions the fiber. The only
     * mutating unlink on the scheduler path.
     */
    @Override
    public void afterWake(Fiber fiber, Object token) {
      waiters.removeIf(w -> w.fiber == fiber && w.edge == token);
    }

    /**
     * Mark the lane dead and fault every outstanding fiber loudly.
     * Runs as the worker's uncaught handler when the thread dies
     * outside its task try block. Later callers fail at submit.
     */
    void workerDied(Throwable cause) {
      death = cause;
      StrerrorTask c = current;
      if (c != null) {
        // Claimed by the executor: the pin stays with it until its
        // last use releases it; fault publication never releases it here.
        failTask(c, cause);
      }
      StrerrorTask q;
      while ((q = queue.poll()) != null) {
        // Definitely-drained: poll-removed, never claimed by the dead
        // worker, so its worker-loop finally can never run. Release
        // the SAME span lease BEFORE fault publication so no pin
        // survives the drain. Null leases are mechanics-test tasks
        // that never held a pin.
        if (q.lease != null) {
          q.lease.release();
        }
        failTask(q, cause);
      }
    }

    /**
     * Fault one task's fiber; the waiter is removed, never completed.
     * Never releases here: queue-drained tasks are released by the
     * caller ({@link #workerDied}) BEFORE this fault publishes, and a
     * claimed/current task's pin stays with the executor until its
     * last use.
     */
    void failTask(StrerrorTask t, Throwable cause) {
      faultTask(this, t, "strerror worker died: " + cause);
    }

    /** Post-enqueue recheck closing the submit-vs-death window. */
    void recheckAfterEnqueue(StrerrorTask t) {
      if (death != null || !worker.isAlive()) {
        if (queue.remove(t)) {
          throw new IllegalStateException("strerror worker died");
        }
      }
    }

    /** Enqueue a task without waiting. */
    void submitTask(StrerrorTask t) {
      submitTask(t, null);
    }

    /**
     * Enqueue a task without waiting. The hook, when non-null, runs on
     * the submitter between the pre-check and the enqueue; tests use it
     * to inject a death and force the window deterministically.
     */
    void submitTask(StrerrorTask t, Runnable betweenCheckAndEnqueue) {
      if (death != null || !worker.isAlive()) {
        throw new IllegalStateException("strerror worker died");
      }
      if (betweenCheckAndEnqueue != null) {
        betweenCheckAndEnqueue.run();
      }
      queue.add(t);
      LockSupport.unpark(worker);
      recheckAfterEnqueue(t);
    }

    /** The worker loop: bind on first use, run one call, post completion. */
    void loop() {
      while (true) {
        StrerrorTask t = queue.poll();
        if (t == null) {
          LockSupport.park();
          continue;
        }
        current = t;
        try {
          // Mirrors SafeIoOps.runRequest: capture the call outcome, release
          // the span lease in the finally after the last buffer use
          // (applyShim writes the buffer), then publish completion/fault.
          String failure = null;
          int ans = 0;
          try {
            int rc = invoke(handle(), t.errnum, t.slice(), t.buflen);
            ans = applyShim(rc, t.slice(), t.buflen);
          } catch (Throwable th) {
            failure = "strerror worker: " + th;
          } finally {
            t.lease.release();
          }
          if (failure == null) {
            complete(t, ans);
          } else {
            faultTask(this, t, failure);
          }
        } catch (Throwable th) {
          faultTask(this, t, "strerror worker: " + th);
        } finally {
          current = null;
        }
      }
    }

    /**
     * Foreign completion: settle the task latch, write the INT32 answer
     * to {@code w[0]}, and post with the link-time token. Result
     * recording and the winning settlement share this section; a stale
     * completion, a racing fault, or a Slot arbitration that already won
     * loses here — never a second settlement. The settled waiter stays
     * until the owner unlinks it in {@link #afterWake} at wake-apply
     * time, so the completion-in-flight interval keeps its typed
     * request. Owner applyWake clears blockedOn. Package-visible for
     * the deterministic settle test.
     */
    void complete(StrerrorTask t, int rc) {
      synchronized (RtsLock.LOCK) {
        Waiter waiter = null;
        for (Waiter w : waiters) {
          if (w.task == t) {
            waiter = w;
            break;
          }
        }
        if (waiter == null) {
          // No live waiter: never linked, or already completed/faulted
          // and unlinked. The winning path owns this task; drop.
          return;
        }
        if (!waiter.task.trySettle()) {
          // Already settled (fault won, or Slot arbitration won): a
          // stale completion must not complete twice. Drop.
          return;
        }
        Fiber fiber = waiter.fiber;
        // W14-2 WE-2: the fiber is parked (unmounted) here; stage the
        // answer through the handoff slot so the dispatch mount restores
        // it to w[0]. A direct w[0] write would AIOOBE on UNMOUNTED_W.
        fiber.writeHandoffWord0(rc);
        if (fiber.scheduler != null) {
          // Null handoff slot: the answer is the word in w[0], not r[0].
          fiber.scheduler.postToOwner(
              fiber, new MessageHandOffComplete(fiber, waiter.edge, null));
        } else {
          waiters.remove(waiter);
          fiber.blockedOn = null;
          fiber.waitToken = null;
          if (fiber.state == FiberState.BLOCKED) {
            fiber.state = FiberState.READY;
          }
        }
      }
    }
  }

  /**
   * Owner-applied fault for a task the lane cannot complete (worker
   * death or a task fault such as bind failure). Settles the task
   * latch and records the fault message as pure data; the normal handoff
   * then wakes the fiber, the owner unlinks the settled waiter at
   * wake-apply time, and the owner's {@code runOne} pre-dispatch
   * check applies the standard fault cleanup (blackhole revert,
   * throwTo acks, root status, exit status). The worker never
   * transitions the fiber itself. A task with no live waiter is
   * stale (already completed or faulted) and is dropped, never
   * faulted twice. With no scheduler (tests only) the waiter is
   * removed and the transition is direct, loud on stderr.
   */
  private static void faultTask(StrerrorLane lane, StrerrorTask t, String message) {
    Fiber fiber = t.fiber;
    synchronized (RtsLock.LOCK) {
      Waiter waiter = null;
      for (Waiter w : lane.waiters) {
        if (w.task == t) {
          waiter = w;
          break;
        }
      }
      if (waiter == null) {
        return;
      }
      // One winner on the task latch (see complete): a completion or a
      // Slot arbitration that already won makes this fault lose; never
      // fault twice.
      if (!waiter.task.trySettle()) {
        return;
      }
      fiber.fault(message);
      if (fiber.scheduler != null) {
        fiber.scheduler.postToOwner(fiber, new MessageHandOffComplete(fiber, waiter.edge, null));
      } else {
        lane.waiters.remove(waiter);
        System.err.println("ghc-jvm: fault: " + message);
        fiber.blockedOn = null;
        fiber.waitToken = null;
        if (fiber.state == FiberState.BLOCKED) {
          fiber.state = FiberState.DONE;
        }
      }
    }
  }

  /**
   * Typed active-or-settled-request check for the snapshot park
   * classifier: a live waiter is running natively, a settled one has
   * its handoff posted but not yet applied. Both keep the parked
   * fiber's continuation a semantic root. Guard: RtsLock.
   */
  static boolean hasWaiter(StrerrorLane lane, Fiber fiber, WaitEdge edge) {
    for (Waiter w : lane.waiters) {
      if (w.fiber == fiber && w.edge == edge) {
        return true;
      }
    }
    return false;
  }

  /**
   * One rooted call: implements the adopted {@link BoundTask.NativeRequest}
   * view directly (final owner/fiber/edge/lease identity fixed before
   * enqueue, the SAME concrete object a slot would publish — never a
   * wrapper). The segment root keeps the span alive across the hop, and
   * the span lease pins it against close until the worker releases it
   * after the last buffer use. The production path always carries the SAME
   * lease acquired in {@link #request}; the leaseless constructor leaves
   * the lease null for direct complete/fault mechanics tests only (tasks
   * that never run through the worker loop). The owner is {@code POOL} on
   * this lane; BOUND routing stays integrator-owned.
   */
  static final class StrerrorTask implements BoundTask.NativeRequest {
    final BoundTask.OwnerKind owner;
    final Fiber fiber;
    final WaitEdge edge;
    final int errnum;
    final NativeSegment seg;
    final long offset;
    final long buflen;
    final NativeOpLease lease;
    /**
     * The ONE authoritative settlement latch for this request. Guard:
     * RtsLock. {@link #trySettle} is only the persistent false-&gt;true
     * winner decision: no release, no result writes, no posts, no
     * clearing. Result recording and the winning settlement share the
     * completing path's RtsLock section.
     */
    boolean settled;

    StrerrorTask(
        BoundTask.OwnerKind owner,
        Fiber fiber,
        WaitEdge edge,
        int errnum,
        NativeSegment seg,
        long offset,
        long buflen) {
      this(owner, fiber, edge, errnum, seg, offset, buflen, null);
    }

    StrerrorTask(
        BoundTask.OwnerKind owner,
        Fiber fiber,
        WaitEdge edge,
        int errnum,
        NativeSegment seg,
        long offset,
        long buflen,
        NativeOpLease lease) {
      this.owner = owner;
      this.fiber = fiber;
      this.edge = edge;
      this.errnum = errnum;
      this.seg = seg;
      this.offset = offset;
      this.buflen = buflen;
      this.lease = lease;
    }

    @Override
    public BoundTask.OwnerKind owner() {
      return owner;
    }

    @Override
    public Fiber fiber() {
      return fiber;
    }

    @Override
    public WaitEdge token() {
      return edge;
    }

    @Override
    public NativeOpLease lease() {
      return lease;
    }

    @Override
    public boolean settled() {
      return settled;
    }

    @Override
    public boolean trySettle() {
      if (settled) {
        return false;
      }
      settled = true;
      return true;
    }

    MemorySegment slice() {
      return seg.segment().asSlice(offset, buflen);
    }
  }

  /**
   * Guard: RtsLock. Package-visible for test assertions. The waiter keeps
   * NO latch: {@link #settled} is an alias for the task's one
   * authoritative latch. A settled waiter is a completed/faulted request
   * whose handoff is posted but not yet applied by the owner; the owner
   * unlinks it in {@link StrerrorLane#afterWake} at wake-apply time.
   */
  static final class Waiter {
    final StrerrorTask task;
    final Fiber fiber;
    final WaitEdge edge;

    Waiter(StrerrorTask task, Fiber fiber, WaitEdge edge) {
      this.task = task;
      this.fiber = fiber;
      this.edge = edge;
    }

    /** Alias only: the ONE authoritative latch lives on {@link StrerrorTask}. */
    boolean settled() {
      return task.settled();
    }
  }

  /**
   * Detach one scheduler's linked waiters (shutdown path, D-126): their
   * fibers are dying via scheduler shutdown, so no completion is posted.
   * Mirrors {@link FdWaitOps#detach} / {@link SafeIoOps#detach}.
   */
  static void detachScheduler(Scheduler s) {
    synchronized (RtsLock.LOCK) {
      LANE.waiters.removeIf(w -> w.fiber.scheduler == s);
    }
  }

  /**
   * True while {@code s} owns a linked strerror waiter, settled or not
   * (RtsLock, D-127). Settled waiters deliberately remain linked until
   * owner {@link StrerrorLane#afterWake}, so linkage (not settled-ness)
   * marks pending-or-in-flight, closing the settle-then-post window for
   * idle roots — the same rule as the fd-wait and safe-io lanes.
   */
  static boolean hasPendingFor(Scheduler s) {
    synchronized (RtsLock.LOCK) {
      for (Waiter w : LANE.waiters) {
        if (w.fiber.scheduler == s) {
          return true;
        }
      }
      return false;
    }
  }
}
