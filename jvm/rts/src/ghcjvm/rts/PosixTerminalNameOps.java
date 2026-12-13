// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Real libc {@code ttyname}/{@code ptsname}/{@code ctermid} legs for the
 * pinned unix-2.8.8.0 terminal-name rows (slot termname59):
 * {@code foreign import ccall unsafe "ttyname" c_ttyname :: CInt -> IO
 * CString} ({@code System.Posix.Terminal[.ByteString|.PosixString]
 * .getTerminalName}), {@code capi unsafe "HsUnix.h ptsname" c_ptsname ::
 * CInt -> IO CString} ({@code getSlaveTerminalName}, ZC0 capi wrappers)
 * and {@code capi unsafe "termios.h ctermid" c_ctermid :: CString -> IO
 * CString} ({@code getControllingTerminalName}, ZC1 capi wrappers,
 * pinned caller passes {@code nullPtr}). Pinned JSTG shape (slot ff48):
 * args {@code addr} behind the state token for {@code ctermid} /
 * {@code int32} CInt lanes for the fd rows, result rep {@code addr}.
 *
 * <p>All three C functions answer a pointer to a libc-owned static
 * buffer (or, for {@code ctermid} with a non-null argument, the caller
 * buffer). That unbounded foreign pointer is never leaked to the
 * guest: on success the string is scanned under a hard {@value #MAX_NAME}
 * byte bound and copied, NUL included, into a fresh owned
 * {@link NativeSegment} whose {@link Addr} is returned; a missing NUL
 * inside the bound refuses fail-closed with a {@code REFUSED}
 * exception (never a truncated guest string). A C NULL return
 * answers {@link Addr#nullAddr()} after
 * publishing the FFM-captured errno ({@code ENOTTY} placeholder when
 * the capture is empty, {@code EINTR} on Java interrupt); success
 * preserves the errno cell exactly, matching the pinned
 * {@code throwErrnoIfNull} wrappers.
 *
 * <p>{@code ctermid} with a non-null buffer keeps the exact C
 * contract: the writable native span {@code [token, token+remaining)}
 * is handed to libc, the returned pointer must equal the slice start,
 * the written string must be NUL-terminated inside the span, and the
 * input {@link Addr} itself is returned (identity like
 * {@link PosixCwdOps#getcwd}). The C NULL carrier is the pure-zero
 * {@code Addr} (null owner, zero token — the {@code nullPtr} lane);
 * any other non-native profile refuses loudly before any downcall.
 *
 * <p>Binding is lazy per symbol through {@link PosixLibcLookup#candidates()}
 * with FFM {@code captureCallState("errno")}, exactly like
 * {@link PosixReadlinkOps}, gated on native access exactly like
 * {@link PosixTimesOps}. No {@code defaultLookup}, no bare-name lookup.
 */
public final class PosixTerminalNameOps {
  private PosixTerminalNameOps() {}

  /** Hard bound on scanned/copied name bytes (Linux PATH_MAX; Darwin names are shorter). */
  static final long MAX_NAME = 4096L;

  /** POSIX {@code L_ctermid} floor for a caller buffer: {@code "/dev/tty"} + NUL. */
  static final long MIN_CTERMID_BUF = 9L;

  @SuppressWarnings("restricted")
  private static final java.lang.foreign.StructLayout CAPTURE_LAYOUT =
      java.lang.foreign.Linker.Option.captureStateLayout();

  private static volatile java.lang.invoke.MethodHandle ttynameHandle;
  private static volatile java.lang.invoke.MethodHandle ptsnameHandle;
  private static volatile java.lang.invoke.MethodHandle ctermidHandle;

  @SuppressWarnings("restricted")
  private static java.lang.invoke.MethodHandle ttynameOp() {
    java.lang.invoke.MethodHandle h = ttynameHandle;
    if (h == null) {
      synchronized (PosixTerminalNameOps.class) {
        h = ttynameHandle;
        if (h == null) {
          h = bind("ttyname",
              java.lang.foreign.FunctionDescriptor.of(
                  java.lang.foreign.ValueLayout.ADDRESS,
                  java.lang.foreign.ValueLayout.JAVA_INT),
              "ttyname");
          ttynameHandle = h;
        }
      }
    }
    if (h == null) {
      throw new IllegalStateException(
          "REFUSED: PosixTerminalNameOps.ttyname has no libc ttyname binding on this JVM");
    }
    return h;
  }

  @SuppressWarnings("restricted")
  private static java.lang.invoke.MethodHandle ptsnameOp() {
    java.lang.invoke.MethodHandle h = ptsnameHandle;
    if (h == null) {
      synchronized (PosixTerminalNameOps.class) {
        h = ptsnameHandle;
        if (h == null) {
          h = bind("ptsname",
              java.lang.foreign.FunctionDescriptor.of(
                  java.lang.foreign.ValueLayout.ADDRESS,
                  java.lang.foreign.ValueLayout.JAVA_INT),
              "ptsname");
          ptsnameHandle = h;
        }
      }
    }
    if (h == null) {
      throw new IllegalStateException(
          "REFUSED: PosixTerminalNameOps.ptsname has no libc ptsname binding on this JVM");
    }
    return h;
  }

  @SuppressWarnings("restricted")
  private static java.lang.invoke.MethodHandle ctermidOp() {
    java.lang.invoke.MethodHandle h = ctermidHandle;
    if (h == null) {
      synchronized (PosixTerminalNameOps.class) {
        h = ctermidHandle;
        if (h == null) {
          h = bind("ctermid",
              java.lang.foreign.FunctionDescriptor.of(
                  java.lang.foreign.ValueLayout.ADDRESS,
                  java.lang.foreign.ValueLayout.ADDRESS),
              "ctermid");
          ctermidHandle = h;
        }
      }
    }
    if (h == null) {
      throw new IllegalStateException(
          "REFUSED: PosixTerminalNameOps.ctermid has no libc ctermid binding on this JVM");
    }
    return h;
  }

  /** First allowlisted candidate providing {@code symbol} wins; null when unbound. */
  @SuppressWarnings("restricted")
  private static java.lang.invoke.MethodHandle bind(
      String symbol, java.lang.foreign.FunctionDescriptor desc, String what) {
    PosixFdOps.requireNativeProfile();
    for (String candidate : PosixLibcLookup.candidates()) {
      java.lang.foreign.SymbolLookup lookup;
      try {
        lookup = java.lang.foreign.SymbolLookup.libraryLookup(
            candidate, java.lang.foreign.Arena.global());
      } catch (RuntimeException e) {
        continue;
      }
      var found = lookup.find(symbol);
      if (found.isPresent()) {
        try {
          return java.lang.foreign.Linker.nativeLinker().downcallHandle(
              found.get(), desc,
              java.lang.foreign.Linker.Option.captureCallState("errno"));
        } catch (RuntimeException e) {
          throw new IllegalStateException(
              "REFUSED: PosixTerminalNameOps." + what + " downcall bind failed: " + e, e);
        }
      }
    }
    return null;
  }

  /**
   * {@code ttyname(fd)}: the terminal name for {@code fd} (for
   * example {@code ttyname(0)}), copied bounded out of libc's static
   * buffer into an owned segment. C NULL answers
   * {@link Addr#nullAddr()} with the captured errno published
   * ({@code EBADF} on a bad fd, {@code ENOTTY} on a non-terminal).
   */
  @SuppressWarnings("restricted")
  public static Addr ttyname(int fd) {
    var handle = ttynameOp();
    try (var arena = java.lang.foreign.Arena.ofConfined()) {
      @SuppressWarnings("restricted")
      java.lang.foreign.MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      java.lang.foreign.MemorySegment out;
      try {
        out = (java.lang.foreign.MemorySegment) handle.invokeExact(state, fd);
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
        DeviceErrno.set(DeviceErrno.EINTR);
        return Addr.nullAddr();
      } catch (Throwable e) {
        throw new IllegalStateException(
            "REFUSED: PosixTerminalNameOps.ttyname downcall failed: " + e, e);
      }
      return copyBounded(out, state, "ttyname");
    }
  }

  /**
   * {@code ptsname(fd)}: the slave pseudo-terminal name for a master
   * fd, copied bounded out of libc's static buffer into an owned
   * segment. C NULL answers {@link Addr#nullAddr()} with the captured
   * errno published.
   */
  @SuppressWarnings("restricted")
  public static Addr ptsname(int fd) {
    var handle = ptsnameOp();
    try (var arena = java.lang.foreign.Arena.ofConfined()) {
      @SuppressWarnings("restricted")
      java.lang.foreign.MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      java.lang.foreign.MemorySegment out;
      try {
        out = (java.lang.foreign.MemorySegment) handle.invokeExact(state, fd);
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
        DeviceErrno.set(DeviceErrno.EINTR);
        return Addr.nullAddr();
      } catch (Throwable e) {
        throw new IllegalStateException(
            "REFUSED: PosixTerminalNameOps.ptsname downcall failed: " + e, e);
      }
      return copyBounded(out, state, "ptsname");
    }
  }

  /**
   * {@code ctermid(buf)}: with the C NULL carrier ({@code nullPtr} in
   * the pinned caller) the controlling-terminal name is copied
   * bounded out of libc's static buffer into an owned segment; with
   * a writable native buffer libc writes {@code "/dev/tty"} into
   * the span, the written string must be NUL-terminated inside it,
   * and the input {@code buf} is returned itself. C NULL answers
   * {@link Addr#nullAddr()} with the captured errno published. A
   * null Java reference, a non-native non-null profile, a closed or
   * read-only owner, an undersized span, or a lifted intersection refuses
   * loudly before any downcall.
   */
  @SuppressWarnings("restricted")
  public static Addr ctermid(Addr buf) {
    if (buf == null) {
      throw new IllegalStateException("REFUSED: ctermid with null Addr");
    }
    boolean cNull = buf.owner == null && buf.token == 0L;
    java.lang.foreign.MemorySegment slice = null;
    long remaining = 0L;
    if (!cNull) {
      if (buf.profile() != Addr.Profile.NATIVE) {
        throw new IllegalStateException(
            "REFUSED: ctermid needs a native Addr buffer or C NULL, have " + buf.profile());
      }
      if (!(buf.owner instanceof NativeSegment seg) || seg.isClosed()) {
        throw new IllegalStateException("REFUSED: ctermid owner closed or missing");
      }
      long base = buf.token;
      long size = seg.byteSize();
      if (base < 0 || base > size) {
        throw new IllegalStateException(
            "REFUSED: ctermid buffer token " + base + " outside 0.." + size);
      }
      remaining = size - base;
      if (remaining < MIN_CTERMID_BUF) {
        // POSIX: a non-null ctermid buffer holds at least L_ctermid
        // bytes (9 pinned: "/dev/tty" + NUL); below that libc would
        // write past the slice end, so refuse before any downcall.
        throw new IllegalStateException(
            "REFUSED: ctermid buffer span " + remaining + " at token " + base
                + " below L_ctermid floor " + MIN_CTERMID_BUF);
      }
      if (seg.segment().isReadOnly()) {
        throw new IllegalStateException(
            "REFUSED: ctermid buffer target is read-only; refusing output span ["
                + base + ",+" + remaining + ")");
      }
      buf.refuseIfLiftedIntersect("ctermid buf", base, remaining);
      slice = seg.segment().asSlice(base, remaining);
    }
    var handle = ctermidOp();
    try (var arena = java.lang.foreign.Arena.ofConfined()) {
      @SuppressWarnings("restricted")
      java.lang.foreign.MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      java.lang.foreign.MemorySegment out;
      java.lang.foreign.MemorySegment arg =
          cNull ? java.lang.foreign.MemorySegment.NULL : slice;
      try {
        out = (java.lang.foreign.MemorySegment) handle.invokeExact(state, arg);
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
        DeviceErrno.set(DeviceErrno.EINTR);
        return Addr.nullAddr();
      } catch (Throwable e) {
        throw new IllegalStateException(
            "REFUSED: PosixTerminalNameOps.ctermid downcall failed: " + e, e);
      }
      if (cNull) {
        return copyBounded(out, state, "ctermid");
      }
      if (out == null || out.equals(java.lang.foreign.MemorySegment.NULL)) {
        int captured = state.get(java.lang.foreign.ValueLayout.JAVA_INT, 0L);
        DeviceErrno.set(captured != 0 ? captured : DeviceErrno.EINVAL);
        return Addr.nullAddr();
      }
      if (out.address() != slice.address()) {
        throw new IllegalStateException(
            "REFUSED: PosixTerminalNameOps.ctermid returned a foreign pointer " + out.address()
                + " for buffer slice " + slice.address());
      }
      if (scanBounded(slice, remaining) < 0L) {
        throw new IllegalStateException(
            "REFUSED: PosixTerminalNameOps.ctermid result is not NUL-terminated within "
                + remaining + " bytes");
      }
      return buf;
    }
  }

  /**
   * Copy the NUL-terminated string at {@code out} (a libc static
   * buffer of unbounded declared extent) into a fresh owned segment,
   * scanning at most {@value #MAX_NAME} bytes. C NULL publishes the
   * captured errno and answers {@link Addr#nullAddr()}; a name with
   * no NUL inside the bound refuses loudly (fail closed, never a
   * truncated guest string).
   */
  @SuppressWarnings("restricted")
  private static Addr copyBounded(
      java.lang.foreign.MemorySegment out, java.lang.foreign.MemorySegment state, String what) {
    if (out == null || out.equals(java.lang.foreign.MemorySegment.NULL)) {
      int captured = state.get(java.lang.foreign.ValueLayout.JAVA_INT, 0L);
      DeviceErrno.set(captured != 0 ? captured : DeviceErrno.ENOTTY);
      return Addr.nullAddr();
    }
    // FFM returns libc pointers with zero extent. These three APIs return
    // NUL-terminated names. Read only through the first NUL, up to MAX_NAME.
    out = out.reinterpret(MAX_NAME);
    long len = scanBounded(out, MAX_NAME);
    if (len < 0L) {
      throw new IllegalStateException(
          "REFUSED: PosixTerminalNameOps." + what + " name is not NUL-terminated within "
              + MAX_NAME + " bytes");
    }
    NativeSegment copy = new NativeSegment(len + 1L);
    for (long i = 0L; i < len; i++) {
      copy.setByte(i, out.get(java.lang.foreign.ValueLayout.JAVA_BYTE, i));
    }
    copy.setByte(len, (byte) 0);
    return copy.addr(0L);
  }

  /**
   * Length of the NUL-terminated string at the start of {@code seg},
   * scanning at most {@code bound} bytes; -1 when no NUL is found
   * inside the bound. Never reads at or beyond {@code bound}.
   */
  @SuppressWarnings("restricted")
  private static long scanBounded(java.lang.foreign.MemorySegment seg, long bound) {
    for (long i = 0L; i < bound; i++) {
      if (seg.get(java.lang.foreign.ValueLayout.JAVA_BYTE, i) == 0) {
        return i;
      }
    }
    return -1L;
  }
}
