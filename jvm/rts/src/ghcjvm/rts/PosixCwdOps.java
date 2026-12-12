// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Real libc {@code getcwd(buf, size)} leg for the pinned
 * {@code ccall unsafe static getcwd(addr, word64, void#) -> addr} row
 * (unix-2.8.8.0 {@code System.Posix.Directory} and its ByteString /
 * PosixPath twins; slot cwd56): the host libc writes the
 * NUL-terminated current working directory directly into the caller's
 * native span and returns that same buffer, or C NULL on failure.
 *
 * <p>Pinned JSTG ({@code System.Posix.Directory.getWorkingDirectory}):
 * the caller passes an {@code allocaBytes PATH_MAX} buffer and the
 * byte count {@code PATH_MAX} (1024 on Darwin, 4096 on Linux) on the
 * {@code word64} lane, null-checks the {@code addr} result against
 * {@code null-addr} with {@code eqAddr#}, retries with a doubled
 * buffer only when {@code __hscore_get_errno} reads {@code ERANGE},
 * and otherwise raises via {@code throwErrno}. This leg therefore
 * preserves that contract exactly: success answers the input
 * {@link Addr} itself (same owner and token, so the caller's address
 * identity checks hold), preserves the {@link DeviceErrno} cell
 * (C leaves errno unspecified on success), and never allocates or
 * frees a guest buffer. Failure (C NULL return) answers
 * {@link Addr#nullAddr()} -- the pure-zero carrier the caller's
 * {@code eqAddr#} null check recognises -- after publishing the
 * FFM-captured kernel errno ({@code ERANGE} when the buffer is too
 * small, {@code EINVAL} placeholder when the capture is empty,
 * {@code EINTR} on Java interrupt).
 *
 * <p>Buffer limits are enforced BEFORE any downcall: the explicit
 * unsigned {@code size} must fit the writable native span remaining
 * at the buffer token ({@code size <= byteSize - token}, unsigned
 * comparison so a hot-bit {@code word64} refuses instead of
 * narrowing). An over-span size, a null Java reference, a C NULL
 * buffer ({@link Addr#nullAddr()} or any non-native profile), a
 * closed or read-only owner, and a lifted intersection all refuse
 * loudly with {@code REFUSED} and touch neither the buffer nor the
 * errno cell. The C malloc leg ({@code getcwd(NULL, 0)} returning a
 * caller-freed heap pointer) carries no pinned caller and no
 * {@link NativeSegment} ownership story here, so a null buffer
 * refuses fail-closed rather than fabricating an unbounded borrow;
 * {@code size == 0} into a real buffer still reaches libc, which
 * answers NULL/{@code EINVAL} on both pinned systems.
 *
 * <p>Binding is lazy per symbol through
 * {@link PosixLibcLookup#candidates()} with explicit
 * {@code libraryLookup} against the frozen allowlisted candidates
 * (never {@code defaultLookup}), gated on native access exactly
 * like {@link PosixTimesOps}, with FFM
 * {@code captureCallState("errno")}. No JDK directory cache and no
 * formatted-string emulation: the answer is the live kernel cwd
 * written by libc itself into the guest span.
 */
public final class PosixCwdOps {
  private PosixCwdOps() {}

  @SuppressWarnings("restricted")
  private static final java.lang.foreign.StructLayout CAPTURE_LAYOUT =
      java.lang.foreign.Linker.Option.captureStateLayout();

  private static volatile java.lang.invoke.MethodHandle getcwdHandle;

  @SuppressWarnings("restricted")
  private static java.lang.invoke.MethodHandle getcwdOp() {
    java.lang.invoke.MethodHandle h = getcwdHandle;
    if (h == null) {
      synchronized (PosixCwdOps.class) {
        h = getcwdHandle;
        if (h == null) {
          h = bind("getcwd",
              java.lang.foreign.FunctionDescriptor.of(
                  java.lang.foreign.ValueLayout.ADDRESS,
                  java.lang.foreign.ValueLayout.ADDRESS,
                  java.lang.foreign.ValueLayout.JAVA_LONG));
          getcwdHandle = h;
        }
      }
    }
    if (h == null) {
      throw new IllegalStateException(
          "REFUSED: PosixCwdOps.getcwd has no libc getcwd binding on this JVM");
    }
    return h;
  }

  /** First allowlisted candidate providing {@code symbol} wins; null when unbound. */
  @SuppressWarnings("restricted")
  private static java.lang.invoke.MethodHandle bind(
      String symbol, java.lang.foreign.FunctionDescriptor desc) {
    PosixFdOps.requireNativeAccess();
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
          return null;
        }
      }
    }
    return null;
  }

  /**
   * {@code getcwd(buf, size)}: {@code size} is the raw {@code word64}
   * lane bits (C {@code size_t}, unsigned 64-bit on both pinned LP64
   * profiles), forwarded to libc verbatim after the span check.
   *
   * @return the input {@code buf} on success; {@link Addr#nullAddr()}
   *     on a C NULL return, with the captured errno published
   */
  @SuppressWarnings("restricted")
  public static Addr getcwd(Addr buf, long size) {
    java.lang.foreign.MemorySegment slice = writableSpanSlice(buf, size);
    java.lang.invoke.MethodHandle handle = getcwdOp();
    java.lang.foreign.MemorySegment out;
    try (var arena = java.lang.foreign.Arena.ofConfined()) {
      java.lang.foreign.MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      try {
        out = (java.lang.foreign.MemorySegment) handle.invokeExact(state, slice, size);
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
        DeviceErrno.set(DeviceErrno.EINTR);
        return Addr.nullAddr();
      } catch (Throwable e) {
        throw new IllegalStateException(
            "REFUSED: PosixCwdOps.getcwd downcall failed: " + e, e);
      }
      if (out == null || out.equals(java.lang.foreign.MemorySegment.NULL)) {
        int captured = state.get(java.lang.foreign.ValueLayout.JAVA_INT, 0L);
        DeviceErrno.set(captured != 0 ? captured : DeviceErrno.EINVAL);
        return Addr.nullAddr();
      }
      if (out.address() != slice.address()) {
        throw new IllegalStateException(
            "REFUSED: PosixCwdOps.getcwd returned a foreign pointer " + out.address()
                + " for buffer slice " + slice.address());
      }
      return buf;
    }
  }

  /**
   * The writable native slice {@code [token, token+size)} of {@code buf},
   * refusing loudly BEFORE any downcall when the span cannot hold the
   * caller-declared C size. {@code size} is compared unsigned against
   * the remaining span, so any {@code word64} above the segment extent
   * (including hot-bit values) refuses instead of narrowing.
   */
  @SuppressWarnings("restricted")
  private static java.lang.foreign.MemorySegment writableSpanSlice(Addr buf, long size) {
    if (buf == null) {
      throw new IllegalStateException("REFUSED: getcwd with null Addr");
    }
    if (buf.profile() != Addr.Profile.NATIVE) {
      throw new IllegalStateException(
          "REFUSED: getcwd needs a native Addr buffer, have " + buf.profile()
              + " (a null buffer refuses; the getcwd(NULL, 0) malloc leg is unsupported)");
    }
    if (!(buf.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw new IllegalStateException("REFUSED: getcwd owner closed or missing");
    }
    long base = buf.token;
    long extent = seg.byteSize();
    if (base < 0 || base > extent) {
      throw new IllegalStateException(
          "REFUSED: getcwd buffer token " + base + " outside 0.." + extent);
    }
    long remaining = extent - base;
    if (Long.compareUnsigned(size, remaining) > 0) {
      throw new IllegalStateException(
          "REFUSED: getcwd size " + Long.toUnsignedString(size)
              + " exceeds buffer span " + remaining + " at token " + base);
    }
    if (size != 0L && seg.segment().isReadOnly()) {
      throw new IllegalStateException(
          "REFUSED: getcwd buffer target is read-only; refusing output span ["
              + base + ",+" + size + ")");
    }
    buf.refuseIfLiftedIntersect("getcwd buffer", base, size);
    return seg.segment().asSlice(base, size);
  }
}
