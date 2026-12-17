// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Real libc {@code readlink} leg for pinned unix-2.8.8.0
 * {@code System.Posix.Files.readSymbolicLink} (slot link57):
 * {@code foreign import ccall unsafe "readlink"
 * c_readlink :: CString -> CString -> CSize -> IO CInt}, called only into
 * an {@code allocaArray0 PATH_MAX} buffer with length {@code PATH_MAX}
 * and wrapped in {@code throwErrnoPathIfMinus1} (pinned JSTG:
 * args addr/addr/word64 behind the state token, result rep int32).
 *
 * <p>Binding is lazy through {@link PosixLibcLookup#candidates()} with
 * FFM {@code captureCallState("errno")}, exactly like
 * {@link PosixTimesOps}. The host libc owns the symlink resolution and
 * every write into the caller buffer slice (this class never writes
 * the buffer in Java); POSIX {@code readlink} does not NUL-terminate
 * and truncates silently when {@code bufsiz} is short, returning
 * {@code bufsiz}. A -1 result publishes the captured errno to
 * {@link DeviceErrno} (EINVAL placeholder when the capture is empty,
 * EINTR on Java interrupt) and returns -1; success preserves the
 * errno cell exactly.
 *
 * <p>Bounded Addr access before any downcall: both addresses must be
 * open native spans; the path span must be NUL-terminated inside its
 * segment (the slice handed to libc ends at that NUL); {@code bufsiz}
 * must fit the remaining writable buffer span (a read-only or
 * lifted-intersecting buffer refuses). LP64 pinned profile:
 * {@code size_t}/{@code CSize} is the 8-byte JAVA_LONG lane and the
 * {@code ssize_t} return is forwarded through the pinned CInt lane
 * (pinned callers pass PATH_MAX=1024, so no truncation of the return
 * bits occurs there). Bad spans refuse loudly with no C-NULL punning
 * and no downcall.
 */
public final class PosixReadlinkOps {
  private PosixReadlinkOps() {}

  @SuppressWarnings("restricted")
  private static final java.lang.foreign.StructLayout CAPTURE_LAYOUT =
      java.lang.foreign.Linker.Option.captureStateLayout();

  private static volatile java.lang.invoke.MethodHandle readlinkHandle;

  @SuppressWarnings("restricted")
  private static java.lang.invoke.MethodHandle readlinkOp() {
    java.lang.invoke.MethodHandle h = readlinkHandle;
    if (h == null) {
      synchronized (PosixReadlinkOps.class) {
        h = readlinkHandle;
        if (h == null) {
          h = bind("readlink",
              java.lang.foreign.FunctionDescriptor.of(
                  java.lang.foreign.ValueLayout.JAVA_INT,
                  java.lang.foreign.ValueLayout.ADDRESS,
                  java.lang.foreign.ValueLayout.ADDRESS,
                  java.lang.foreign.ValueLayout.JAVA_LONG));
          readlinkHandle = h;
        }
      }
    }
    if (h == null) {
      throw new IllegalStateException(
          "REFUSED: PosixReadlinkOps.readlink has no libc readlink binding on this JVM");
    }
    return h;
  }

  /** First allowlisted candidate providing {@code symbol} wins; null when unbound. */
  @SuppressWarnings("restricted")
  private static java.lang.invoke.MethodHandle bind(
      String symbol, java.lang.foreign.FunctionDescriptor desc) {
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
          return null;
        }
      }
    }
    return null;
  }

  /**
   * {@code readlink(pathname, buf, bufsiz)}: the host libc resolves the
   * symlink at the NUL-terminated native path span and writes up to
   * {@code bufsiz} bytes (unterminated, possibly truncated) into the
   * caller buffer slice. Returns the byte count placed on success
   * (errno cell preserved); on a kernel -1 publishes the captured
   * errno (EINVAL when empty) and returns -1. Any bad span (null or
   * non-native address, closed owner, unterminated path, read-only or
   * short buffer, lifted intersection, unsigned-overflow bufsiz)
   * refuses loudly before any downcall.
   */
  @SuppressWarnings("restricted")
  public static int readlink(Addr path, Addr buf, long bufsiz) {
    var pathSlice = pathSlice(path);
    var bufSlice = bufSlice(buf, bufsiz);
    var handle = readlinkOp();
    try (var arena = java.lang.foreign.Arena.ofConfined()) {
      @SuppressWarnings("restricted")
      java.lang.foreign.MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      int rc = (int) handle.invokeExact(state, pathSlice, bufSlice, bufsiz);
      if (rc == -1) {
        int captured = state.get(java.lang.foreign.ValueLayout.JAVA_INT, 0L);
        DeviceErrno.set(captured != 0 ? captured : DeviceErrno.EINVAL);
        return -1;
      }
      if (rc < 0 || rc > bufsiz) {
        // POSIX kernel contract: success count in [0, bufsiz] (bufsiz
        // itself means silent truncation, never NUL-terminated).
        throw new IllegalStateException(
            "REFUSED: readlink kernel returned count " + rc + " outside 0.." + bufsiz);
      }
      return rc;
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return -1;
    } catch (Throwable e) {
      throw new IllegalStateException(
          "REFUSED: PosixReadlinkOps.readlink downcall failed: " + e, e);
    }
  }

  /** NUL-terminated native path slice; refuses before any downcall. */
  @SuppressWarnings("restricted")
  private static java.lang.foreign.MemorySegment pathSlice(Addr path) {
    NativeSegment seg = nativeOpen(path, "path");
    long base = path.token;
    long size = seg.byteSize();
    if (base < 0 || base > size) {
      throw new IllegalStateException(
          "REFUSED: readlink path span starts at " + base + " outside 0.." + size);
    }
    var segment = seg.segment();
    long len = 0;
    while (base + len < size) {
      if (segment.get(java.lang.foreign.ValueLayout.JAVA_BYTE, base + len) == 0) {
        return segment.asSlice(base, len + 1);
      }
      len++;
    }
    throw new IllegalStateException(
        "REFUSED: readlink path is not NUL-terminated within its native span");
  }

  /** Bounded writable buffer slice of exactly {@code bufsiz} bytes. */
  @SuppressWarnings("restricted")
  private static java.lang.foreign.MemorySegment bufSlice(Addr buf, long bufsiz) {
    if (bufsiz < 0) {
      throw new IllegalStateException(
          "REFUSED: readlink bufsiz " + bufsiz + " overflows the signed size lane");
    }
    if (bufsiz > Integer.MAX_VALUE) {
      // The return rides the pinned int32 CInt lane: a kernel count
      // above INT_MAX would wrap negative and masquerade as failure
      // (or, at exactly 2^31, as a bogus negative success count).
      throw new IllegalStateException(
          "REFUSED: readlink bufsiz " + bufsiz + " outside the int32 return lane");
    }
    NativeSegment seg = nativeOpen(buf, "buf");
    long base = buf.token;
    long size = seg.byteSize();
    if (base < 0 || base > size || bufsiz > size - base) {
      throw new IllegalStateException(
          "REFUSED: readlink buf span over [" + base + ",+" + bufsiz
              + ") outside 0.." + size);
    }
    if (seg.segment().isReadOnly()) {
      throw new IllegalStateException(
          "REFUSED: readlink buf target is read-only; refusing output span ["
              + base + ",+" + bufsiz + ")");
    }
    buf.refuseIfLiftedIntersect("readlink buf", base, bufsiz);
    return seg.segment().asSlice(base, bufsiz);
  }

  private static NativeSegment nativeOpen(Addr a, String what) {
    if (a == null) {
      throw new IllegalStateException("REFUSED: readlink with null Addr (" + what + ")");
    }
    if (a.profile() != Addr.Profile.NATIVE) {
      throw new IllegalStateException(
          "REFUSED: readlink " + what + " needs a native Addr, have " + a.profile());
    }
    if (!(a.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw new IllegalStateException("REFUSED: readlink " + what + " owner closed or missing");
    }
    return seg;
  }
}
