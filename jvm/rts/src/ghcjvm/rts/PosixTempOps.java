// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.Arena;
import java.lang.foreign.FunctionDescriptor;
import java.lang.foreign.Linker;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.SymbolLookup;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.MethodHandle;

/**
 * Real libc {@code mkstemp}/{@code mkstemps}/{@code mkdtemp} legs for
 * the pinned unix-2.8.8.0 {@code capi unsafe} wrappers (slot temp59):
 * {@code System.Posix.Temp}, {@code .ByteString} and {@code .PosixString}
 * each declare {@code c_mkstemp :: CString -> IO CInt},
 * {@code c_mkstemps :: CString -> CInt -> IO CInt} and
 * {@code c_mkdtemp :: CString -> IO CString} (ff48.tsv labels
 * ZC2/ZC1/ZC0 in each module; pinned callers append {@code "XXXXXX"}
 * (plus the suffix for {@code mkstemps}) and wrap the result in
 * {@code throwErrnoIfMinus1} / {@code throwErrnoIfNull}).
 *
 * <p>Binding is lazy and per symbol through
 * {@link PosixLibcLookup#candidates()} with
 * {@code captureCallState("errno")} on every downcall, exactly like
 * {@link PosixPathOps}. Success preserves the {@link DeviceErrno} cell
 * exactly, like C; {@code mkstemp}/{@code mkstemps} returning -1 (and
 * {@code mkdtemp} returning null) publish the captured errno (EINVAL
 * placeholder when the capture is empty, EINTR on Java interrupt) and
 * return the pinned failure sentinel (-1 / {@link Addr#nullAddr()}).
 *
 * <p>Template rule (bounded native spans): the template must be an
 * open, writable NATIVE {@link Addr} whose span holds a NUL-terminated
 * string ending in the six {@code X}s libc replaces (for
 * {@code mkstemps}, immediately before the declared suffix of
 * {@code suffixLen} bytes). Null, non-NATIVE, closed/read-only,
 * out-of-span, unterminated, lifted-intersecting, or X-less templates
 * refuse loudly BEFORE any downcall, with errno untouched and no
 * filesystem effect. The bounded scan never reads past the owner's
 * span. On success libc has mutated the six {@code X}s in place in
 * the caller's span (the pinned callers then peek the mutated name
 * from the same buffer); {@code mkdtemp} additionally verifies the
 * returned pointer is exactly the template address and the mutated
 * span stays NUL-terminated inside its segment before returning the
 * caller's own {@link Addr}.
 */
public final class PosixTempOps {
  private PosixTempOps() {}

  @SuppressWarnings("restricted")
  private static final java.lang.foreign.StructLayout CAPTURE_LAYOUT =
      Linker.Option.captureStateLayout();

  private static volatile MethodHandle mkstempHandle;
  private static volatile MethodHandle mkstempsHandle;
  private static volatile MethodHandle mkdtempHandle;

  private static MethodHandle mkstempOp() {
    return handle("mkstemp",
        FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS));
  }

  private static MethodHandle mkstempsOp() {
    return handle("mkstemps",
        FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS,
            ValueLayout.JAVA_INT));
  }

  private static MethodHandle mkdtempOp() {
    return handle("mkdtemp",
        FunctionDescriptor.of(ValueLayout.ADDRESS, ValueLayout.ADDRESS));
  }

  @SuppressWarnings("restricted")
  private static MethodHandle handle(String symbol, FunctionDescriptor desc) {
    MethodHandle cached = cachedFor(symbol);
    if (cached != null) {
      return cached;
    }
    synchronized (PosixTempOps.class) {
      MethodHandle h = cachedFor(symbol);
      if (h != null) {
        return h;
      }
      h = bind(symbol, desc);
      if (h == null) {
        throw new IllegalStateException(
            "REFUSED: PosixTempOps." + symbol + " has no libc binding on this JVM");
      }
      switch (symbol) {
        case "mkstemp" -> mkstempHandle = h;
        case "mkstemps" -> mkstempsHandle = h;
        default -> mkdtempHandle = h;
      }
      return h;
    }
  }

  private static MethodHandle cachedFor(String symbol) {
    return switch (symbol) {
      case "mkstemp" -> mkstempHandle;
      case "mkstemps" -> mkstempsHandle;
      default -> mkdtempHandle;
    };
  }

  /** First allowlisted candidate providing {@code symbol} wins; null when unbound. */
  @SuppressWarnings("restricted")
  private static MethodHandle bind(String symbol, FunctionDescriptor desc) {
    PosixFdOps.requireNativeProfile();
    for (String candidate : PosixLibcLookup.candidates()) {
      SymbolLookup lookup;
      try {
        lookup = SymbolLookup.libraryLookup(candidate, Arena.global());
      } catch (RuntimeException e) {
        continue;
      }
      var found = lookup.find(symbol);
      if (found.isPresent()) {
        try {
          return Linker.nativeLinker().downcallHandle(
              found.get(), desc, Linker.Option.captureCallState("errno"));
        } catch (RuntimeException e) {
          return null;
        }
      }
    }
    return null;
  }

  /** True once every family symbol resolves on this JVM (check seam). */
  static boolean allBound() {
    try {
      mkstempOp();
      mkstempsOp();
      mkdtempOp();
      return true;
    } catch (IllegalStateException e) {
      return false;
    }
  }

  private static IllegalStateException refuse(String what, String why) {
    return new IllegalStateException("REFUSED: PosixTempOps " + what + " " + why);
  }

  /**
   * Bounded writable template slice; see the class-level template
   * rule. {@code suffixLen} is the declared suffix length (0 for
   * {@code mkstemp}/{@code mkdtemp}); the six {@code X}s must sit
   * immediately before it. Refuses before any downcall.
   */
  @SuppressWarnings("restricted")
  private static MemorySegment templateSlice(Addr tpl, String what, long suffixLen) {
    if (tpl == null) {
      throw refuse(what, "with null Addr template");
    }
    if (tpl.profile() != Addr.Profile.NATIVE) {
      throw refuse(what, "template is not a NATIVE Addr");
    }
    if (!(tpl.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw refuse(what, "template owner closed or missing");
    }
    if (seg.segment().isReadOnly()) {
      throw refuse(what, "template target is read-only; libc must mutate the XXXXXX in place");
    }
    long offset = tpl.token;
    long size = seg.byteSize();
    if (offset < 0L || Long.compareUnsigned(offset, size) > 0) {
      throw refuse(what, "span " + Long.toUnsignedString(offset) + " over segment of " + size);
    }
    MemorySegment mem = seg.segment();
    long remaining = size - offset;
    long len = -1L;
    for (long i = 0L; i < remaining; i++) {
      if (mem.get(ValueLayout.JAVA_BYTE, offset + i) == 0) {
        len = i;
        break;
      }
    }
    if (len < 0L) {
      throw refuse(what, "template has no NUL in " + remaining + " bytes");
    }
    if (suffixLen < 0L || suffixLen > Integer.MAX_VALUE) {
      throw refuse(what, "suffix length " + suffixLen + " outside the CInt lane");
    }
    if (suffixLen > len - 6L) {
      throw refuse(what, "suffix length " + suffixLen
          + " leaves no XXXXXX in a " + len + "-byte template");
    }
    long xStart = len - suffixLen - 6L;
    for (long i = 0L; i < 6L; i++) {
      if (mem.get(ValueLayout.JAVA_BYTE, offset + xStart + i) != (byte) 'X') {
        throw refuse(what, "template does not end in XXXXXX before its suffix");
      }
    }
    tpl.refuseIfLiftedIntersect("PosixTempOps " + what, offset, len + 1);
    return mem.asSlice(offset, len + 1);
  }

  private static int checkedSuffix(long suffixLen) {
    if (suffixLen < 0L || suffixLen > Integer.MAX_VALUE) {
      throw refuse("mkstemps", "suffix length " + suffixLen + " outside the CInt lane");
    }
    return (int) suffixLen;
  }

  /** Post-downcall: the mutated span must still be NUL-terminated at its end. */
  @SuppressWarnings("restricted")
  private static void checkMutated(MemorySegment slice, String what) {
    if (slice.get(ValueLayout.JAVA_BYTE, slice.byteSize() - 1L) != 0) {
      throw refuse(what, "mutated template lost its terminating NUL");
    }
  }

  /** {@code int mkstemp(char* template)} (unix {@code c_mkstemp}). */
  public static int mkstemp(Addr template) {
    MemorySegment slice = templateSlice(template, "mkstemp", 0L);
    try (var arena = Arena.ofConfined()) {
      @SuppressWarnings("restricted")
      MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      int fd = (int) mkstempOp().invokeExact(state, slice);
      if (fd == -1) {
        int captured = state.get(ValueLayout.JAVA_INT, 0L);
        DeviceErrno.set(captured != 0 ? captured : DeviceErrno.EINVAL);
        return -1;
      }
      checkMutated(slice, "mkstemp");
      return fd;
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return -1;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable e) {
      throw new IllegalStateException(
          "REFUSED: PosixTempOps.mkstemp downcall failed: " + e, e);
    }
  }

  /** {@code int mkstemps(char* template, int suffixlen)} (unix {@code c_mkstemps}). */
  public static int mkstemps(Addr template, long suffixLen) {
    int slen = checkedSuffix(suffixLen);
    MemorySegment slice = templateSlice(template, "mkstemps", suffixLen);
    try (var arena = Arena.ofConfined()) {
      @SuppressWarnings("restricted")
      MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      int fd = (int) mkstempsOp().invokeExact(state, slice, slen);
      if (fd == -1) {
        int captured = state.get(ValueLayout.JAVA_INT, 0L);
        DeviceErrno.set(captured != 0 ? captured : DeviceErrno.EINVAL);
        return -1;
      }
      checkMutated(slice, "mkstemps");
      return fd;
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return -1;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable e) {
      throw new IllegalStateException(
          "REFUSED: PosixTempOps.mkstemps downcall failed: " + e, e);
    }
  }

  /**
   * {@code char* mkdtemp(char* template)} (unix {@code c_mkdtemp}):
   * returns the caller's template {@link Addr} on success (libc
   * returns the template pointer itself), {@link Addr#nullAddr()}
   * with errno published on failure.
   */
  public static Addr mkdtemp(Addr template) {
    MemorySegment slice = templateSlice(template, "mkdtemp", 0L);
    try (var arena = Arena.ofConfined()) {
      @SuppressWarnings("restricted")
      MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      MemorySegment result = (MemorySegment) mkdtempOp().invokeExact(state, slice);
      if (result == null || result.address() == 0L) {
        int captured = state.get(ValueLayout.JAVA_INT, 0L);
        DeviceErrno.set(captured != 0 ? captured : DeviceErrno.EINVAL);
        return Addr.nullAddr();
      }
      if (result.address() != slice.address()) {
        throw refuse("mkdtemp", "returned pointer is not the template address");
      }
      checkMutated(slice, "mkdtemp");
      return template;
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return Addr.nullAddr();
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable e) {
      throw new IllegalStateException(
          "REFUSED: PosixTempOps.mkdtemp downcall failed: " + e, e);
    }
  }
}
