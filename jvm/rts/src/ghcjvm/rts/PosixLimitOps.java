// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Exact FFM legs for the two pinned resource-limit foreign ops
 * {@code getrlimit} and {@code setrlimit} (both {@code capi unsafe}
 * in unix-2.8.8.0, {@code System.Posix.Resource}).
 *
 * <p>Note [Posix Limit Ops Rlimit Layout]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * The pinned Haskell shapes are {@code CInt -> Ptr RLimit -> IO CInt}
 * for both wrappers ({@code c_getrlimit}/{@code c_setrlimit} over
 * {@code data {-# CTYPE "struct rlimit" #-} RLimit}), called only
 * into {@code allocaBytes (#const sizeof(struct rlimit))} behind
 * {@code throwErrnoIfMinus1_} / {@code throwErrnoIfMinus1}; pinned
 * JSTG shows args int32/addr behind the state token, result rep
 * int32. {@code struct rlimit} is two {@code rlim_t} fields,
 * {@code rlim_cur} (soft) then {@code rlim_max} (hard): {@code rlim_t}
 * is an unsigned long (Darwin {@code __darwin_rlim_t}; glibc
 * {@code unsigned long int}), width 8 on both pinned LP64 profiles,
 * so offsets are 0/8 with size 16 and no padding. The host libc
 * owns every read/write of the span; Java never interprets the
 * fields ({@code RLIM_INFINITY} bits ride verbatim) and never
 * translates the {@code resource} CInt (the kernel judges it:
 * EINVAL for an unknown resource, exactly like C).
 *
 * <p>Binding is lazy and per symbol through
 * {@link PosixLibcLookup#candidates()} (explicit {@code libraryLookup}
 * against the frozen candidates only, never {@code defaultLookup})
 * with FFM {@code captureCallState("errno")}, on the pinned LP64
 * Darwin/Linux profiles only; an unbound symbol refuses loudly at
 * its own leg. A -1 result publishes the captured errno to
 * {@link DeviceErrno} (EINVAL placeholder when the capture is
 * empty, EINTR on a Java interrupt with the flag restored) and
 * answers -1, exactly as the pinned {@code throwErrnoIfMinus1_}
 * wrappers observe; success (0) preserves the errno cell. Bad spans
 * (null/non-native/closed/short/lifted; read-only where the kernel
 * writes) refuse loudly BEFORE any downcall and before any
 * mutation, with no C-NULL punning: the pinned callers always pass
 * a writable {@code allocaBytes} span.
 */
public final class PosixLimitOps {
  private PosixLimitOps() {}

  /** One pinned host profile's {@code struct rlimit} layout (bytes). */
  static final class Layout {
    final String name;
    final long rlimSize;
    final long curOffset;
    final long maxOffset;

    Layout(String name, long rlimSize, long curOffset, long maxOffset) {
      this.name = name;
      this.rlimSize = rlimSize;
      this.curOffset = curOffset;
      this.maxOffset = maxOffset;
    }
  }

  private static final Layout DARWIN64 = new Layout("darwin64", 16L, 0L, 8L);
  private static final Layout LINUX64 = new Layout("linux64", 16L, 0L, 8L);

  /** The pinned layout for this JVM; refuses loudly elsewhere. */
  static Layout layout() {
    return layoutFor(
        System.getProperty("os.name", ""), System.getProperty("os.arch", ""));
  }

  /**
   * The pinned layout for an explicit {@code os.name}/{@code os.arch}
   * probe (hermetic seam for checks). LP64 Darwin/Linux only.
   */
  static Layout layoutFor(String os, String arch) {
    if (os == null || arch == null) {
      throw new IllegalStateException(
          "REFUSED: PosixLimitOps has no pinned rlimit layout for null os/arch");
    }
    String lower = os.toLowerCase(java.util.Locale.ROOT);
    boolean lp64 = arch.equals("aarch64") || arch.equals("arm64")
        || arch.equals("x86_64") || arch.equals("amd64");
    if ((lower.contains("mac") || lower.contains("darwin")) && lp64) {
      return DARWIN64;
    }
    if (lower.contains("linux") && lp64) {
      return LINUX64;
    }
    throw new IllegalStateException(
        "REFUSED: PosixLimitOps has no pinned rlimit layout for os.name="
            + os + " os.arch=" + arch);
  }

  @SuppressWarnings("restricted")
  private static final java.lang.foreign.StructLayout CAPTURE_LAYOUT =
      java.lang.foreign.Linker.Option.captureStateLayout();

  private static volatile java.lang.invoke.MethodHandle getrlimitHandle;
  private static volatile java.lang.invoke.MethodHandle setrlimitHandle;

  @SuppressWarnings("restricted")
  private static java.lang.invoke.MethodHandle getrlimitOp() {
    java.lang.invoke.MethodHandle h = getrlimitHandle;
    if (h == null) {
      synchronized (PosixLimitOps.class) {
        h = getrlimitHandle;
        if (h == null) {
          h = bind("getrlimit");
          getrlimitHandle = h;
        }
      }
    }
    if (h == null) {
      throw new IllegalStateException(
          "REFUSED: PosixLimitOps.getrlimit has no libc getrlimit binding on this JVM");
    }
    return h;
  }

  @SuppressWarnings("restricted")
  private static java.lang.invoke.MethodHandle setrlimitOp() {
    java.lang.invoke.MethodHandle h = setrlimitHandle;
    if (h == null) {
      synchronized (PosixLimitOps.class) {
        h = setrlimitHandle;
        if (h == null) {
          h = bind("setrlimit");
          setrlimitHandle = h;
        }
      }
    }
    if (h == null) {
      throw new IllegalStateException(
          "REFUSED: PosixLimitOps.setrlimit has no libc setrlimit binding on this JVM");
    }
    return h;
  }

  /** First allowlisted candidate providing {@code symbol} wins; null when unbound. */
  @SuppressWarnings("restricted")
  private static java.lang.invoke.MethodHandle bind(String symbol) {
    PosixFdOps.requireNativeProfile();
    java.lang.foreign.FunctionDescriptor desc =
        java.lang.foreign.FunctionDescriptor.of(
            java.lang.foreign.ValueLayout.JAVA_INT,
            java.lang.foreign.ValueLayout.JAVA_INT,
            java.lang.foreign.ValueLayout.ADDRESS);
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

  private static int downcall(
      java.lang.invoke.MethodHandle handle, String op, int resource,
      java.lang.foreign.MemorySegment slice) {
    try (var arena = java.lang.foreign.Arena.ofConfined()) {
      @SuppressWarnings("restricted")
      java.lang.foreign.MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      int rc = (int) handle.invokeExact(state, resource, slice);
      if (rc == -1) {
        int captured = state.get(java.lang.foreign.ValueLayout.JAVA_INT, 0L);
        DeviceErrno.set(captured != 0 ? captured : DeviceErrno.EINVAL);
        return -1;
      }
      return rc;
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return -1;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable e) {
      throw new IllegalStateException(
          "REFUSED: PosixLimitOps." + op + " downcall failed: " + e, e);
    }
  }

  /**
   * {@code int getrlimit(int resource, struct rlimit *rlim)}: the host
   * libc writes the current soft/hard limits ({@code rlim_cur} at
   * offset 0, {@code rlim_max} at offset 8, 16 bytes total on both
   * pinned LP64 profiles; see the Note) into the caller's writable
   * native span and returns 0. Returns 0 on success (errno cell
   * preserved); on a kernel -1 publishes the captured errno (EINVAL
   * when empty; an unknown {@code resource} is the kernel's EINVAL)
   * and answers -1. A null/non-native/closed/read-only/short/lifted
   * span refuses loudly before any downcall.
   */
  public static int getrlimit(int resource, Addr rlim) {
    Layout layout = layout();
    var slice = spanSlice(rlim, layout, "getrlimit", true);
    return downcall(getrlimitOp(), "getrlimit", resource, slice);
  }

  /**
   * {@code int setrlimit(int resource, const struct rlimit *rlim)}:
   * reads the soft/hard pair from the caller's native span (16 bytes;
   * see the Note) and asks the kernel to install it. Returns 0 on
   * success (errno cell preserved); on a kernel -1 publishes the
   * captured errno (EINVAL when empty) and answers -1. The span is
   * only read, so a read-only native span is admitted; a
   * null/non-native/closed/short/lifted span refuses loudly before
   * any downcall.
   */
  public static int setrlimit(int resource, Addr rlim) {
    Layout layout = layout();
    var slice = spanSlice(rlim, layout, "setrlimit", false);
    return downcall(setrlimitOp(), "setrlimit", resource, slice);
  }

  /** Bounded native span slice; see the refusal contracts above. */
  @SuppressWarnings("restricted")
  private static java.lang.foreign.MemorySegment spanSlice(
      Addr out, Layout layout, String op, boolean writable) {
    if (out == null) {
      throw new IllegalStateException("REFUSED: " + op + " with null Addr");
    }
    if (out.profile() != Addr.Profile.NATIVE) {
      throw new IllegalStateException(
          "REFUSED: " + op + " needs a native Addr, have " + out.profile());
    }
    if (!(out.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw new IllegalStateException("REFUSED: " + op + " owner closed or missing");
    }
    long base = out.token;
    long len = layout.rlimSize;
    long size = seg.byteSize();
    if (base < 0 || base > size || len > size - base) {
      throw new IllegalStateException(
          "REFUSED: " + op + " rlimit span over [" + base + ",+" + len
              + ") outside 0.." + size + " (" + layout.name + ")");
    }
    if (writable && seg.segment().isReadOnly()) {
      throw new IllegalStateException(
          "REFUSED: " + op + " rlimit target is read-only; refusing output span ["
              + base + ",+" + len + ")");
    }
    out.refuseIfLiftedIntersect(op + " rlimit", base, len);
    return seg.segment().asSlice(base, len);
  }
}
