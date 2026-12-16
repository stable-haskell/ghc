// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Exact FFM legs for the two pinned runtime-configuration foreign ops
 * {@code pathconf} and {@code fpathconf} (both {@code ccall unsafe
 * static} in unix-2.8.8.0 {@code System.Posix.Files} /
 * {@code System.Posix.Files.Common}, slot conf57).
 *
 * <p>Note [Posix Path Config Ops Narrow Family]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * The pinned Haskell shapes are {@code CString -> CInt -> IO CLong}
 * for {@code pathconf} (pinned JSTG argument reps {@code addr} for
 * the {@code CString} and {@code int32} for the {@code CInt} {@code
 * _PC_*} name, result rep {@code int64}; the sole pinned caller is
 * {@code getPathVar}, wrapped in {@code throwErrnoPathIfMinus1}) and
 * {@code CInt -> CInt -> IO CLong} for {@code fpathconf} (pinned JSTG
 * argument reps {@code int32}, {@code int32}, result rep {@code
 * int64}; the sole pinned caller is {@code getFdPathVar}, wrapped in
 * {@code throwErrnoIfMinus1}). Both {@code CInt} arguments ride
 * verbatim: the kernel judges any int32 {@code _PC_*} name and any
 * fd; this class invents no {@code _PC_*} constant and resolves no
 * arbitrary symbol. Every downcall is bound through {@link
 * PosixLibcLookup#candidates()} (explicit {@code libraryLookup}
 * against the frozen candidates only, never {@code defaultLookup})
 * with the errno capture state leading each call, on the pinned LP64
 * Darwin/Linux profiles only. Binding is lazy and per symbol; an
 * unbound symbol refuses loudly at its own leg.
 *
 * <p>The {@code -1} distinction is exactly the C one the pinned
 * {@code throwErrno*IfMinus1} callers consume: a {@code -1L} result
 * publishes the captured errno to {@link DeviceErrno} verbatim
 * (EINTR on a Java interrupt, flag restored) and rides back as
 * {@code -1L}; any other result (every limit value is {@code >= 0})
 * rides back verbatim with the errno cell preserved, exactly like
 * C, so a success never masquerades as an error and an error is
 * never read as a limit value. The indeterminate case (POSIX:
 * {@code -1} with errno still 0 after the caller clears it) is
 * preserved as such: {@link #zeroThreadErrno} writes 0 through
 * libc's errno location ({@code __error} on Darwin,
 * {@code __errno_location} on Linux) before each downcall because
 * the FFM capture copies the <em>calling thread's</em> errno after
 * the call, so without clearing a stale errno could turn an
 * indeterminate {@code -1} into a fabricated EINVAL (the previous
 * empty-capture EINVAL placeholder did exactly that). No setters
 * exist in this class, and no raw pointer crosses the seam beyond
 * the bounded slice below.
 *
 * <p>The path argument rides the bounded native-memory discipline of
 * {@code PosixFdOps.pathSlice} (replicated here so this family owns
 * its refusal labels): null, non-NATIVE, closed-owner, offset-outside
 * -segment, unterminated-within-segment, and lifted-cell-intersecting
 * paths refuse loudly BEFORE any downcall, with the target bytes and
 * the errno cell untouched. The NUL scan is bounded by the owning
 * segment's remaining span and never reads past it; the slice handed
 * to libc is exactly {@code [offset, offset+len+1)} including the
 * terminator. This class deliberately does not delegate to {@link
 * PosixFdOps}: the family is owned narrowly here so the production
 * foreign table names one owner per pinned label.
 */
public final class PosixPathConfigOps {
  private PosixPathConfigOps() {}

  /** The pinned profile names returned by {@link #profileFor}. */
  static final String DARWIN64 = "darwin64";
  static final String LINUX64 = "linux64";

  /**
   * The pinned LP64 profile for an explicit {@code os.name} /
   * {@code os.arch} probe: {@code darwin64} on Darwin, {@code
   * linux64} on Linux, refusal elsewhere (including null probes and
   * non-LP64 arches). Package seam for hermetic checks.
   */
  static String profileFor(String os, String arch) {
    if (os == null || arch == null) {
      throw new IllegalStateException(
          "REFUSED: PosixPathConfigOps has no pinned profile for null os/arch");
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
        "REFUSED: PosixPathConfigOps has no pinned LP64 profile for os.name="
            + os + " os.arch=" + arch);
  }

  /** The pinned profile for this JVM; refuses loudly elsewhere. */
  static String profile() {
    return profileFor(
        System.getProperty("os.name", ""), System.getProperty("os.arch", ""));
  }

  /** Captured-state layout ({@code struct{int errno}}); the state segment leads each call. */
  @SuppressWarnings("restricted")
  private static final java.lang.foreign.StructLayout CAPTURE_LAYOUT =
      java.lang.foreign.Linker.Option.captureStateLayout();

  private static final int ID_PATHCONF = 0;
  private static final int ID_FPATHCONF = 1;

  /** First candidate providing each family symbol wins; handles built once, lazily. */
  private static volatile java.lang.invoke.MethodHandle[] configHandles;

  @SuppressWarnings("restricted")
  private static java.lang.invoke.MethodHandle[] configHandles() {
    java.lang.invoke.MethodHandle[] h = configHandles;
    if (h != null) {
      return h;
    }
    synchronized (PosixPathConfigOps.class) {
      h = configHandles;
      if (h != null) {
        return h;
      }
      profile();
      PosixFdOps.requireNativeProfile();
      String[] logical = {"pathconf", "fpathconf"};
      java.lang.foreign.FunctionDescriptor[] descs = {
        java.lang.foreign.FunctionDescriptor.of(
            java.lang.foreign.ValueLayout.JAVA_LONG,
            java.lang.foreign.ValueLayout.ADDRESS,
            java.lang.foreign.ValueLayout.JAVA_INT),
        java.lang.foreign.FunctionDescriptor.of(
            java.lang.foreign.ValueLayout.JAVA_LONG,
            java.lang.foreign.ValueLayout.JAVA_INT,
            java.lang.foreign.ValueLayout.JAVA_INT),
      };
      java.lang.foreign.Linker.Option capture =
          java.lang.foreign.Linker.Option.captureCallState("errno");
      h = new java.lang.invoke.MethodHandle[logical.length];
      for (int i = 0; i < logical.length; i++) {
        for (String candidate : PosixLibcLookup.candidates()) {
          java.lang.foreign.SymbolLookup lookup;
          try {
            lookup = java.lang.foreign.SymbolLookup.libraryLookup(
                candidate, java.lang.foreign.Arena.global());
          } catch (RuntimeException e) {
            continue;
          }
          var found = lookup.find(logical[i]);
          if (found.isPresent()) {
            try {
              h[i] = java.lang.foreign.Linker.nativeLinker().downcallHandle(
                  found.get(), descs[i], capture);
            } catch (RuntimeException e) {
              h[i] = null;
            }
            break;
          }
        }
      }
      configHandles = h;
      return h;
    }
  }

  /** Errno-location handle ({@code __error} / {@code __errno_location}); null until bound. */
  private static volatile java.lang.invoke.MethodHandle errnoLocationHandle;
  private static volatile boolean errnoLocationTried;

  @SuppressWarnings("restricted")
  private static java.lang.invoke.MethodHandle errnoLocationOp(String facade) {
    java.lang.invoke.MethodHandle h = errnoLocationHandle;
    if (h == null && !errnoLocationTried) {
      synchronized (PosixPathConfigOps.class) {
        if (!errnoLocationTried) {
          h = bindErrnoLocation();
          errnoLocationHandle = h;
          errnoLocationTried = true;
        }
      }
      h = errnoLocationHandle;
    }
    if (h == null) {
      throw new IllegalStateException(
          "REFUSED: PosixPathConfigOps." + facade + " has no errno-location binding"
              + " (__error/__errno_location) to clear thread errno before the ambiguous -1 call");
    }
    return h;
  }

  /** First allowlisted candidate providing an errno-location symbol wins; null when unbound. */
  @SuppressWarnings("restricted")
  private static java.lang.invoke.MethodHandle bindErrnoLocation() {
    java.lang.foreign.FunctionDescriptor desc =
        java.lang.foreign.FunctionDescriptor.of(java.lang.foreign.ValueLayout.ADDRESS);
    for (String candidate : PosixLibcLookup.candidates()) {
      java.lang.foreign.SymbolLookup lookup;
      try {
        lookup = java.lang.foreign.SymbolLookup.libraryLookup(
            candidate, java.lang.foreign.Arena.global());
      } catch (RuntimeException e) {
        continue;
      }
      for (String symbol : new String[] {"__error", "__errno_location"}) {
        var found = lookup.find(symbol);
        if (found.isPresent()) {
          try {
            return java.lang.foreign.Linker.nativeLinker().downcallHandle(found.get(), desc);
          } catch (RuntimeException e) {
            return null;
          }
        }
      }
    }
    return null;
  }

  /**
   * The C idiom {@code errno = 0;} for the calling thread (see the
   * class Note). Package seam for checks.
   */
  @SuppressWarnings("restricted")
  static void zeroThreadErrno(String facade) {
    java.lang.invoke.MethodHandle h = errnoLocationOp(facade);
    try {
      java.lang.foreign.MemorySegment p =
          ((java.lang.foreign.MemorySegment) h.invokeExact()).reinterpret(4L);
      p.set(java.lang.foreign.ValueLayout.JAVA_INT, 0L, 0);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      throw new IllegalStateException(
          "REFUSED: PosixPathConfigOps." + facade + " interrupted clearing thread errno", e);
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable e) {
      throw new IllegalStateException(
          "REFUSED: PosixPathConfigOps." + facade + " thread errno clear failed: " + e, e);
    }
  }

  private static java.lang.invoke.MethodHandle configOp(int index, String facade) {
    java.lang.invoke.MethodHandle h = configHandles()[index];
    if (h == null) {
      throw new IllegalStateException(
          "REFUSED: PosixPathConfigOps." + facade + " has no libc " + facade
              + " binding on this JVM");
    }
    return h;
  }

  /** True when every family symbol is bound on this JVM. */
  public static boolean allBound() {
    java.lang.invoke.MethodHandle[] h = configHandles();
    for (java.lang.invoke.MethodHandle handle : h) {
      if (handle == null) {
        return false;
      }
    }
    return true;
  }

  /**
   * Bounded NUL-terminated path slice over a NATIVE {@link Addr}: the
   * scan stops at the first NUL inside the owner's remaining span and
   * refuses (loudly, before any downcall) a null/non-NATIVE/closed
   * address, an offset outside the segment, a span with no NUL, or a
   * span intersecting a registered lifted cell. Input direction
   * only: a read-only native target is admissible, exactly like the
   * {@code stat} path lane.
   */
  @SuppressWarnings("restricted")
  private static java.lang.foreign.MemorySegment pathSlice(Addr path, String what) {
    if (path == null) {
      throw new IllegalStateException(
          "REFUSED: PosixPathConfigOps." + what + " with null Addr");
    }
    if (path.profile() != Addr.Profile.NATIVE) {
      throw new IllegalStateException(
          "REFUSED: PosixPathConfigOps." + what + " address is not a NATIVE Addr");
    }
    if (!(path.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw new IllegalStateException(
          "REFUSED: PosixPathConfigOps." + what + " native Addr owner closed or missing");
    }
    long offset = path.token;
    long size = seg.byteSize();
    if (offset < 0L || Long.compareUnsigned(offset, size) > 0) {
      throw new IllegalStateException(
          "REFUSED: PosixPathConfigOps." + what + " span +" + offset
              + " over segment of " + size);
    }
    java.lang.foreign.MemorySegment mem = seg.segment();
    long remaining = size - offset;
    long len = -1L;
    for (long i = 0L; i < remaining; i++) {
      if (mem.get(java.lang.foreign.ValueLayout.JAVA_BYTE, offset + i) == 0) {
        len = i;
        break;
      }
    }
    if (len < 0L) {
      throw new IllegalStateException(
          "REFUSED: PosixPathConfigOps." + what + " path has no NUL in "
              + remaining + " bytes");
    }
    path.refuseIfLiftedIntersect("PosixPathConfigOps " + what, offset, len + 1);
    return mem.asSlice(offset, len + 1);
  }

  /**
   * The {@code -1} errno distinction shared by both legs (see the
   * Note): publish the captured errno verbatim, including 0 for
   * the indeterminate case (the thread errno was cleared before
   * the call, so a captured 0 means the kernel set no errno).
   */
  private static long checkedResult(long rc, java.lang.foreign.MemorySegment state) {
    if (rc == -1L) {
      int captured = state.get(java.lang.foreign.ValueLayout.JAVA_INT, 0L);
      DeviceErrno.set(captured);
      return -1L;
    }
    return rc;
  }

  /**
   * {@code long pathconf(const char* path, int name)}: the bounded
   * NUL-terminated path slice and the {@code _PC_*} {@code name} ride
   * verbatim (any int32 value is the kernel's to judge). Success
   * rides back verbatim with the errno cell preserved; {@code -1}
   * publishes the captured errno verbatim (0 = indeterminate; EINTR
   * on a Java interrupt, flag restored) and rides back as {@code -1},
   * exactly how C callers disambiguate pathconf errors.
   */
  @SuppressWarnings("restricted")
  public static long pathconf(Addr path, int name) {
    java.lang.foreign.MemorySegment cPath = pathSlice(path, "pathconf");
    zeroThreadErrno("pathconf");
    try (var arena = java.lang.foreign.Arena.ofConfined()) {
      java.lang.foreign.MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      long rc = (long) configOp(ID_PATHCONF, "pathconf").invokeExact(state, cPath, name);
      return checkedResult(rc, state);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return -1L;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable e) {
      throw new IllegalStateException(
          "REFUSED: PosixPathConfigOps.pathconf downcall failed: " + e, e);
    }
  }

  /**
   * {@code long fpathconf(int fd, int name)}: both int32 arguments
   * ride verbatim (any fd and any {@code _PC_*} name are the kernel's
   * to judge). Success rides back verbatim with the errno cell
   * preserved; {@code -1} publishes the captured errno verbatim
   * (0 = indeterminate; EINTR on a Java interrupt, flag restored)
   * and rides back as {@code -1}, exactly how C callers disambiguate
   * fpathconf errors.
   */
  @SuppressWarnings("restricted")
  public static long fpathconf(int fd, int name) {
    zeroThreadErrno("fpathconf");
    try (var arena = java.lang.foreign.Arena.ofConfined()) {
      java.lang.foreign.MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      long rc = (long) configOp(ID_FPATHCONF, "fpathconf").invokeExact(state, fd, name);
      return checkedResult(rc, state);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return -1L;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable e) {
      throw new IllegalStateException(
          "REFUSED: PosixPathConfigOps.fpathconf downcall failed: " + e, e);
    }
  }
}
