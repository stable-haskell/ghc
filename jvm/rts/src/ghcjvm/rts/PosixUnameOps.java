// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Real libc {@code uname} leg for pinned unix-2.8.8.0
 * {@code System.Posix.Unistd.getSystemID} (slot uname56): the host
 * libc writes its native {@code struct utsname} into the caller's
 * native span (this class never writes it in Java) and returns the
 * C {@code int} status verbatim.
 *
 * <p>Binding is lazy through {@link PosixLibcLookup#candidates()}
 * with FFM {@code captureCallState("errno")}. A -1 result publishes
 * the captured errno to {@link DeviceErrno} (EINVAL placeholder when
 * the capture is empty, EINTR on Java interrupt) and returns -1,
 * so the pinned {@code throwErrnoIfMinus1_ "getSystemID"} readback
 * sees the real errno; success preserves the errno cell exactly
 * (C leaves errno unspecified on success). Bad output spans (null,
 * non-native, closed owner, short or out-of-segment span, read-only
 * target, lifted intersection) refuse loudly BEFORE any downcall
 * and before any mutation, with no C-NULL punning: the pinned
 * caller always passes an {@code allocaBytes} span.
 */
public final class PosixUnameOps {
  private PosixUnameOps() {}

  // ---- uname FFM leg ----
  //
  // Note [Unix Uname Utsname FFM]
  // ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  // Pinned unix-2.8.8.0 System/Posix/Unistd.hsc declares
  //   foreign import ccall unsafe "uname"
  //      c_uname :: Ptr CUtsname -> IO CInt
  // and getSystemID calls it only into
  //   allocaBytes (#const sizeof(struct utsname)) $ \p_sid -> do
  //     throwErrnoIfMinus1_ "getSystemID" (c_uname p_sid)
  //     sysN <- peekCString ((#ptr struct utsname, sysname) p_sid)
  //     ... nodename/release/version/machine at the host offsets ...
  // Pinned JSTG (System.Posix.Unistd.getSystemID1_sat) confirms the
  // exact shape: MOp (MForeignStatic "ccall" "unsafe" "uname" True)
  // [p_sid, void#] result reps [int32], p_sid the allocaBytes addr.
  //
  // struct utsname layouts are pinned per LP64 profile from the
  // host headers, never probed or guessed:
  //   Darwin (sys/utsname.h): _SYS_NAMELEN=256, five char fields
  //     sysname/nodename/release/version/machine => 5*256 = 1280.
  //   Linux (glibc bits/utsname.h + sys/utsname.h):
  //     _UTSNAME_LENGTH=65 for sysname/nodename/release/version/
  //     machine plus the glibc-only domainname field => 6*65 = 390
  //     (the __domainname spelling without __USE_GNU is same-size).
  // Java enforces only the span length; the host libc owns every
  // field offset and writes its own native layout into the slice.
  // Field offsets are therefore never computed here: deriving them
  // in Java from a foreign header would silently corrupt the
  // pinned peekCString reads on the wrong profile.
  //
  // Binding is lazy through PosixLibcLookup.candidates()
  // (explicit libraryLookup against the frozen allowlisted
  // candidates only; never defaultLookup), with FFM
  // captureCallState("errno") exactly like PosixTimesOps. uname
  // reads kernel identity only: no filesystem, network, or ambient
  // authority beyond the allowlisted libc symbol itself.

  /** One pinned host profile's struct utsname size (bytes). */
  static final class Layout {
    final String name;
    final long utsnameSize;
    final long fieldSize;

    Layout(String name, long utsnameSize, long fieldSize) {
      this.name = name;
      this.utsnameSize = utsnameSize;
      this.fieldSize = fieldSize;
    }
  }

  private static final Layout DARWIN64 = new Layout("darwin64", 1280L, 256L);
  private static final Layout LINUX64 = new Layout("linux64", 390L, 65L);

  /** The pinned layout for this JVM; refuses loudly elsewhere. */
  static Layout layout() {
    return layoutFor(
        System.getProperty("os.name", ""), System.getProperty("os.arch", ""));
  }

  /**
   * The pinned layout for an explicit {@code os.name}/{@code os.arch}
   * probe (hermetic seam for checks; OS detection mirrors
   * {@link PosixTimesOps#layoutFor}). LP64 Darwin/Linux only.
   */
  static Layout layoutFor(String os, String arch) {
    if (os == null || arch == null) {
      throw new IllegalStateException(
          "REFUSED: PosixUnameOps has no pinned utsname layout for null os/arch");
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
        "REFUSED: PosixUnameOps has no pinned utsname layout for os.name="
            + os + " os.arch=" + arch);
  }

  @SuppressWarnings("restricted")
  private static final java.lang.foreign.StructLayout CAPTURE_LAYOUT =
      java.lang.foreign.Linker.Option.captureStateLayout();

  private static volatile java.lang.invoke.MethodHandle unameHandle;

  @SuppressWarnings("restricted")
  private static java.lang.invoke.MethodHandle unameOp() {
    java.lang.invoke.MethodHandle h = unameHandle;
    if (h == null) {
      synchronized (PosixUnameOps.class) {
        h = unameHandle;
        if (h == null) {
          h = bind("uname",
              java.lang.foreign.FunctionDescriptor.of(
                  java.lang.foreign.ValueLayout.JAVA_INT,
                  java.lang.foreign.ValueLayout.ADDRESS));
          unameHandle = h;
        }
      }
    }
    if (h == null) {
      throw new IllegalStateException(
          "REFUSED: PosixUnameOps.uname has no libc uname binding on this JVM");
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

  private static int downcall(
      java.lang.invoke.MethodHandle handle, String op,
      java.lang.foreign.MemorySegment slice) {
    try (var arena = java.lang.foreign.Arena.ofConfined()) {
      @SuppressWarnings("restricted")
      java.lang.foreign.MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      int rc = (int) handle.invokeExact(state, slice);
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
    } catch (Throwable e) {
      // Wrap every downcall failure (incl. FFM IllegalStateException from a
      // racing closed segment) as REFUSED; never leak a bare FFM refusal.
      throw new IllegalStateException(
          "REFUSED: PosixUnameOps." + op + " downcall failed: " + e, e);
    }
  }

  /**
   * {@code uname(buf)}: the host libc writes its native
   * {@code struct utsname} (1280 bytes on Darwin64, 390 on Linux64;
   * see the Note) directly into the caller's native slice and
   * returns the C status verbatim (0 on success, errno preserved;
   * -1 on failure with the captured errno published to
   * {@link DeviceErrno}). The pinned caller always passes an
   * {@code allocaBytes} span, so a null/non-native/closed/
   * read-only/short/lifted output refuses loudly before any
   * downcall (no C-NULL punning; libc would fault on NULL).
   */
  @SuppressWarnings("restricted")
  public static int uname(Addr buf) {
    Layout layout = layout();
    var slice = writableSpanSlice(buf, layout, layout.utsnameSize, "uname", "utsname");
    return downcall(unameOp(), "uname", slice);
  }

  /** Bounded writable span slice; see the refusal contract above. */
  @SuppressWarnings("restricted")
  private static java.lang.foreign.MemorySegment writableSpanSlice(
      Addr out, Layout layout, long len, String op, String what) {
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
    long size = seg.byteSize();
    if (base < 0 || len < 0 || base > size || len > size - base) {
      throw new IllegalStateException(
          "REFUSED: " + op + " " + what + " span over [" + base + ",+" + len
              + ") outside 0.." + size + " (" + layout.name + ")");
    }
    if (seg.segment().isReadOnly()) {
      throw new IllegalStateException(
          "REFUSED: " + op + " " + what + " target is read-only; refusing output span ["
              + base + ",+" + len + ")");
    }
    out.refuseIfLiftedIntersect(op + " " + what, base, len);
    return seg.segment().asSlice(base, len);
  }
}
