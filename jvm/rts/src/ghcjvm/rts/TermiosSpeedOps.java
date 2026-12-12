// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Exact FFM legs for the four pinned unsafe POSIX termios speed ops
 * {@code cfgetispeed}, {@code cfgetospeed}, {@code cfsetispeed} and
 * {@code cfsetospeed} (unix-2.8.8.0 {@code System.Posix.Terminal.Common},
 * {@code capi unsafe "termios.h cf*"}, operating on the caller-provided
 * {@code struct termios} buffer only).
 *
 * <p>Note [Termios Speed Ops FFM]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * The pinned Haskell shapes are {@code Ptr CTermios -> IO CSpeed} for
 * the getters (JSTG result rep {@code word64}) and {@code Ptr CTermios
 * -> CSpeed -> IO CInt} for the setters (JSTG result rep {@code
 * int32}, speed argument rep {@code word64}). {@code speed_t} is
 * {@code unsigned long} on Darwin (LP64: 8 bytes, SDK sys/termios.h)
 * and {@code unsigned int} on Linux glibc (4 bytes); the facade
 * always carries the speed as a Java {@code long} (the pinned JSTG
 * {@code word64} lane) and each downcall descriptor uses the host
 * profile's exact {@code speed_t} width, zero-extending on Linux
 * reads and converting like the C assignment on Linux writes. The
 * speed value itself rides verbatim: valid-rate judgment (EINVAL for
 * an unknown rate on the setters) is libc's, exactly as in C, and no
 * rate constant is interpreted in Java.
 *
 * <p>Buffers cross as bounded native slices of the pinned termios
 * span (Darwin 72 bytes, Linux 60 bytes; the {@link PosixTermOps}
 * layout pins) of the caller's live owner, validated before any
 * access or downcall: a Java {@code null}, a non-native Addr, a
 * closed or missing owner, or a span outside the owner refuses
 * loudly with no C-NULL punning and no partial effect. The getters
 * take the buffer as C {@code const struct termios *} (a read-only
 * owner is legal); the setters mutate it, so their whole span must
 * additionally be writable. Lifted-cell intersection refuses in
 * both directions (lifted bytes are non-authoritative as termios
 * input or output). Errno discipline follows {@link PosixTermOps}
 * and {@link TimeClockOps}: setters publish the captured errno
 * (EINVAL when empty, EINTR on Java interrupt) exactly on a -1
 * return and preserve the {@link DeviceErrno} cell on success;
 * getters have no failure return in C ({@code (speed_t)0} is the
 * legitimate B0 hangup rate, never an error sentinel), so the cell
 * is preserved and an interrupted downcall refuses loudly instead.
 * Binding is lazy and per symbol through
 * {@link PosixLibcLookup#candidates()} with FFM {@code
 * captureCallState("errno")}; the OS/arch gate is the pinned LP64
 * Darwin/Linux profile selection below and refuses elsewhere.
 */
public final class TermiosSpeedOps {
  private TermiosSpeedOps() {}

  /** One pinned host profile (termios span and speed_t width, bytes). */
  static final class Layout {
    final String name;
    final long termiosSize;
    final long speedWidth;

    Layout(String name, long termiosSize, long speedWidth) {
      this.name = name;
      this.termiosSize = termiosSize;
      this.speedWidth = speedWidth;
    }
  }

  private static final Layout DARWIN64 = new Layout("darwin64", 72L, 8L);
  private static final Layout LINUX64 = new Layout("linux64", 60L, 4L);

  /** The pinned layout for this JVM; refuses loudly elsewhere. */
  static Layout layout() {
    return layoutFor(
        System.getProperty("os.name", ""), System.getProperty("os.arch", ""));
  }

  /**
   * The pinned layout for an explicit {@code os.name}/{@code os.arch}
   * probe (hermetic seam for checks; OS detection mirrors
   * {@link TimeClockOps#layoutFor}). LP64 Darwin/Linux only.
   */
  static Layout layoutFor(String os, String arch) {
    if (os == null || arch == null) {
      throw new IllegalStateException(
          "REFUSED: TermiosSpeedOps has no pinned termios layout for null os/arch");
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
        "REFUSED: TermiosSpeedOps has no pinned termios layout for os.name="
            + os + " os.arch=" + arch);
  }

  /** Pinned {@code sizeof(struct termios)} for this JVM (72 Darwin, 60 Linux). */
  static int termiosSize() {
    return (int) layout().termiosSize;
  }

  /** Captured-state layout ({@code struct{int errno}}); the state segment leads each call. */
  @SuppressWarnings("restricted")
  private static final java.lang.foreign.StructLayout CAPTURE_LAYOUT =
      java.lang.foreign.Linker.Option.captureStateLayout();

  private static final int ID_GETISPEED = 0;
  private static final int ID_GETOSPEED = 1;
  private static final int ID_SETISPEED = 2;
  private static final int ID_SETOSPEED = 3;

  /** First candidate providing each family symbol wins; handles built once, lazily. */
  private static volatile java.lang.invoke.MethodHandle[] speedHandles;

  @SuppressWarnings("restricted")
  private static java.lang.invoke.MethodHandle[] speedHandles() {
    java.lang.invoke.MethodHandle[] h = speedHandles;
    if (h != null) {
      return h;
    }
    synchronized (TermiosSpeedOps.class) {
      h = speedHandles;
      if (h != null) {
        return h;
      }
      Layout layout = layout();
      PosixFdOps.requireNativeAccess();
      String[] logical = {"cfgetispeed", "cfgetospeed", "cfsetispeed", "cfsetospeed"};
      java.lang.foreign.FunctionDescriptor getDesc =
          layout.speedWidth == 8L
              ? java.lang.foreign.FunctionDescriptor.of(
                  java.lang.foreign.ValueLayout.JAVA_LONG,
                  java.lang.foreign.ValueLayout.ADDRESS)
              : java.lang.foreign.FunctionDescriptor.of(
                  java.lang.foreign.ValueLayout.JAVA_INT,
                  java.lang.foreign.ValueLayout.ADDRESS);
      java.lang.foreign.FunctionDescriptor setDesc =
          layout.speedWidth == 8L
              ? java.lang.foreign.FunctionDescriptor.of(
                  java.lang.foreign.ValueLayout.JAVA_INT,
                  java.lang.foreign.ValueLayout.ADDRESS,
                  java.lang.foreign.ValueLayout.JAVA_LONG)
              : java.lang.foreign.FunctionDescriptor.of(
                  java.lang.foreign.ValueLayout.JAVA_INT,
                  java.lang.foreign.ValueLayout.ADDRESS,
                  java.lang.foreign.ValueLayout.JAVA_INT);
      java.lang.foreign.FunctionDescriptor[] descs = {getDesc, getDesc, setDesc, setDesc};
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
      speedHandles = h;
      return h;
    }
  }

  private static java.lang.invoke.MethodHandle speedOp(int index, String facade) {
    java.lang.invoke.MethodHandle h = speedHandles()[index];
    if (h == null) {
      throw new IllegalStateException(
          "REFUSED: TermiosSpeedOps." + facade + " has no libc " + facade
              + " binding on this JVM");
    }
    return h;
  }

  /** True when every family symbol is bound on this JVM. */
  public static boolean allBound() {
    java.lang.invoke.MethodHandle[] h = speedHandles();
    for (java.lang.invoke.MethodHandle handle : h) {
      if (handle == null) {
        return false;
      }
    }
    return true;
  }

  /**
   * {@code speed_t cfgetispeed(const struct termios *termios_p)}: the
   * input rate encoded in the caller's pinned termios span, widened
   * to the {@code word64} lane. A read-only owner is legal (const
   * input); the errno cell is preserved (no failure return in C).
   */
  public static long cfgetispeed(Addr termios) {
    return invokeGet(ID_GETISPEED, "cfgetispeed", termios);
  }

  /** {@code speed_t cfgetospeed(const struct termios *termios_p)}: output-rate twin of {@link #cfgetispeed}. */
  public static long cfgetospeed(Addr termios) {
    return invokeGet(ID_GETOSPEED, "cfgetospeed", termios);
  }

  /**
   * {@code int cfsetispeed(struct termios *termios_p, speed_t speed)}:
   * encodes {@code speed} (forwarded verbatim; libc judges unknown
   * rates) into the input-rate field of the caller's writable pinned
   * termios span. Returns 0 on success (errno cell preserved); on a
   * -1 return publishes the captured errno (EINVAL when the capture
   * is empty; EINTR on a Java interrupt) and returns -1, like C.
   */
  public static int cfsetispeed(Addr termios, long speed) {
    return invokeSet(ID_SETISPEED, "cfsetispeed", termios, speed);
  }

  /** {@code int cfsetospeed(struct termios *termios_p, speed_t speed)}: output-rate twin of {@link #cfsetispeed}. */
  public static int cfsetospeed(Addr termios, long speed) {
    return invokeSet(ID_SETOSPEED, "cfsetospeed", termios, speed);
  }

  private static long invokeGet(int index, String facade, Addr termios) {
    Layout layout = layout();
    // Validate the span before resolving the binding or downcalling.
    var slice = termiosSlice(termios, layout, facade, false);
    java.lang.invoke.MethodHandle h = speedOp(index, facade);
    try (var arena = java.lang.foreign.Arena.ofConfined()) {
      java.lang.foreign.MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      if (layout.speedWidth == 8L) {
        return (long) h.invokeExact(state, slice);
      }
      return (int) h.invokeExact(state, slice) & 0xFFFF_FFFFL;
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      throw new IllegalStateException(
          "REFUSED: TermiosSpeedOps." + facade + " interrupted during downcall", e);
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable e) {
      throw new IllegalStateException(
          "REFUSED: TermiosSpeedOps." + facade + " downcall failed: " + e, e);
    }
  }

  private static int invokeSet(int index, String facade, Addr termios, long speed) {
    Layout layout = layout();
    var slice = termiosSlice(termios, layout, facade, true);
    java.lang.invoke.MethodHandle h = speedOp(index, facade);
    try (var arena = java.lang.foreign.Arena.ofConfined()) {
      java.lang.foreign.MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      int rc;
      if (layout.speedWidth == 8L) {
        rc = (int) h.invokeExact(state, slice, speed);
      } else {
        rc = (int) h.invokeExact(state, slice, (int) speed);
      }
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
          "REFUSED: TermiosSpeedOps." + facade + " downcall failed: " + e, e);
    }
  }

  /**
   * Bounded termios slice of the caller's live owner, fully validated
   * before any access. With {@code writable} the whole span must
   * additionally be writable (the setters mutate it); lifted-cell
   * intersection refuses in both directions. A Java {@code null} or
   * {@code Addr.nullAddr()} is refused here (the C entry points take a
   * required buffer; fail closed instead of punning C NULL).
   */
  @SuppressWarnings("restricted")
  private static java.lang.foreign.MemorySegment termiosSlice(
      Addr termios, Layout layout, String op, boolean writable) {
    if (termios == null) {
      throw new IllegalStateException("REFUSED: " + op + " with null Addr");
    }
    if (termios.profile() != Addr.Profile.NATIVE) {
      throw new IllegalStateException(
          "REFUSED: " + op + " needs a native Addr, have " + termios.profile());
    }
    if (!(termios.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw new IllegalStateException("REFUSED: " + op + " owner closed or missing");
    }
    long base = termios.token;
    long len = layout.termiosSize;
    long size = seg.byteSize();
    if (base < 0 || len < 0 || base > size || len > size - base) {
      throw new IllegalStateException(
          "REFUSED: " + op + " termios span over [" + base + ",+" + len
              + ") outside 0.." + size + " (" + layout.name + ")");
    }
    if (writable && seg.segment().isReadOnly()) {
      throw new IllegalStateException(
          "REFUSED: " + op + " termios target is read-only; refusing termios span ["
              + base + ",+" + len + ")");
    }
    termios.refuseIfLiftedIntersect(op + " termios", base, len);
    return seg.segment().asSlice(base, len);
  }
}
