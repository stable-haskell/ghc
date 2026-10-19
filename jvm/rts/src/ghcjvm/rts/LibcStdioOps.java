// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.Arena;
import java.lang.foreign.FunctionDescriptor;
import java.lang.foreign.Linker;
import java.lang.foreign.MemoryLayout;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.SymbolLookup;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.MethodHandle;

/**
 * Narrow libc stdio calls for the native launcher boundary.
 *
 * <p>Selection is an explicit one-way transition after {@link PosixFdOps}
 * has selected its native profile. This class resolves both symbols from
 * that exact bound library path; it has no independent library search or
 * fallback. Calls are synchronous and use confined per-call errno capture.
 * The API never exposes a {@code FILE*}, changes buffering, or closes a
 * stream.
 *
 * <p>{@link #putchar(long)} accepts only the canonical signed C {@code char}
 * range, promotes that value to C {@code int}, and returns the full C
 * {@code int} result. Thus a successful {@code -1} character returns 255,
 * while EOF remains -1. Refusals occur before any downcall and preserve the
 * calling {@link DeviceErrno} cell. Successful calls also preserve that cell
 * under the established target policy; only EOF from {@code putchar} records
 * the captured errno.
 */
public final class LibcStdioOps {
  private LibcStdioOps() {}

  private static final int PUTCHAR = 0;
  private static final int FFLUSH = 1;
  private static final int EOF = -1;

  private static final MemoryLayout ERRNO_LAYOUT = Linker.Option.captureStateLayout();

  private static final class Binding {
    final MethodHandle[] handles;
    final String library;

    Binding(MethodHandle[] handles, String library) {
      this.handles = handles;
      this.library = library;
    }
  }

  private static final Object SELECT_LOCK = new Object();
  private static volatile Binding nativeBinding;

  /** Selects libc stdio only after the shared POSIX fd library is bound. */
  static void selectNativeProfile() {
    if (nativeBinding != null) {
      return;
    }
    synchronized (SELECT_LOCK) {
      if (nativeBinding != null) {
        return;
      }
      if (!PosixFdOps.isNativeProfile()) {
        throw new IllegalStateException(
            "REFUSED: LibcStdioOps requires PosixFdOps native-profile selection first");
      }
      PosixFdOps.requireNativeAccess();
      nativeBinding = bind(PosixFdOps.boundLibrary());
    }
  }

  /** True after the immutable all-symbol binding has been published. */
  static boolean isNativeProfile() {
    return nativeBinding != null;
  }

  /**
   * Writes one canonical signed C {@code char} through {@code putchar(int)}.
   * The returned value remains the full C {@code int}, including EOF.
   */
  public static int putchar(long signedCChar) {
    if (signedCChar < -128L || signedCChar > 127L) {
      throw new IllegalStateException(
          "REFUSED: LibcStdioOps putchar argument outside signed C char range: "
              + signedCChar);
    }
    MethodHandle handle = handle(PUTCHAR, "putchar");
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment state = arena.allocate(ERRNO_LAYOUT);
      int result = (int) handle.invokeExact(state, (int) signedCChar);
      if (result == EOF) {
        DeviceErrno.set(capturedErrno(state));
      }
      return result;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("putchar", t);
    }
  }

  /**
   * Synchronously flushes all C stdio streams via {@code fflush(NULL)}.
   * This is reserved for the outer process-exit boundary. It neither closes
   * streams nor runs during an embedded {@code Main.run}; callers preserve
   * their requested process status regardless of this function's result.
   */
  static int flushAllForProcessExit() {
    MethodHandle handle = handle(FFLUSH, "fflush");
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment state = arena.allocate(ERRNO_LAYOUT);
      return (int) handle.invokeExact(state, MemorySegment.NULL);
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("fflush", t);
    }
  }

  private static MethodHandle handle(int index, String name) {
    Binding binding = nativeBinding;
    if (binding == null) {
      throw new IllegalStateException(
          "REFUSED: LibcStdioOps " + name + " requires the native profile");
    }
    return binding.handles[index];
  }

  @SuppressWarnings("restricted")
  private static Binding bind(String library) {
    Linker linker = Linker.nativeLinker();
    SymbolLookup lookup = SymbolLookup.libraryLookup(library, Arena.global());
    var putcharAddress = lookup.find("putchar");
    var fflushAddress = lookup.find("fflush");
    if (putcharAddress.isEmpty() || fflushAddress.isEmpty()) {
      throw new IllegalStateException(
          "LibcStdioOps binding failed: bound PosixFdOps library lacks putchar or fflush: "
              + library);
    }
    try {
      MethodHandle[] handles = new MethodHandle[2];
      handles[PUTCHAR] =
          linker.downcallHandle(
              putcharAddress.get(),
              FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.JAVA_INT),
              Linker.Option.captureCallState("errno"));
      handles[FFLUSH] =
          linker.downcallHandle(
              fflushAddress.get(),
              FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS),
              Linker.Option.captureCallState("errno"));
      return new Binding(handles, library);
    } catch (IllegalCallerException e) {
      throw new IllegalStateException(
          "REFUSED: LibcStdioOps native-profile selection denied while linking: " + e, e);
    } catch (RuntimeException e) {
      throw new IllegalStateException("LibcStdioOps downcall linking failed: " + e, e);
    }
  }

  private static int capturedErrno(MemorySegment state) {
    return state.get(ValueLayout.JAVA_INT, 0);
  }

  private static IllegalStateException failed(String symbol, Throwable cause) {
    return new IllegalStateException(
        "LibcStdioOps downcall failed: " + symbol + ": " + cause, cause);
  }
}
