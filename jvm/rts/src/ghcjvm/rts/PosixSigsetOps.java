// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.Arena;
import java.lang.foreign.FunctionDescriptor;
import java.lang.foreign.Linker;
import java.lang.foreign.MemoryLayout;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.StructLayout;
import java.lang.foreign.SymbolLookup;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.MethodHandle;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * Non-mutator POSIX signal-set operations for the unix-2.8.8.0
 * {@code System.Posix.Signals} lane (slot sigset54, Goal 0037):
 * {@code sigfillset}, {@code sigdelset} and {@code sigismember}.
 *
 * <p>These are the pure set-manipulation entry points only. No signal
 * handler installation, no process signal mask ({@code sigprocmask}
 * stays in {@link PosixTermOps}) and no signal delivery is performed
 * here: each call touches only the caller-owned {@code sigset_t}
 * storage passed in.
 *
 * <p>Pinned JSTG shapes (docset {@code unix-2.8.8.0_System.Posix.Signals},
 * FFI labels ff48): {@code capi unsafe} wrappers
 * {@code ghczuwrapperZC0...ZCsigismember},
 * {@code ghczuwrapperZC1...ZCsigfillset} and
 * {@code ghczuwrapperZC2...ZCsigdelset}, all returning {@code int32};
 * {@code sigfillset(set,void#)}, {@code sigdelset(set,signo,void#)}
 * and {@code sigismember(set,signo,void#)} with {@code set} an
 * {@code addr} and {@code signo} an {@code int32}.
 *
 * <p>Binding and slice discipline follow {@link PosixTermOps}:
 * explicit {@link SymbolLookup#libraryLookup(String, Arena)} against
 * the frozen OS-aware candidates from {@link PosixLibcLookup}
 * (Darwin {@code /usr/lib/libSystem.B.dylib}; Linux the frozen
 * multiarch {@code libc.so.6} rows plus mapped nix-store fallbacks),
 * all-or-nothing binding of the three symbols, no
 * {@code defaultLookup}, no bare-name search, no JNI, no
 * {@code Unsafe}. Every downcall captures {@code errno}
 * ({@link Linker.Option#captureCallState}); the {@link DeviceErrno}
 * cell is set from the capture exactly when the call returns
 * {@code -1} (success preserves, like C). The {@code sigset_t} span
 * is the pinned {@link PosixTermOps#sigsetBytes()} (Darwin 4 bytes,
 * Linux 128 bytes), selected per call so unknown platforms refuse
 * loudly before any binding attempt.
 *
 * <p>{@code sigfillset}/{@code sigdelset} take the set as a required
 * OUTPUT span: the whole span must lie in-span, be writable and not
 * intersect a registered lifted cell, else the call refuses before
 * any libc effect (bytes preserved, errno untouched).
 * {@code sigismember} takes the set as a required CONST span: the
 * span and lifted checks apply, but read-only storage stays legal.
 * A Java {@code null} or any non-native {@link Addr} (including
 * {@code Addr.nullAddr()}) is refused everywhere: C {@code NULL}
 * punning is not part of this seam.
 *
 * <p>Profile selection is explicit and immutable per JVM, mirroring
 * {@link PosixTermOps}: the default refuses every facade loudly;
 * {@link #selectNativeProfile()} performs the one-way transition.
 * Only the three facade methods are public, for the emitter's
 * {@code invokestatic} call sites; selection, the gate, the table
 * and provenance stay package-private (guest bytecode must not
 * reach them).
 */
public final class PosixSigsetOps {
  private PosixSigsetOps() {}

  /** Frozen LOGICAL binding rows, in dispatch order. */
  private static final List<String> TABLE =
      List.of("sigfillset", "sigdelset", "sigismember");

  private static final int SIGFILLSET = 0;
  private static final int SIGDELSET = 1;
  private static final int SIGISMEMBER = 2;

  /** Frozen symbol name to dispatch index. */
  private static final Map<String, Integer> INDEX = new HashMap<>();

  static {
    for (int i = 0; i < TABLE.size(); i++) {
      if (INDEX.put(TABLE.get(i), i) != null) {
        throw new AssertionError("PosixSigsetOps duplicate symbol: " + TABLE.get(i));
      }
    }
    if (TABLE.size() != 3 || INDEX.size() != 3) {
      throw new AssertionError("PosixSigsetOps frozen table must hold 3 symbols");
    }
  }

  /** Capture-state layout and errno member offset (pure layout, no binding). */
  private static final StructLayout CAPTURE_LAYOUT = Linker.Option.captureStateLayout();

  /**
   * Carrier-thread-local preallocated errno capture segment (the
   * {@link PosixTermOps} discipline): allocated once per carrier
   * thread, overwritten by each downcall and read back in the same
   * straight-line region before returning.
   */
  private static final ThreadLocal<MemorySegment> ERRNO_STATE =
      ThreadLocal.withInitial(() -> Arena.ofAuto().allocate(CAPTURE_LAYOUT));

  private static final long ERRNO_OFF =
      CAPTURE_LAYOUT.byteOffset(MemoryLayout.PathElement.groupElement("errno"));

  /** All-or-nothing native binding: symbol addresses plus provider path. */
  private static final class Binding {
    final MemorySegment[] addresses;
    final String library;
    final Object handleLock = new Object();
    volatile MethodHandle[] handles;

    Binding(MemorySegment[] addresses, String library) {
      this.addresses = addresses;
      this.library = library;
      this.handles = new MethodHandle[TABLE.size()];
    }
  }

  private static final Object SELECT_LOCK = new Object();

  /** Null until {@link #selectNativeProfile()} succeeds; never cleared. */
  private static volatile Binding nativeBinding;

  /**
   * The pinned {@code sizeof(sigset_t)} for this JVM, via the
   * {@link PosixTermOps} OS gate (Darwin 4; Linux 128). Unknown
   * platforms refuse loudly. Package-private.
   */
  static int sigsetBytes() {
    return PosixTermOps.sigsetBytes();
  }

  /** Hermetic layout-name seam for OS-gate probes. Package-private. */
  static String layoutNameFor(String os, String arch) {
    return PosixTermOps.layoutNameFor(os, arch);
  }

  /** Published frozen table view. Pure metadata. Package-private. */
  static List<String> symbolTable() {
    return TABLE;
  }

  /** True once {@link #selectNativeProfile()} has succeeded. Package-private. */
  static boolean isNativeProfile() {
    return nativeBinding != null;
  }

  /** Fail-closed native-access gate, before any library load. Package-private. */
  static void requireNativeAccess() {
    if (!PosixSigsetOps.class.getModule().isNativeAccessEnabled()) {
      throw new IllegalStateException(
          "REFUSED: PosixSigsetOps requires JVM native access for this module"
              + " (--enable-native-access=ALL-UNNAMED); refusing to bind libc"
              + " without the grant");
    }
  }

  /**
   * One-way, idempotent native-profile selection: gate, then resolve
   * all three symbols from a frozen provider with errno capture, or
   * throw leaving the pure profile in force. Package-private:
   * trusted in-package callers only (startup selection and checks).
   */
  static void selectNativeProfile() {
    if (nativeBinding != null) {
      return;
    }
    synchronized (SELECT_LOCK) {
      if (nativeBinding != null) {
        return;
      }
      requireNativeAccess();
      nativeBinding = bind();
    }
  }

  /** The bound provider path. Requires the native profile. Package-private. */
  static String boundLibrary() {
    Binding binding = nativeBinding;
    if (binding == null) {
      throw new IllegalStateException(
          "REFUSED: PosixSigsetOps boundLibrary requires the native profile");
    }
    return binding.library;
  }

  /** Native address of one frozen symbol. Requires the native profile. Package-private. */
  static long symbolAddress(String symbol) {
    Binding binding = nativeBinding;
    if (binding == null) {
      throw new IllegalStateException(
          "REFUSED: PosixSigsetOps symbolAddress requires the native profile;"
              + " pure profile has no libc binding");
    }
    Integer index = INDEX.get(symbol);
    if (index == null) {
      throw new IllegalArgumentException(
          "PosixSigsetOps unknown symbol '" + symbol + "'; not one of the frozen "
              + TABLE.size());
    }
    return binding.addresses[index].address();
  }

  /**
   * {@code sigfillset}: {@code int sigfillset(sigset_t *set)}. Fills
   * the set with all signals through libc (the C bit map is never
   * reimplemented). JSTG {@code capi unsafe (set,void#)->int32}.
   * Errno discipline as {@link PosixTermOps#sigemptyset}: success
   * preserves the cell, {@code -1} publishes the captured errno.
   */
  public static int sigfillset(Addr set) {
    MemorySegment buf = sliceOfOutput(set, sigsetBytes(), "sigfillset", "set");
    MemorySegment state = ERRNO_STATE.get();
    int rc = invokeSigfillset(state, buf);
    if (rc == -1) {
      DeviceErrno.set(state.get(ValueLayout.JAVA_INT, ERRNO_OFF));
    }
    return rc;
  }

  /**
   * Signo gate shared by {@code sigdelset}/{@code sigismember}: the
   * long lane must name a valid signal ({@code 1..nsig()-1}, the
   * {@link SignalHandlerStore#nsig()} bound {@link PosixSignalOps}
   * enforces) before any narrowing or downcall, else REFUSED with
   * bytes and errno untouched. A bare {@code (int)} cast would
   * silently truncate lanes outside int32 onto a different signal,
   * and libc cannot be the gate: glibc returns EINVAL, but Darwin
   * libc reads alias bits for signo 0 and signo 32. Package-private
   * check seam.
   */
  static int checkedSigno(long signo) {
    int bound = SignalHandlerStore.nsig();
    if (signo < 1L || signo >= bound) {
      throw new IllegalStateException(
          "REFUSED: PosixSigsetOps signo " + signo + " outside 1.." + (bound - 1)
              + "; refusing to narrow or downcall");
    }
    return (int) signo;
  }

  /**
   * {@code sigdelset}: {@code int sigdelset(sigset_t *set, int signo)}.
   * Removes {@code signo} through libc. JSTG {@code capi unsafe
   * (set,signo,void#)->int32}. An invalid signo refuses before any
   * downcall (see {@link #checkedSigno(long)}).
   */
  public static int sigdelset(Addr set, long signo) {
    int isigno = checkedSigno(signo);
    MemorySegment buf = sliceOfOutput(set, sigsetBytes(), "sigdelset", "set");
    MemorySegment state = ERRNO_STATE.get();
    int rc = invokeSigdelset(state, buf, isigno);
    if (rc == -1) {
      DeviceErrno.set(state.get(ValueLayout.JAVA_INT, ERRNO_OFF));
    }
    return rc;
  }

  /**
   * {@code sigismember}: {@code int sigismember(const sigset_t *set,
   * int signo)}. Returns 1 when {@code signo} is in the set, 0 when
   * it is not (through libc), -1 with errno published on a libc-side
   * failure. JSTG {@code capi unsafe (set,signo,void#)->int32}.
   * The set is a const input: read-only storage stays legal. An
   * invalid signo refuses before any downcall (see
   * {@link #checkedSigno(long)}).
   */
  public static int sigismember(Addr set, long signo) {
    int isigno = checkedSigno(signo);
    MemorySegment buf = sliceOfConst(set, sigsetBytes(), "sigismember", "set");
    MemorySegment state = ERRNO_STATE.get();
    int rc = invokeSigismember(state, buf, isigno);
    if (rc == -1) {
      DeviceErrno.set(state.get(ValueLayout.JAVA_INT, ERRNO_OFF));
    }
    return rc;
  }

  // ---- FFM binding (PosixTermOps discipline) ----

  @SuppressWarnings("restricted")
  private static Binding bind() {
    List<String> candidates = PosixLibcLookup.candidates();
    if (candidates.isEmpty()) {
      throw new IllegalStateException(
          "REFUSED: PosixSigsetOps has no pinned libc provider for os.name="
              + System.getProperty("os.name", ""));
    }
    String failure = "";
    for (String path : candidates) {
      SymbolLookup lookup;
      try {
        lookup = SymbolLookup.libraryLookup(path, Arena.global());
      } catch (IllegalCallerException e) {
        throw new IllegalStateException(
            "REFUSED: PosixSigsetOps native-profile selection denied: JVM native"
                + " access is not enabled for this module: "
                + e,
            e);
      } catch (RuntimeException e) {
        failure += " [" + path + ": " + e + "]";
        continue;
      }
      MemorySegment[] addresses = new MemorySegment[TABLE.size()];
      boolean rowFailed = false;
      for (int i = 0; i < TABLE.size(); i++) {
        String name = TABLE.get(i);
        MemorySegment symbol;
        try {
          symbol = lookup.find(name).orElse(null);
        } catch (RuntimeException e) {
          failure += " [" + path + "#" + name + ": " + e + "]";
          rowFailed = true;
          break;
        }
        if (symbol == null) {
          failure += " [" + path + ": missing symbol " + name + "]";
          rowFailed = true;
          break;
        }
        addresses[i] = symbol;
      }
      if (!rowFailed) {
        return new Binding(addresses, path);
      }
    }
    throw new IllegalStateException(
        "PosixSigsetOps native-profile selection failed: no frozen provider"
            + " resolved all " + TABLE.size() + " symbols:"
            + failure);
  }

  private static FunctionDescriptor descriptor(int index) {
    return switch (index) {
      case SIGFILLSET -> FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS);
      case SIGDELSET, SIGISMEMBER ->
          FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.JAVA_INT);
      default -> throw new AssertionError("PosixSigsetOps bad dispatch index " + index);
    };
  }

  private static MethodHandle handle(int index, String facade) {
    Binding binding = nativeBinding;
    if (binding == null) {
      throw new IllegalStateException(
          "REFUSED: PosixSigsetOps " + facade + " requires the native profile;"
              + " pure profile has no libc binding");
    }
    MethodHandle h = binding.handles[index];
    if (h != null) {
      return h;
    }
    synchronized (binding.handleLock) {
      h = binding.handles[index];
      if (h == null) {
        h = linkHandle(binding, index);
        MethodHandle[] next = binding.handles.clone();
        next[index] = h;
        binding.handles = next;
      }
      return h;
    }
  }

  /** Lazily links (and memoizes) one downcall handle; thread-safe per handle. */
  @SuppressWarnings("restricted")
  private static MethodHandle linkHandle(Binding binding, int index) {
    String name = TABLE.get(index);
    try {
      return Linker.nativeLinker()
          .downcallHandle(
              binding.addresses[index],
              descriptor(index),
              Linker.Option.captureCallState("errno"));
    } catch (IllegalCallerException e) {
      throw new IllegalStateException(
          "REFUSED: PosixSigsetOps native-profile selection denied while linking "
              + name + ": " + e,
          e);
    } catch (RuntimeException e) {
      throw new IllegalStateException(
          "PosixSigsetOps downcall linking failed: " + name + ": " + e, e);
    }
  }

  private static IllegalStateException failed(String symbol, Throwable cause) {
    return new IllegalStateException(
        "PosixSigsetOps downcall failed: " + symbol + ": " + cause, cause);
  }

  private static int invokeSigfillset(MemorySegment state, MemorySegment buf) {
    MethodHandle h = handle(SIGFILLSET, "sigfillset");
    try {
      return (int) h.invokeExact(state, buf);
    } catch (Throwable t) {
      throw failed("sigfillset", t);
    }
  }

  private static int invokeSigdelset(MemorySegment state, MemorySegment buf, int signo) {
    MethodHandle h = handle(SIGDELSET, "sigdelset");
    try {
      return (int) h.invokeExact(state, buf, signo);
    } catch (Throwable t) {
      throw failed("sigdelset", t);
    }
  }

  private static int invokeSigismember(MemorySegment state, MemorySegment buf, int signo) {
    MethodHandle h = handle(SIGISMEMBER, "sigismember");
    try {
      return (int) h.invokeExact(state, buf, signo);
    } catch (Throwable t) {
      throw failed("sigismember", t);
    }
  }

  // ---- Addr bridging (PosixTermOps discipline) ----

  private static NativeSegment segOf(Addr a, String op) {
    if (a == null) {
      throw new IllegalStateException("REFUSED: " + op + " with null Addr");
    }
    if (a.profile() != Addr.Profile.NATIVE) {
      throw new IllegalStateException(
          "REFUSED: " + op + " needs a native Addr, have " + a.profile());
    }
    if (!(a.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw new IllegalStateException("REFUSED: " + op + " owner closed or missing");
    }
    return seg;
  }

  /**
   * The live address slice for a required OUTPUT storage argument:
   * the full sigset span is pre-validated AND the target must be
   * writable with no lifted-cell intersection, else the WHOLE span
   * is REFUSED before any libc call (no partial effects, target
   * bytes preserved, errno untouched).
   */
  private static MemorySegment sliceOfOutput(Addr a, long size, String op, String what) {
    NativeSegment seg = segOf(a, op);
    long base = a.token;
    requireSpan(seg, base, size, op, what);
    requireWritableTarget(seg, base, size, a, op, what);
    return seg.segment().asSlice(base, size);
  }

  /**
   * The live address slice for a required CONST storage argument
   * ({@code sigismember} set): span pre-validated and lifted cells
   * refused (their bytes are non-authoritative), but read-only
   * storage stays legal because libc only reads.
   */
  private static MemorySegment sliceOfConst(Addr a, long size, String op, String what) {
    NativeSegment seg = segOf(a, op);
    long base = a.token;
    requireSpan(seg, base, size, op, what);
    if (seg.hasLiftedCells()) {
      a.refuseIfLiftedIntersect(op + " " + what, base, size);
    }
    return seg.segment().asSlice(base, size);
  }

  private static void requireWritableTarget(
      NativeSegment seg, long base, long len, Addr a, String op, String what) {
    if (seg.segment().isReadOnly()) {
      throw new IllegalStateException(
          "REFUSED: " + op + " " + what + " target is read-only; refusing output span ["
              + base + ",+" + len + ")");
    }
    if (seg.hasLiftedCells()) {
      a.refuseIfLiftedIntersect(op + " " + what, base, len);
    }
  }

  /**
   * Target-defined bounds: the complete declared span {@code [base,
   * base+len)} must lie inside the live segment, else REFUSE before
   * any effect. Overflow-free: no address addition is performed here.
   */
  private static void requireSpan(NativeSegment seg, long base, long len, String op, String what) {
    long size = seg.byteSize();
    if (base < 0 || len < 0 || base > size || len > size - base) {
      throw new IllegalStateException(
          "REFUSED: " + op + " " + what + " span over [" + base + ",+" + len + ") outside 0.."
              + size);
    }
  }

}
