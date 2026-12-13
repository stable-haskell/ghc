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
 * {@code sigpending} / {@code alarm} / {@code getlogin} legs for the
 * pinned unix-2.8.8.0 rows (slot sigpend60, Goal 0037):
 * {@code c_sigpending :: Ptr CSigset -> IO CInt}
 * ({@code System.Posix.Signals.getPendingSignals} behind
 * {@code throwErrnoIfMinus1_}), {@code c_alarm :: CUInt -> IO CUInt}
 * ({@code scheduleAlarm}) and {@code c_getlogin :: IO CString}
 * ({@code System.Posix.User[.ByteString].getLoginName} behind
 * {@code throwErrnoIfNull}). Pinned JSTG (ff48, {@code ccall unsafe},
 * state token filtered): {@code sigpending(addr)->int32},
 * {@code alarm(word32)->word32} on the long lane, and
 * {@code getlogin()->addr}.
 *
 * <p>{@code sigpending} takes the {@code sigset_t} as a required
 * OUTPUT span (pinned {@link PosixTermOps#sigsetBytes()}: Darwin 4,
 * Linux 128): in-span, writable, no lifted-cell intersection, else
 * REFUSED before any libc effect with bytes and errno untouched.
 * {@code alarm} range-refuses lanes outside the unsigned 32-bit
 * {@code CUInt} before any downcall and never publishes errno (C
 * {@code alarm} cannot fail; its result is the previous alarm's
 * remaining seconds). {@code getlogin} answers a pointer to
 * libc-owned static storage that the guest must never free or trust
 * across calls: the string is scanned under a hard bound, copied
 * into a fresh owned segment, and the copy's {@link Addr} returned;
 * C NULL answers {@link Addr#nullAddr()} with the captured errno
 * published ({@code EINVAL} placeholder on an empty capture,
 * {@code EINTR} on Java interrupt), exactly like the pinned
 * {@code throwErrnoIfNull} wrappers; success preserves the cell.
 *
 * <p>Binding follows {@link PosixSigsetOps}: all-or-nothing over
 * {@link PosixLibcLookup#candidates()} with errno capture, no
 * {@code defaultLookup}, no JNI, no {@code Unsafe}. The default pure
 * profile refuses every facade loudly; {@link #selectNativeProfile()}
 * is the one-way transition. Only the three facades are public.
 */
public final class PosixPendingOps {
  private PosixPendingOps() {}

  /** Frozen LOGICAL binding rows, in dispatch order. */
  private static final List<String> TABLE = List.of("sigpending", "alarm", "getlogin");

  private static final int SIGPENDING = 0;
  private static final int ALARM = 1;
  private static final int GETLOGIN = 2;

  /** Hard bound on scanned login-name bytes (Linux PATH_MAX floor). */
  static final long MAX_LOGIN = 4096L;

  /** Largest legal CUInt lane value. */
  static final long MAX_CUINT = 4294967295L;

  private static final Map<String, Integer> INDEX = new HashMap<>();

  static {
    for (int i = 0; i < TABLE.size(); i++) {
      if (INDEX.put(TABLE.get(i), i) != null) {
        throw new AssertionError("PosixPendingOps duplicate symbol: " + TABLE.get(i));
      }
    }
    if (TABLE.size() != 3 || INDEX.size() != 3) {
      throw new AssertionError("PosixPendingOps frozen table must hold 3 symbols");
    }
  }

  private static final StructLayout CAPTURE_LAYOUT = Linker.Option.captureStateLayout();

  private static final ThreadLocal<MemorySegment> ERRNO_STATE =
      ThreadLocal.withInitial(() -> Arena.ofAuto().allocate(CAPTURE_LAYOUT));

  private static final long ERRNO_OFF =
      CAPTURE_LAYOUT.byteOffset(MemoryLayout.PathElement.groupElement("errno"));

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

  private static volatile Binding nativeBinding;

  /** Pinned {@code sizeof(sigset_t)} via the {@link PosixTermOps} OS gate. Package-private. */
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
    if (!PosixPendingOps.class.getModule().isNativeAccessEnabled()) {
      throw new IllegalStateException(
          "REFUSED: PosixPendingOps requires JVM native access for this module"
              + " (--enable-native-access=ALL-UNNAMED); refusing to bind libc"
              + " without the grant");
    }
  }

  /** One-way, idempotent native-profile selection. Package-private. */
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
          "REFUSED: PosixPendingOps boundLibrary requires the native profile");
    }
    return binding.library;
  }

  /** Native address of one frozen symbol. Requires the native profile. Package-private. */
  static long symbolAddress(String symbol) {
    Binding binding = nativeBinding;
    if (binding == null) {
      throw new IllegalStateException(
          "REFUSED: PosixPendingOps symbolAddress requires the native profile;"
              + " pure profile has no libc binding");
    }
    Integer index = INDEX.get(symbol);
    if (index == null) {
      throw new IllegalArgumentException(
          "PosixPendingOps unknown symbol '" + symbol + "'; not one of the frozen "
              + TABLE.size());
    }
    return binding.addresses[index].address();
  }

  /**
   * {@code sigpending}: {@code int sigpending(sigset_t *set)}. Stores
   * the set of pending blocked signals into the caller-owned span;
   * {@code 0} on success (errno preserved), {@code -1} with the
   * captured errno published.
   */
  public static int sigpending(Addr set) {
    MemorySegment buf = sliceOfOutput(set, sigsetBytes(), "sigpending", "set");
    MemorySegment state = ERRNO_STATE.get();
    int rc = invokeSigpending(state, buf);
    if (rc == -1) {
      DeviceErrno.set(state.get(ValueLayout.JAVA_INT, ERRNO_OFF));
    }
    return rc;
  }

  /**
   * {@code alarm}: {@code unsigned alarm(unsigned seconds)}. Schedules
   * SIGALRM delivery ({@code seconds == 0} cancels any pending alarm)
   * and answers the previous alarm's remaining seconds, zero-extended
   * on the {@code word32} long lane. Lanes outside {@code CUInt} range
   * refuse before any downcall, so a bad lane never changes the host
   * alarm state.
   */
  public static long alarm(long seconds) {
    if (seconds < 0L || seconds > MAX_CUINT) {
      throw new IllegalStateException(
          "REFUSED: alarm seconds " + seconds + " outside the unsigned 32-bit CUInt lane");
    }
    MemorySegment state = ERRNO_STATE.get();
    int prev = invokeAlarm(state, (int) seconds);
    return Integer.toUnsignedLong(prev);
  }

  /**
   * {@code getlogin}: {@code char *getlogin(void)}. The C result names
   * libc static storage (non-owned: never freed, may be overwritten by
   * later calls); the bounded copy in a fresh owned segment is what
   * the guest receives. C NULL answers {@link Addr#nullAddr()} with
   * the captured errno published; success preserves the cell.
   */
  @SuppressWarnings("restricted") // Bound the libc-owned C string returned by getlogin.
  public static Addr getlogin() {
    MemorySegment state = ERRNO_STATE.get();
    MemorySegment out = invokeGetlogin(state);
    if (out == null || out.equals(MemorySegment.NULL)) {
      int captured = state.get(ValueLayout.JAVA_INT, ERRNO_OFF);
      DeviceErrno.set(captured != 0 ? captured : DeviceErrno.EINVAL);
      return Addr.nullAddr();
    }
    // A libc pointer returned with ADDRESS has zero extent in FFM.
    // Inspect only the NUL-terminated login name, bounded by MAX_LOGIN.
    out = out.reinterpret(MAX_LOGIN);
    long len = scanBounded(out, MAX_LOGIN);
    if (len < 0L) {
      throw new IllegalStateException(
          "REFUSED: PosixPendingOps.getlogin name is not NUL-terminated within "
              + MAX_LOGIN + " bytes");
    }
    NativeSegment copy = new NativeSegment(len + 1L);
    for (long i = 0L; i < len; i++) {
      copy.setByte(i, out.get(ValueLayout.JAVA_BYTE, i));
    }
    copy.setByte(len, (byte) 0);
    return copy.addr(0L);
  }

  // ---- FFM binding (PosixSigsetOps discipline) ----

  @SuppressWarnings("restricted")
  private static Binding bind() {
    List<String> candidates = PosixLibcLookup.candidates();
    if (candidates.isEmpty()) {
      throw new IllegalStateException(
          "REFUSED: PosixPendingOps has no pinned libc provider for os.name="
              + System.getProperty("os.name", ""));
    }
    String failure = "";
    for (String path : candidates) {
      SymbolLookup lookup;
      try {
        lookup = SymbolLookup.libraryLookup(path, Arena.global());
      } catch (IllegalCallerException e) {
        throw new IllegalStateException(
            "REFUSED: PosixPendingOps native-profile selection denied: JVM native"
                + " access is not enabled for this module: " + e, e);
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
        "PosixPendingOps native-profile selection failed: no frozen provider"
            + " resolved all " + TABLE.size() + " symbols:" + failure);
  }

  private static FunctionDescriptor descriptor(int index) {
    return switch (index) {
      case SIGPENDING -> FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS);
      case ALARM -> FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.JAVA_INT);
      case GETLOGIN -> FunctionDescriptor.of(ValueLayout.ADDRESS);
      default -> throw new AssertionError("PosixPendingOps bad dispatch index " + index);
    };
  }

  private static MethodHandle handle(int index, String facade) {
    if (nativeBinding == null && PosixFdOps.isNativeProfile()) selectNativeProfile();
    Binding binding = nativeBinding;
    if (binding == null) {
      throw new IllegalStateException(
          "REFUSED: PosixPendingOps " + facade + " requires the native profile;"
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

  @SuppressWarnings("restricted")
  private static MethodHandle linkHandle(Binding binding, int index) {
    String name = TABLE.get(index);
    try {
      return Linker.nativeLinker()
          .downcallHandle(binding.addresses[index], descriptor(index),
              Linker.Option.captureCallState("errno"));
    } catch (IllegalCallerException e) {
      throw new IllegalStateException(
          "REFUSED: PosixPendingOps native-profile selection denied while linking "
              + name + ": " + e, e);
    } catch (RuntimeException e) {
      throw new IllegalStateException(
          "PosixPendingOps downcall linking failed: " + name + ": " + e, e);
    }
  }

  private static IllegalStateException failed(String symbol, Throwable cause) {
    return new IllegalStateException(
        "PosixPendingOps downcall failed: " + symbol + ": " + cause, cause);
  }

  private static int invokeSigpending(MemorySegment state, MemorySegment buf) {
    MethodHandle h = handle(SIGPENDING, "sigpending");
    try {
      return (int) h.invokeExact(state, buf);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      throw failed("sigpending", e);
    } catch (Throwable t) {
      throw failed("sigpending", t);
    }
  }

  private static int invokeAlarm(MemorySegment state, int seconds) {
    MethodHandle h = handle(ALARM, "alarm");
    try {
      return (int) h.invokeExact(state, seconds);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      throw failed("alarm", e);
    } catch (Throwable t) {
      throw failed("alarm", t);
    }
  }

  private static MemorySegment invokeGetlogin(MemorySegment state) {
    MethodHandle h = handle(GETLOGIN, "getlogin");
    try {
      return (MemorySegment) h.invokeExact(state);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return MemorySegment.NULL;
    } catch (Throwable t) {
      throw failed("getlogin", t);
    }
  }

  // ---- Addr bridging (PosixSigsetOps discipline) ----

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

  /** Required OUTPUT sigset span: in-span, writable, no lifted intersection. */
  private static MemorySegment sliceOfOutput(Addr a, long size, String op, String what) {
    NativeSegment seg = segOf(a, op);
    long base = a.token;
    requireSpan(seg, base, size, op, what);
    if (seg.segment().isReadOnly()) {
      throw new IllegalStateException(
          "REFUSED: " + op + " " + what + " target is read-only; refusing output span ["
              + base + ",+" + size + ")");
    }
    if (seg.hasLiftedCells()) {
      a.refuseIfLiftedIntersect(op + " " + what, base, size);
    }
    return seg.segment().asSlice(base, size);
  }

  private static void requireSpan(NativeSegment seg, long base, long len, String op, String what) {
    long size = seg.byteSize();
    if (base < 0 || len < 0 || base > size || len > size - base) {
      throw new IllegalStateException(
          "REFUSED: " + op + " " + what + " span over [" + base + ",+" + len + ") outside 0.."
              + size);
    }
  }

  /** Length of the NUL-terminated string at {@code seg}; -1 when none within {@code bound}. */
  private static long scanBounded(MemorySegment seg, long bound) {
    for (long i = 0L; i < bound; i++) {
      if (seg.get(ValueLayout.JAVA_BYTE, i) == 0) {
        return i;
      }
    }
    return -1L;
  }
}
