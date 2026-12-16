// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.Arena;
import java.lang.foreign.FunctionDescriptor;
import java.lang.foreign.Linker;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.SymbolLookup;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.MethodHandle;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Collections;
import java.util.IdentityHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.WeakHashMap;

/**
 * Restricted dynamic-loader legs for the pinned unix-2.8.8.0
 * {@code System.Posix.DynamicLinker[.Prim]} rows (slot dlops62):
 * unsafe {@code dlerror} / {@code dlsym} / {@code __hsunix_rtldNext} /
 * {@code __hsunix_rtldDefault} and safe {@code dlopenSafe} /
 * {@code dlcloseSafe}. Pinned JSTG (ff48.tsv, state token filtered):
 * {@code dlerror()->addr}, {@code dlsym(addr,addr)->addr},
 * {@code rtldNext()->addr}, {@code rtldDefault()->addr},
 * {@code dlopen(addr,int32)->addr} (capi safe),
 * {@code dlclose(addr)->int32} (capi safe).
 *
 * <p>JDK 25 FFM with real handles only: a successful {@code dlopen}
 * borrows the real C handle into an external {@link NativeSegment}
 * owner, registers that owner in {@link #LIVE} by identity, and hands
 * the guest the opaque {@code Addr} at offset 0. {@code dlsym} and
 * {@code dlcloseSafe} accept a handle only when it is offset 0 on a
 * live registered owner (or, for {@code dlsym} only, a sentinel owner
 * below or the C-NULL global-search handle); forged guest addresses
 * never reach libc. A successful {@code dlsym} never hands out the
 * real symbol segment: it registers the real address server-side in
 * {@link #SYMBOLS} and returns a zero-filled read-only token owner
 * (see {@link NativeSegment#readOnlyBytes}), so the label grants no
 * dereferenceable native memory, writable or readable, and no
 * authority a future dynamic-call leg would not re-resolve through
 * the registry. A successful {@code dlclose} unregisters the handle
 * and records the owner in {@link #CLOSED}; a second close (sequential
 * or racing) is then the ordinary C failure -1 with {@code EINVAL}
 * and captured text, never a fiber fault and never a double-free.
 *
 * <p>No arbitrary user-supplied path is ever loaded: {@code dlopenSafe}
 * admits only {@link #APPROVED_LIBRARIES} basenames and the absolute
 * pinned provider paths of {@link PosixLibcLookup}, and an approved
 * basename is mapped to its pinned absolute provider rows
 * ({@link #pinnedPathsFor}) — loader search over guest-influenced
 * directories never sees the bare soname. Any other path (including
 * every path containing a directory the pinned provider lists do not
 * name) answers ordinary C-style failure — NULL handle,
 * {@code EINVAL} published, reason captured — without any loader
 * call. A NULL path likewise refuses (no main-program handle is
 * handed out). Guest {@code dlopen} flags are checked against the
 * pinned constructors only ({@link #isApprovedFlags}); anything else
 * is the same ordinary -1/{@code EINVAL} failure, no loader call.
 * Unapproved libraries and unapproved {@code dlsym} symbols
 * ({@link #APPROVED_SYMBOLS}) remain a documented gap: guest code
 * that needs a plugin or symbol outside the approved sets fails
 * closed until it is pinned here.
 *
 * <p>Safe legs queue via {@link SafeIoOps#submitNative}: the dlopen /
 * dlclose downcall (and its {@code dlerror} capture) runs on the
 * actual safe-io worker thread at operation time, never on the
 * capability and never faked on another thread. The captured
 * {@code dlerror} text is copied on that worker into a fresh owned
 * segment and stored in fiber-owned state ({@link #LAST_ERROR}, keyed
 * by the submitting fiber — the job holds the fiber only as that
 * identity key and never reads or writes its fields). The unsafe
 * {@link #dlerror(Fiber)} leg returns and clears that fiber's stored
 * text; with nothing stored it calls the real C {@code dlerror} on
 * the calling thread. The explicit native profile
 * ({@link #selectNativeProfile()}) binds all four loader symbols
 * all-or-nothing over {@link PosixLibcLookup#dlopenCandidates()} and
 * refuses every facade before it succeeds.
 */
public final class PosixDlOps {
  private PosixDlOps() {}

  /** Frozen loader symbols, in binding order. */
  private static final List<String> TABLE =
      List.of("dlopen", "dlsym", "dlerror", "dlclose");

  private static final int DLOPEN = 0;
  private static final int DLSYM = 1;
  private static final int DLERROR = 2;
  private static final int DLCLOSE = 3;

  /**
   * Approved plain library basenames for {@code dlopenSafe}: the
   * pinned providers themselves (Darwin libSystem, Linux libc / libdl
   * / libm). POSIX loader search rules apply to these sonames only.
   */
  static final List<String> APPROVED_LIBRARIES =
      List.of("libSystem.B.dylib", "libc.so.6", "libdl.so.2", "libm.so.6", "libm.dylib");

  /**
   * Approved {@code dlsym} symbol names: the one pinned leaf the
   * production triad resolves. Every other name — process-spawning,
   * I/O, allocation, and data symbols included, under any handle,
   * sentinel, or the C-NULL global search — is an ordinary NULL
   * failure with the refusal captured, never a downcall.
   */
  static final Set<String> APPROVED_SYMBOLS = Set.of("strlen");

  /** Hard bound on a scanned dlerror string (never unbounded libc storage). */
  static final long MAX_DLERROR = 4096L;

  /** Bytes leased for one registered handle owner (one pointer). */
  private static final long HANDLE_BYTES = 8L;

  /**
   * Live dlopen handles by borrowed-owner identity; the value is the
   * exact libc handle segment passed to downcalls. An entry lives
   * from a successful dlopen until a successful dlclose.
   */
  private static final Map<NativeSegment, MemorySegment> LIVE =
      Collections.synchronizedMap(new IdentityHashMap<>());

  /**
   * Real {@code dlsym} addresses by opaque token owner identity.
   * Server-side only: the guest token is a zero-filled read-only
   * owner (no native bytes, no writes), so dropping the guest
   * {@code Addr} makes the token unreachable and the weak entry is
   * expunged — the registry never pins a label the guest has lost.
   */
  private static final Map<NativeSegment, MemorySegment> SYMBOLS =
      Collections.synchronizedMap(new WeakHashMap<>());

  /**
   * Owners of handles a successful {@code dlclose} already closed.
   * Weak and identity-keyed (neither {@link NativeSegment} nor
   * {@link Fiber} overrides {@code equals}/{@code hashCode}), so a
   * dropped guest handle leaves no residue while a second close on
   * the still-held label is recognised as ordinary -1/EINVAL, not
   * a structural fault and not a forged handle.
   */
  private static final Set<NativeSegment> CLOSED =
      Collections.synchronizedSet(Collections.newSetFromMap(new WeakHashMap<>()));

  /**
   * Fiber-owned captured dlerror text (owned segment Addr at offset
   * 0), written by the worker that ran the failed operation, read
   * and cleared by {@link #dlerror(Fiber)}. Weak keys: a dead fiber
   * cannot retain its captured text (and the text owner itself is
   * an automatic-scope copy, GC-reclaimed once unreferenced).
   */
  private static final Map<Fiber, Addr> LAST_ERROR =
      Collections.synchronizedMap(new WeakHashMap<>());

  @SuppressWarnings("restricted")
  private static final java.lang.foreign.StructLayout CAPTURE_LAYOUT =
      Linker.Option.captureStateLayout();

  private static final ThreadLocal<MemorySegment> ERRNO_STATE =
      ThreadLocal.withInitial(() -> Arena.ofAuto().allocate(CAPTURE_LAYOUT));

  private static final long ERRNO_OFF = 0L;

  // Sentinel owners for RTLD_NEXT / RTLD_DEFAULT: distinct real
  // allocations whose identity (never their contents or span) is the
  // handle; dlsym translates them back to the C sentinel values.
  private static final NativeSegment RTLD_NEXT_OWNER = new NativeSegment(HANDLE_BYTES);
  private static final NativeSegment RTLD_DEFAULT_OWNER = new NativeSegment(HANDLE_BYTES);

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
    if (!PosixDlOps.class.getModule().isNativeAccessEnabled()) {
      throw new IllegalStateException(
          "REFUSED: PosixDlOps requires JVM native access for this module"
              + " (--enable-native-access=ALL-UNNAMED); refusing to bind the loader"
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
          "REFUSED: PosixDlOps boundLibrary requires the native profile");
    }
    return binding.library;
  }

  /**
   * True exactly for an approved library request: an exact
   * {@link #APPROVED_LIBRARIES} basename, or an exact absolute path
   * from the pinned {@link PosixLibcLookup} provider lists. Every
   * other string — relative paths, {@code ..}, home-relative paths,
   * and unpinned absolute paths — is refused. Pure shape predicate
   * over its argument. Package-private.
   */
  static boolean isApprovedLibrary(String path) {
    if (path == null || path.isEmpty()) {
      return false;
    }
    if (APPROVED_LIBRARIES.contains(path)) {
      return true;
    }
    if (!path.startsWith("/")) {
      return false;
    }
    return PosixLibcLookup.dlopenCandidates().contains(path)
        || PosixLibcLookup.candidates().contains(path);
  }

  /**
   * The pinned absolute providers for an approved request, in listed
   * order. An approved basename maps to every absolute row of
   * {@link PosixLibcLookup#dlopenCandidates()} then
   * {@link PosixLibcLookup#candidates()} whose basename matches
   * exactly — the bare soname itself is never passed to the loader,
   * so no loader-search directory can shadow the pinned provider.
   * An approved absolute path maps to itself alone. Anything else
   * maps to the empty list (fail closed, no loader call).
   * Package-private.
   */
  static List<String> pinnedPathsFor(String path) {
    if (path == null || path.isEmpty()) {
      return List.of();
    }
    if (APPROVED_LIBRARIES.contains(path)) {
      List<String> out = new ArrayList<>();
      List<String> pool = new ArrayList<>(PosixLibcLookup.dlopenCandidates());
      for (String row : PosixLibcLookup.candidates()) {
        if (!pool.contains(row)) {
          pool.add(row);
        }
      }
      for (String row : pool) {
        int slash = row.lastIndexOf('/');
        if (slash >= 0 && row.substring(slash + 1).equals(path) && !out.contains(row)) {
          out.add(row);
        }
      }
      return List.copyOf(out);
    }
    return isApprovedLibrary(path) ? List.of(path) : List.of();
  }

  /** True exactly for an {@link #APPROVED_SYMBOLS} name. Package-private. */
  static boolean isApprovedSymbol(String name) {
    return name != null && APPROVED_SYMBOLS.contains(name);
  }

  /**
   * True exactly for a {@code dlopen} flag word built solely from the
   * pinned unix constructors for {@code osName}: at most one of
   * {@code RTLD_LAZY} (1) / {@code RTLD_NOW} (2), optionally one
   * visibility bit — {@code RTLD_LOCAL} (Linux 0, Darwin 4) xor
   * {@code RTLD_GLOBAL} (Linux 0x100, Darwin 0x8). Zero (neither
   * constructor listed) is the C default and is approved. Every
   * other bit ({@code NODELETE}, {@code NOLOAD}, {@code DEEPBIND},
   * …) or an unknown OS refuses. Package-private.
   */
  static boolean isApprovedFlags(int flags, String osName) {
    if (flags < 0) {
      return false;
    }
    boolean darwin = PosixLibcLookup.isDarwinOs(osName);
    if (!darwin && !PosixLibcLookup.isLinuxOs(osName)) {
      return false;
    }
    int local = darwin ? 0x4 : 0;
    int global = darwin ? 0x8 : 0x100;
    int allowed = 0x1 | 0x2 | local | global;
    if ((flags & ~allowed) != 0) {
      return false;
    }
    if ((flags & 0x1) != 0 && (flags & 0x2) != 0) {
      return false;
    }
    boolean hasLocal = local != 0 && (flags & local) != 0;
    boolean hasGlobal = (flags & global) != 0;
    return !(hasLocal && hasGlobal);
  }

  /** C {@code RTLD_NEXT} sentinel value for an {@code os.name} probe. Package-private. */
  static long rtldNextValueFor(String osName) {
    // glibc and Darwin both define RTLD_NEXT as (void *)-1.
    return PosixLibcLookup.isDarwinOs(osName) || PosixLibcLookup.isLinuxOs(osName) ? -1L : 0L;
  }

  /** C {@code RTLD_DEFAULT} sentinel value for an {@code os.name} probe. Package-private. */
  static long rtldDefaultValueFor(String osName) {
    if (PosixLibcLookup.isDarwinOs(osName)) {
      return -2L;
    }
    if (PosixLibcLookup.isLinuxOs(osName)) {
      return 0L;
    }
    return 0L;
  }

  /** The C sentinel a registered sentinel owner stands for on this OS. */
  private static MemorySegment sentinelSegment(NativeSegment owner, String op) {
    String os = System.getProperty("os.name", "");
    if (owner == RTLD_NEXT_OWNER) {
      long value = rtldNextValueFor(os);
      if (value == 0L && !PosixLibcLookup.isLinuxOs(os) && !PosixLibcLookup.isDarwinOs(os)) {
        throw refuse(op, "RTLD_NEXT is not defined on this profile");
      }
      return MemorySegment.ofAddress(value);
    }
    if (owner == RTLD_DEFAULT_OWNER) {
      return MemorySegment.ofAddress(rtldDefaultValueFor(os));
    }
    throw new AssertionError("PosixDlOps sentinelSegment on a non-sentinel owner");
  }

  /** Cold structural refusal with the stable {@code REFUSED:} prefix. */
  private static IllegalStateException refuse(String facade, String detail) {
    return new IllegalStateException("REFUSED: PosixDlOps " + facade + " " + detail);
  }

  private static void requireProfile(String facade) {
    if (nativeBinding == null && PosixFdOps.isNativeProfile()) selectNativeProfile();
    if (nativeBinding == null) {
      throw refuse(facade, "requires the native profile; pure profile has no loader binding");
    }
  }

  // ---- unsafe legs (run on the calling carrier, exactly like C unsafe) ----

  /**
   * {@code __hsunix_rtldNext()}: the {@code RTLD_NEXT} sentinel as a
   * registered opaque owner Addr. Pure identity, no profile or
   * downcall needed (the pinned C helper is a constant return).
   */
  public static Addr rtldNext() {
    return Addr.nativeAddr(RTLD_NEXT_OWNER, 0L);
  }

  /**
   * {@code __hsunix_rtldDefault()}: the {@code RTLD_DEFAULT} sentinel
   * as a registered opaque owner Addr. Pure identity, like
   * {@link #rtldNext()}; on a profile without RTLD_DEFAULT the pinned
   * C helper reduces to NULL, which {@code dlsym} resolves from the
   * sentinel value for this OS.
   */
  public static Addr rtldDefault() {
    return Addr.nativeAddr(RTLD_DEFAULT_OWNER, 0L);
  }

  /**
   * {@code dlerror()}: returns and clears this fiber's captured error
   * text when a failed safe/unsafe operation on the actual operating
   * thread stored it; otherwise calls the real C {@code dlerror} on
   * the calling thread, copying a non-NULL answer into a fresh owned
   * segment. C NULL answers {@link Addr#nullAddr()}.
   */
  public static Addr dlerror(Fiber fiber) {
    if (fiber == null) {
      throw new NullPointerException("PosixDlOps fiber");
    }
    requireProfile("dlerror");
    synchronized (LAST_ERROR) {
      Addr stored = LAST_ERROR.remove(fiber);
      if (stored != null) {
        return stored;
      }
    }
    MemorySegment text = callDlerror();
    if (text == null || text.address() == 0L) {
      return Addr.nullAddr();
    }
    Addr copied = copyBounded(text, "dlerror");
    return copied == null ? Addr.nullAddr() : copied;
  }

  /**
   * {@code dlsym(handle, symbol)}: resolves an {@link #APPROVED_SYMBOLS}
   * name in a registered handle (or {@code RTLD_NEXT} /
   * {@code RTLD_DEFAULT} / C-NULL global search) and answers a
   * zero-filled read-only token Addr — the real address is kept
   * server-side in {@link #SYMBOLS} and never handed out, so the
   * label is not dereferenceable native memory and is never a
   * registered dlopen handle (passing it to {@code dlclose} refuses
   * structurally). Any other symbol name is an ordinary NULL
   * failure with the refusal captured, no downcall. C NULL likewise
   * answers {@link Addr#nullAddr()} with the {@code dlerror} text
   * captured on this thread into fiber-owned state (stale C text is
   * drained before the lookup). A forged handle (guest-allocated,
   * offset, or unregistered owner) refuses before any downcall.
   */
  public static Addr dlsym(Fiber fiber, Addr handle, Addr symbol) {
    if (fiber == null) {
      throw new NullPointerException("PosixDlOps fiber");
    }
    requireProfile("dlsym");

    if (symbol == null || (symbol.profile() == Addr.Profile.PURE && symbol.token == 0L)) {
      // C dlsym(handle, NULL) answers NULL with dlerror text, like any
      // other failed lookup — an ordinary failure, never a fault.
      callDlerrorQuietly();
      captureText(fiber, "dlsym: NULL symbol refused");
      DeviceErrno.set(DeviceErrno.EINVAL);
      return Addr.nullAddr();
    }
    String name = decodeGuestCString(symbol, "dlsym", "symbol");
    if (!isApprovedSymbol(name)) {
      callDlerrorQuietly();
      captureText(fiber, "dlsym: symbol not approved: " + name);
      DeviceErrno.set(DeviceErrno.EINVAL);
      return Addr.nullAddr();
    }
    callDlerrorQuietly();
    MemorySegment result;
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment cName = arena.allocateFrom(name, StandardCharsets.UTF_8);
      // Keep the handle live from resolution until the lookup completes.
      synchronized (LIVE) {
        result = invokeDlsym(resolveHandle(handle, true, "dlsym"), cName);
      }
    }
    if (result == null || result.address() == 0L) {
      captureDlerror(fiber, "dlsym: symbol not found: " + name);
      return Addr.nullAddr();
    }
    NativeSegment token = NativeSegment.readOnlyBytes(new byte[(int) HANDLE_BYTES]);
    synchronized (SYMBOLS) {
      SYMBOLS.put(token, result.asReadOnly());
    }
    return Addr.nativeAddr(token, 0L);
  }

  /**
   * The registered libc segment for a guest handle Addr. With
   * {@code allowSentinel}, the RTLD sentinel owners and the C-NULL
   * global-search handle resolve too (dlsym only); otherwise only a
   * live registered handle resolves (dlclose). Every other shape
   * refuses structurally.
   */
  private static MemorySegment resolveHandle(Addr handle, boolean allowSentinel, String op) {
    if (handle == null) {
      throw refuse(op, "with null Addr handle");
    }
    if (handle.profile() == Addr.Profile.PURE && handle.token == 0L) {
      if (allowSentinel) {
        return MemorySegment.NULL;
      }
      throw refuse(op, "with null handle; only a registered dlopen handle may be closed");
    }
    if (handle.profile() != Addr.Profile.NATIVE
        || !(handle.owner instanceof NativeSegment seg)) {
      throw refuse(op, "handle is not a registered dlopen handle Addr");
    }
    if (handle.token != 0L) {
      throw refuse(op, "handle offset " + handle.token + " is not the handle origin");
    }
    if (seg == RTLD_NEXT_OWNER || seg == RTLD_DEFAULT_OWNER) {
      if (!allowSentinel) {
        throw refuse(op, "with an RTLD sentinel handle; sentinels cannot be closed");
      }
      return sentinelSegment(seg, op);
    }
    if (seg.isClosed()) {
      throw refuse(op, "handle owner closed");
    }
    synchronized (SYMBOLS) {
      if (SYMBOLS.containsKey(seg)) {
        throw refuse(op, "symbol token is not a dlopen handle");
      }
    }
    MemorySegment libc;
    synchronized (LIVE) {
      libc = LIVE.get(seg);
    }
    if (libc == null) {
      throw refuse(op, "handle is unknown or already closed");
    }
    return libc;
  }

  /** Lease one registered handle span (pins the owner until settle). */
  private static NativeOpLease leaseHandle(Addr handle, String op) {
    resolveHandle(handle, false, op);
    return NativeOpLease.acquireSpan(handle, HANDLE_BYTES);
  }

  // ---- safe legs (queue on the safe-io lane; never inline) ----

  /**
   * Safe {@code dlopen(path, flags)} leg: queue only. The path bytes
   * are decoded and copied on the capability; only an approved
   * library (see {@link #isApprovedLibrary}) ever reaches the worker
   * loader call. Returns {@link Abi#BLOCK} (parked; the opaque handle
   * Addr, or {@link Addr#nullAddr()} on any failure, is staged in ref
   * handoff slot 0 even on -1), or {@link Abi#FAULT} (structural
   * refusal before any park). An unapproved or NULL path is an
   * ordinary failure: -1 with {@code EINVAL} in the device cell and
   * the reason captured on the worker into fiber-owned state.
   */
  public static int dlopenSafe(Fiber fiber, Addr path, long flags) {
    if (fiber == null) {
      throw new NullPointerException("PosixDlOps fiber");
    }
    if (nativeBinding == null && PosixFdOps.isNativeProfile()) selectNativeProfile();
    if (nativeBinding == null) {
      return fiber.fault(refuse("dlopenSafe", "requires the native profile").getMessage());
    }
    if (flags != (int) flags) {
      return fiber.fault(refuse("dlopenSafe", "flags " + flags + " outside the int32 lane")
          .getMessage());
    }
    String text;
    try {
      text = decodeGuestCStringAllowNull(path, "dlopenSafe");
    } catch (IllegalStateException e) {
      return fiber.fault(e.getMessage());
    }
    return SafeIoOps.submitNative(fiber, new DlOpenJob(fiber, text, (int) flags));
  }

  /**
   * Safe {@code dlclose(handle)} leg: queue only. Accepts exactly a
   * live registered handle at offset 0 (leased before submit); a
   * forged, sentinel, or NULL handle faults before any park. A
   * handle a successful close already retired — sequentially or by
   * a racing concurrent close that won first — is the ordinary C
   * failure instead: parked, then -1 with {@code EINVAL} and the
   * reason captured, never a fault and never a second downcall.
   * Returns {@link Abi#BLOCK} (parked; int32 result in
   * {@code w[0]} at owner apply, 0 or -1 with the captured errno),
   * or {@link Abi#FAULT}. Success unregisters and records the owner
   * closed on the worker; failure keeps the handle live, exactly
   * like C.
   */
  public static int dlcloseSafe(Fiber fiber, Addr handle) {
    if (fiber == null) {
      throw new NullPointerException("PosixDlOps fiber");
    }
    if (nativeBinding == null && PosixFdOps.isNativeProfile()) selectNativeProfile();
    if (nativeBinding == null) {
      return fiber.fault(refuse("dlcloseSafe", "requires the native profile").getMessage());
    }
    NativeOpLease lease = null;
    boolean preClosed = false;
    try {
      lease = leaseHandle(handle, "dlcloseSafe");
    } catch (IllegalStateException e) {
      if (!isClosedHandle(handle)) {
        return fiber.fault(e.getMessage());
      }
      preClosed = true;
    }
    return SafeIoOps.submitNative(fiber, new DlCloseJob(fiber, handle, lease, preClosed));
  }

  /** True exactly for a token-0 native handle owner already retired by a successful close. */
  private static boolean isClosedHandle(Addr handle) {
    if (handle == null
        || handle.profile() != Addr.Profile.NATIVE
        || !(handle.owner instanceof NativeSegment seg)
        || handle.token != 0L) {
      return false;
    }
    synchronized (CLOSED) {
      return CLOSED.contains(seg);
    }
  }

  /**
   * {@code dlopen} worker job. Holds the submitting fiber only as
   * the {@link #LAST_ERROR} identity key; it never reads or writes
   * fiber fields. {@code resultAddr} is always non-Java-null.
   */
  static final class DlOpenJob implements SafeIoOps.NativeJob {
    private final Fiber fiber;
    private final String pathText;
    private final int flags;
    private volatile Addr result = Addr.nullAddr();

    DlOpenJob(Fiber fiber, String pathText, int flags) {
      this.fiber = fiber;
      this.pathText = pathText;
      this.flags = flags;
    }

    @Override
    public long run() {
      if (pathText == null) {
        captureText(fiber, "dlopen: NULL path refused (no main-program handle)");
        DeviceErrno.set(DeviceErrno.EINVAL);
        return -1L;
      }
      if (!isApprovedLibrary(pathText)) {
        // Drain any stale C dlerror state on this worker thread, then
        // record this leg's own refusal reason. No loader call runs.
        callDlerrorQuietly();
        captureText(fiber, "dlopen: library not approved: " + pathText);
        DeviceErrno.set(DeviceErrno.EINVAL);
        return -1L;
      }
      if (!isApprovedFlags(flags, System.getProperty("os.name", ""))) {
        callDlerrorQuietly();
        captureText(fiber, "dlopen: flags not approved: " + flags);
        DeviceErrno.set(DeviceErrno.EINVAL);
        return -1L;
      }
      List<String> pinned = pinnedPathsFor(pathText);
      if (pinned.isEmpty()) {
        callDlerrorQuietly();
        captureText(fiber, "dlopen: no pinned absolute provider for: " + pathText);
        DeviceErrno.set(DeviceErrno.EINVAL);
        return -1L;
      }
      callDlerrorQuietly();
      MemorySegment handleSeg = null;
      for (int i = 0; i < pinned.size(); i++) {
        try (Arena arena = Arena.ofConfined()) {
          MemorySegment cPath = arena.allocateFrom(pinned.get(i), StandardCharsets.UTF_8);
          handleSeg = invokeDlopen(cPath, flags);
        }
        if (handleSeg != null && handleSeg.address() != 0L) {
          break;
        }
        if (i + 1 < pinned.size()) {
          callDlerrorQuietly();
        }
      }
      if (handleSeg == null || handleSeg.address() == 0L) {
        captureDlerror(fiber, "dlopen: " + pathText);
        int captured = capturedErrno();
        DeviceErrno.set(captured != 0 ? captured : DeviceErrno.EIO);
        return -1L;
      }
      // A dlopen handle has no accessible storage. Expose an opaque token
      // and keep the native handle exclusively in the registry.
      NativeSegment owner = NativeSegment.readOnlyBytes(new byte[(int) HANDLE_BYTES]);
      Addr guest = Addr.nativeAddr(owner, 0L);
      synchronized (LIVE) {
        LIVE.put(owner, handleSeg);
      }
      result = guest;
      return 0L;
    }

    @Override
    public Addr resultAddr() {
      return result;
    }
  }

  /**
   * {@code dlclose} worker job; unregisters and records the owner
   * closed only on C success. A racing loser (handle retired after
   * its submit-time lease) or a pre-closed handle answers ordinary
   * -1/{@code EINVAL} with captured text — the resolution refusal
   * never escapes the worker as a fiber fault.
   */
  static final class DlCloseJob implements SafeIoOps.NativeJob {
    private final Fiber fiber;
    private final Addr handle;
    private final NativeOpLease lease;
    private final boolean preClosed;

    DlCloseJob(Fiber fiber, Addr handle, NativeOpLease lease, boolean preClosed) {
      this.fiber = fiber;
      this.handle = handle;
      this.lease = lease;
      this.preClosed = preClosed;
    }

    @Override
    public long run() {
      if (preClosed) {
        captureText(fiber, "dlclose: handle already closed");
        DeviceErrno.set(DeviceErrno.EINVAL);
        return -1L;
      }
      int rc;
      boolean missing;
      synchronized (LIVE) {
        MemorySegment libc = null;
        missing = false;
        try {
          libc = resolveHandle(handle, false, "dlclose");
        } catch (IllegalStateException refused) {
          missing = true;
        }
        rc = missing ? -1 : invokeDlclose(libc);
        if (rc == 0) {
          NativeSegment owner = (NativeSegment) handle.owner;
          LIVE.remove(owner);
          synchronized (CLOSED) {
            CLOSED.add(owner);
          }
        }
      }
      if (missing) {
        captureText(fiber, "dlclose: handle already closed");
        DeviceErrno.set(DeviceErrno.EINVAL);
        return -1L;
      }
      if (rc != 0) {
        int captured = capturedErrno();
        captureDlerror(fiber, "dlclose");
        DeviceErrno.set(captured != 0 ? captured : DeviceErrno.EIO);
        return -1L;
      }
      return 0L;
    }

    @Override
    public void release() {
      if (lease != null) {
        lease.release();
      }
    }
  }

  // ---- FFM binding (explicit native profile, all-or-nothing) ----

  @SuppressWarnings("restricted")
  private static Binding bind() {
    List<String> candidates = PosixLibcLookup.dlopenCandidates();
    if (candidates.isEmpty()) {
      throw new IllegalStateException(
          "REFUSED: PosixDlOps has no pinned loader provider for os.name="
              + System.getProperty("os.name", ""));
    }
    String failure = "";
    for (String path : candidates) {
      SymbolLookup lookup;
      try {
        lookup = SymbolLookup.libraryLookup(path, Arena.global());
      } catch (IllegalCallerException e) {
        throw new IllegalStateException(
            "REFUSED: PosixDlOps native-profile selection denied: JVM native"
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
        "PosixDlOps native-profile selection failed: no frozen provider"
            + " resolved all " + TABLE.size() + " symbols:" + failure);
  }

  private static FunctionDescriptor descriptor(int index) {
    return switch (index) {
      case DLOPEN -> FunctionDescriptor.of(
          ValueLayout.ADDRESS, ValueLayout.ADDRESS, ValueLayout.JAVA_INT);
      case DLSYM -> FunctionDescriptor.of(
          ValueLayout.ADDRESS, ValueLayout.ADDRESS, ValueLayout.ADDRESS);
      case DLERROR -> FunctionDescriptor.of(ValueLayout.ADDRESS);
      case DLCLOSE -> FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS);
      default -> throw new AssertionError("PosixDlOps bad dispatch index " + index);
    };
  }

  private static MethodHandle handle(int index, String facade) {
    Binding binding = nativeBinding;
    if (binding == null) {
      throw refuse(facade, "requires the native profile; pure profile has no loader binding");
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
      return Linker.nativeLinker().downcallHandle(binding.addresses[index], descriptor(index),
          Linker.Option.captureCallState("errno"));
    } catch (IllegalCallerException e) {
      throw new IllegalStateException(
          "REFUSED: PosixDlOps native-profile selection denied while linking "
              + name + ": " + e, e);
    } catch (RuntimeException e) {
      throw new IllegalStateException(
          "PosixDlOps downcall linking failed: " + name + ": " + e, e);
    }
  }

  private static IllegalStateException failed(String symbol, Throwable cause) {
    return new IllegalStateException(
        "REFUSED: PosixDlOps downcall failed: " + symbol + ": " + cause, cause);
  }

  private static int capturedErrno() {
    return ERRNO_STATE.get().get(ValueLayout.JAVA_INT, ERRNO_OFF);
  }

  private static MemorySegment invokeDlopen(MemorySegment path, int flags) {
    try {
      return (MemorySegment) handle(DLOPEN, "dlopenSafe").invokeExact(ERRNO_STATE.get(), path, flags);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      throw failed("dlopen", e);
    } catch (Throwable t) {
      if (t instanceof IllegalStateException refused
          && refused.getMessage() != null && refused.getMessage().startsWith("REFUSED:")) {
        throw refused;
      }
      throw failed("dlopen", t);
    }
  }

  private static MemorySegment invokeDlsym(MemorySegment handleSeg, MemorySegment name) {
    try {
      return (MemorySegment) handle(DLSYM, "dlsym").invokeExact(ERRNO_STATE.get(), handleSeg, name);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      throw failed("dlsym", e);
    } catch (Throwable t) {
      if (t instanceof IllegalStateException refused
          && refused.getMessage() != null && refused.getMessage().startsWith("REFUSED:")) {
        throw refused;
      }
      throw failed("dlsym", t);
    }
  }

  private static int invokeDlclose(MemorySegment handleSeg) {
    try {
      return (int) handle(DLCLOSE, "dlcloseSafe").invokeExact(ERRNO_STATE.get(), handleSeg);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      throw failed("dlclose", e);
    } catch (Throwable t) {
      if (t instanceof IllegalStateException refused
          && refused.getMessage() != null && refused.getMessage().startsWith("REFUSED:")) {
        throw refused;
      }
      throw failed("dlclose", t);
    }
  }

  /** Real C {@code dlerror} on the calling thread; null when C answers NULL. */
  private static MemorySegment callDlerror() {
    try {
      MemorySegment text = (MemorySegment) handle(DLERROR, "dlerror")
          .invokeExact(ERRNO_STATE.get());
      return (text == null || text.address() == 0L) ? null : text;
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      throw failed("dlerror", e);
    } catch (Throwable t) {
      if (t instanceof IllegalStateException refused
          && refused.getMessage() != null && refused.getMessage().startsWith("REFUSED:")) {
        throw refused;
      }
      throw failed("dlerror", t);
    }
  }

  private static void callDlerrorQuietly() {
    try {
      callDlerror();
    } catch (RuntimeException ignored) {
      // Draining stale state is best-effort beside the recorded refusal.
    }
  }

  // ---- dlerror capture / guest string bridging ----

  /**
   * Capture {@code dlerror} on the current (actual operating) thread
   * into fiber-owned state: copy bounded, store, or clear when C
   * answers NULL (keeping {@code fallback} only in that case, since
   * some loader failures leave no C text).
   */
  private static void captureDlerror(Fiber fiber, String fallback) {
    MemorySegment text = callDlerror();
    Addr copied = text == null ? null : copyBounded(text, "dlerror capture");
    if (copied == null) {
      captureText(fiber, fallback);
      return;
    }
    synchronized (LAST_ERROR) {
      LAST_ERROR.put(fiber, copied);
    }
  }

  /** Store a locally-owned refusal string as this fiber's dlerror text. */
  private static void captureText(Fiber fiber, String message) {
    Addr copied = copyText(message);
    synchronized (LAST_ERROR) {
      LAST_ERROR.put(fiber, copied);
    }
  }

  /**
   * Copy a Java string into a fresh owned NUL-terminated segment
   * Addr. The copy is an automatic-scope read-only owner
   * ({@link NativeSegment#readOnlyBytes}): guest stores fail closed
   * through the FFM read-only guard, manual close refuses by
   * design, and the storage is reclaimed once the guest drops the
   * {@code Addr} — no shared-arena segment leaks per capture, and
   * overwriting {@link #LAST_ERROR} needs no explicit free.
   */
  private static Addr copyText(String message) {
    byte[] bytes = message.getBytes(StandardCharsets.UTF_8);
    long len = Math.min(bytes.length, MAX_DLERROR);
    byte[] copy = new byte[(int) len + 1];
    System.arraycopy(bytes, 0, copy, 0, (int) len);
    return NativeSegment.readOnlyBytes(copy).addr(0L);
  }

  /**
   * Bounded copy of a libc-owned C string into a fresh owned segment;
   * null (not an exception) when no NUL occurs within
   * {@link #MAX_DLERROR} bytes, so capture sites can fall back.
   */
  @SuppressWarnings("restricted")
  private static Addr copyBounded(MemorySegment text, String what) {
    MemorySegment view = text.reinterpret(MAX_DLERROR);
    long len = -1L;
    for (long i = 0L; i < MAX_DLERROR; i++) {
      if (view.get(ValueLayout.JAVA_BYTE, i) == 0) {
        len = i;
        break;
      }
    }
    if (len < 0L) {
      return null;
    }
    byte[] copy = new byte[(int) len + 1];
    for (long i = 0L; i < len; i++) {
      copy[(int) i] = view.get(ValueLayout.JAVA_BYTE, i);
    }
    return NativeSegment.readOnlyBytes(copy).addr(0L);
  }

  /** Decode a required guest C string; structural refusal on any bad shape. */
  private static String decodeGuestCString(Addr a, String op, String what) {
    if (a == null) {
      throw refuse(op, "with null Addr " + what);
    }
    if (a.profile() == Addr.Profile.PURE && a.token == 0L) {
      throw refuse(op, "with C-NULL " + what);
    }
    try {
      return CStringOps.decodeCString(a);
    } catch (RuntimeException e) {
      throw refuse(op, what + " is not a decodable C string: " + e.getMessage());
    }
  }

  /** Decode an optional guest C string; C-NULL (or Java null) answers null. */
  private static String decodeGuestCStringAllowNull(Addr a, String op) {
    if (a == null || (a.profile() == Addr.Profile.PURE && a.token == 0L)) {
      return null;
    }
    return decodeGuestCString(a, op, "path");
  }
}
