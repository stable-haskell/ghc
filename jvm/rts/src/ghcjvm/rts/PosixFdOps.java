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
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * FFI-A POSIX fd operations (Goal 0024): narrow libc lanes for the Hello205
 * {@code read}/{@code lseek}/{@code close}/{@code dup}/{@code dup2}/
 * {@code ftruncate} foreign rows.
 *
 * <p>Each method is one synchronous libc call through the pinned JDK Foreign
 * Function &amp; Memory API (INV-FFI-001): no JNI, no {@code Unsafe}, no
 * private APIs, no generated shim. Binding discipline follows
 * {@link NativeMath}: explicit {@code libraryLookup} against frozen absolute
 * paths only (no {@code defaultLookup}, no loader search), a fail-closed
 * native-access gate, one-way idempotent profile selection, and downcalls
 * with errno capture as the only {@link Linker.Option} (no {@code critical}:
 * {@code read} may block, exactly like C).
 *
 * <p>Covered JSTG rows (205-corpus census, exact labels, no prefix rule):
 * <ul>
 *   <li>{@code capi} {@code read}, safe {@code ...ZC22...ZCread} and unsafe
 *   {@code ...ZC23...ZCread}: {@code (int32,addr,word64,void#)->int64}.</li>
 *   <li>{@code capi} {@code lseek}, unsafe {@code ...ZC19...ZClseek} only
 *   (no safe variant in the corpus):
 *   {@code (int32,int64,int32,void#)->int64}.</li>
 *   <li>{@code ccall} {@code close}/{@code dup}/{@code dup2}, unsafe,
 *   {@code (int32..)->int32}; {@code ccall __hscore_ftruncate}, unsafe,
 *   {@code (int32,int64,void#)->int32} (the label is the {@code __hscore_}
 *   wrapper, HsBase.h:281, which calls {@code ftruncate(2)}).</li>
 *   <li>w284 {@code fsync} row: {@code c_fsync} ({@code (int32,void#)->int32}),
 *   the {@code hFlush} FileHandle leg ({@code doFlush} syncs after the
 *   buffered write drain); see {@link #fsync(long)}.</li>
 *   <li>W250 {@code open} row: {@code ccall __hscore_open}, safe and
 *   interruptible, {@code (addr,int32,word32,void#)->int32} (the label is
 *   the {@code __hscore_} wrapper, HsBase.h, which calls {@code
 *   open(2)}).</li>
 *   <li>W250 {@code fcntl} rows: {@code capi} wrappers {@code
 *   ...ZC17...ZCfcntl} ({@code (int32,int32,void#)->int32}, read),
 *   {@code ...ZC16...ZCfcntl} ({@code (int32,int32,int64,void#)->int32},
 *   write) and {@code ...ZC15...ZCfcntl}
 *   ({@code (int32,int32,addr,void#)->int32}, the classic
 *   {@code c_fcntl_lock} flock-pointer form over {@link #fcntlAddr}),
 *   plus the nullary {@code __hscore_f_getfl}/{@code
 *   __hscore_f_setfl} command consts and the {@code __hscore_o_*}
 *   open-flag consts. See Note [W250 Fcntl Open] below.</li>
 * <li>W253 OFD-lock row: the {@code capi interruptible} wrapper {@code
 *   ...LinuxOFDZCfcntl} ({@code (int32,int32,addr,void#)->int32}, the
 *   {@code F_OFD_SETLK}/{@code F_OFD_SETLKW} whole-file lock, the {@code
 *   F_OFD_GETLK} query, and the {@code F_UNLCK} release over the guest
 *   {@code struct flock} storage), plus the ZC15 {@code c_fcntl_lock}
 *   POSIX row routed through the same shared {@link #fcntlOfdLock} API.
 *   The guest layout and lock-type values follow the command vocabulary
 *   (Darwin or Linux), never the JVM host. See Note [W253 OFD File
 *   Locking] below.</li>
 * <li>W254 timer/wakeup/errno rows: the direct {@code ccall unsafe}
 *   setters {@code setTimerManagerControlFd} and {@code
 *   setIOManagerWakeupFd} ({@code (int32,void#)->[]} each) and {@code
 *   __hscore_set_errno} ({@code (int32,void#)->[]}). See Note [W254
 *   Timer Wakeup Errno] below.</li>
 * <li>W257 fd/fcntl/dup row: the unified {@code c_fcntl} command
 *   dispatcher ({@code F_DUPFD}/{@code F_GETFD}/{@code F_SETFD}/
 *   {@code F_GETFL}/{@code F_SETFL}, fail-closed with {@code EINVAL}
 *   on unknown commands), the {@code dup}/{@code dup2} alias legs,
 *   the direct libc {@code isatty(2)} probe, and the {@code lseek64}
 *   alias over the 64-bit {@code lseek} handle. See Note [W257 Fcntl
 *   Dup Tty Seek] below.</li>
 * </ul>
 *
 * <p>Note [W250 Fcntl Open]
 *
 * <p>The {@code setNonBlockingFD} chain ({@code c_fcntl_read}/{@code
 * c_fcntl_write} over {@code F_GETFL}/{@code F_SETFL} with {@code
 * O_NONBLOCK}) runs on real kernel flags: {@link #fcntlRead} and {@link
 * #fcntlWrite} are direct {@code fcntl(2)} downcalls (errno captured on
 * {@code -1}, like C), and {@link #open} is a direct {@code open(2)}
 * downcall whose success is mirror-committed ({@code noteOpened}) under
 * the owned lifecycle lock exactly like {@code dup}/{@code dup2}. The
 * command and flag consts are pinned per-OS values (the {@code f_}
 * commands agree on Darwin and Linux; the {@code o_} flags ride the same
 * {@code PosixSignalOps} pins the interpreter path uses).
 *
 * <p>Both admitted {@code open} shapes (safe, interruptible) execute
 * synchronously on the capability, exactly like the generic {@code
 * MallocOps.invokeForeign} downcall path, which never parks: a slow open
 * (NFS, FUSE, FIFO rendezvous) holds the capability until the kernel
 * answers, and async exceptions are delivered at scheduler safe points. A
 * worker-pool offload (the {@code SafeIoOps} shape) remains future work
 * if slow-open blocking is ever demonstrated on this backend.
 * Safe and unsafe {@code read} share this implementation (the
 * {@code fdReady} precedent): the capability-release distinction of safe
 * calls lives in the emitter, not here.
 *
 * <p>Descriptor rule: every C-string/pointer/count storage argument is an
 * owned {@link Addr} reusing the frozen physical REF route. The
 * {@code read} buffer must be a NATIVE {@code Addr} with a live owner and
 * {@code offset + count} inside the segment (unsigned); anything else
 * (STATIC, PURE, null, closed owner, overrun) refuses loudly before any
 * syscall. The buffer is an output: read-only targets and output spans
 * intersecting a registered lifted cell refuse before any syscall (with
 * target bytes preserved and errno untouched); read-only storage stays
 * legal wherever a lane only reads it. Raw scalar addresses are forbidden
 * for storage. FD, size, offset, and whence stay scalar ({@code long}
 * lanes carrying the int32 / int64 JSTG reps; out-of-{@code int}
 * fd/whence values refuse rather than truncate, since codegen can only
 * produce the int32 lane).
 *
 * <p>Errno: every method sets the {@link DeviceErrno} cell exactly like C
 * sets {@code errno}, read from the downcall's captured call state, and
 * only when the return value reports failure ({@code -1}, or nonzero for
 * {@code close}/{@code ftruncate}); success preserves the cell. No errno
 * is invented: unvalidated-argument refusals throw before any capture.
 *
 * <p>{@code close} on an stdio fd really closes it, like C; the Haskell
 * program owns its fds. {@link PosixFdTable} mirrors outcomes for the
 * coordinator's closed-bit wiring into the existing fd helpers.
 *
 * <p>Note [W253 OFD File Locking]
 *
 * <p>The {@code GHC.Internal.IO.Handle.Lock.LinuxOFD} {@code lockImpl} /
 * {@code unlockImpl} path (the {@code F_OFD_SETLK} / {@code F_OFD_SETLKW}
 * whole-file lock, the {@code F_OFD_GETLK} query, and the {@code F_UNLCK}
 * release) runs as an emulated in-process OFD registry in this backend,
 * never as a kernel {@code fcntl(2)} downcall:
 * <ul>
 * <li>The guest {@code struct flock} bytes follow the <em>guest</em>
 * command vocabulary, selected by the {@code cmd} value (the pinned
 * frontend is Darwin: its {@code #{poke struct flock, ...}} offsets are
 * {@code l_start} i64 at 0, {@code l_len} i64 at 8, {@code l_pid} i32
 * at 16, {@code l_type} u16 at 20, {@code l_whence} u16 at 22, 24 bytes
 * total, with Darwin lock types {@code F_RDLCK}=1/{@code F_UNLCK}=2/
 * {@code F_WRLCK}=3 and OFD commands 90/91/92, verified against the
 * current macOS SDK {@code sys/fcntl.h}; a Linux guest instead bakes
 * {@code l_type} at 0, {@code l_whence} at 2, {@code l_start} at 8,
 * {@code l_len} at 16, {@code l_pid} at 24, 32 bytes, lock types
 * {@code F_RDLCK}=0/{@code F_WRLCK}=1/{@code F_UNLCK}=2, OFD commands
 * 36/37/38). <em>Conversion:</em> the command selects the layout, guest
 * lock types are canonicalized on input and converted back on the
 * {@code GETLK} output writeback (field-wise at the guest offsets, so
 * the output alignment needs no base-alignment assumption beyond the
 * 8-byte struct alignment rule below); the set forms never write the
 * buffer. This call is never a kernel downcall, so the shared registry
 * answers for both vocabularies in-process (POSIX via this shared API
 * inherits the per-description OFD conflict semantics documented on
 * {@link #fcntlOfdLock}; classic per-process POSIX lock merging is not
 * reproduced).</li>
 * <li>Conflict identity is the kernel-authoritative {@code (dev, ino)}
 * pair read via {@code PosixTermOps.fstat} plus the canonical {@code
 * PosixStatFieldsOps} offsets (identity-grade only: equality, never
 * resource routing). Two descriptions of one file conflict exactly
 * like kernel OFD locks (exclusive conflicts with anything, shared
 * only with exclusive); re-locking one fd converts its hold, matching
 * the kernel's same-description replace. Ranges other than whole-file
 * ({@code l_start}/{@code l_len} nonzero) or a non-{@code SEEK_SET}
 * whence refuse with {@code EINVAL}: the emulation is whole-file,
 * like every {@code LinuxOFD} call site, and says so loudly instead
 * of silently coercing.</li>
 * <li>The registry is deliberately SEPARATE from the {@code
 * PosixFdTable} FD-path lock table (the {@code lockFile}/{@code
 * unlockFile} row the {@code openFile} path takes): natively those are
 * independent layers (in-process table vs kernel OFD state), so an
 * OFD exclusive must not falsely conflict with the FD-path shared
 * hold every open handle carries. Holds release when their fd's
 * meaning changes (close, dup2-target, open-recycle, dup-fresh) under
 * the owned lifecycle lock, matching kernel close semantics; a
 * blocking {@code F_OFD_SETLKW} waiter parks on that monitor and
 * re-checks (a Java interrupt surfaces as {@code EINTR}, which the
 * Haskell {@code EINTR}-retry loop re-enters, exactly like a signal
 * during the native call).</li>
 * <li>Errno discipline mirrors what {@code LinuxOFD} expects: success
 * preserves the cell; a nonblocking conflict sets the OS-pinned
 * {@code EAGAIN} (which the Haskell side reads as
 * {@code eWOULDBLOCK}); unknown commands, bad types, ranges, and
 * non-seek-set whence set {@code EINVAL}; an unfstatable fd passes
 * through the {@code fstat} errno ({@code EBADF} for a closed fd).
 * {@code F_OFD_GETLK} never mutates: it reports the blocker type (pid
 * 0, documented unknown: the emulation tracks no pids) or {@code
 * F_UNLCK}, preserving errno.</li>
 * </ul>
 *
 * <p>Note [B3 Posix IO Inline Budget]
 *
 * <p>Hot POSIX fd lookup/read/write/wait/poll/errno entries across this
 * slice ({@link DeviceErrno} carrier get/set, {@link DevicePoll#ready},
 * {@link DeviceWrite#write}, {@link FdWrite#write},
 * {@link FdRouteWait#route}, {@link FdReadySafe#ready}, {@link PosixFdTable}
 * closed-bit reads, and the {@code read}/{@code write}/{@code lseek}/
 * {@code fstat} facades below) stay {@code <= 325} B of HotSpot C2 {@code
 * FreqInlineSize} bytecode, measured from the compiled class bytes. Three
 * rules keep them there with every fail-closed check intact:
 *
 * <ol>
 *   <li>Cold outlining: every errno message format, slow table resize,
 *       unknown-platform refusal, and bad-fd/overrun/closed-owner error
 *       path lives in a cold {@code refuse*} builder or a cold worker
 *       task, so hot entries carry zero string concatenation.</li>
 *   <li>Zero transient allocation on success: precomputed lifted-cell
 *       probe labels, one shared {@code Integer}/{@code Long} box per
 *       table probe, a cached production fd-dir path, and a
 *       carrier-thread-local errno capture segment (no per-call confined
 *       arena) mean the success path allocates nothing transient.</li>
 *   <li>Fused checks: range and fd-validity probes run once per entry
 *       (one span probe, one validity probe); the fused probe still
 *       refuses every malformed input the separate probes refused.</li>
 * </ol>
 */
public final class PosixFdOps {
  private PosixFdOps() {}

  /** Illegal seek (29 on Linux and Darwin). DeviceErrno is frozen; new pins live here. */
  public static final int ESPIPE = 29;

  /**
   * Frozen libc candidates, delegated to {@link PosixLibcLookup#frozenLibcCandidates}
   * (OS-aware: Darwin libSystem alone; Linux frozen {@code libc.so.6} rows).
   * Selection itself goes through {@link PosixLibcLookup#candidates} (nix fallback
   * on Linux applies there too). See Note [W294 OS-Aware Libc Libm Lookup].
   */
  static final String[] LIBRARY_CANDIDATES = PosixLibcLookup.frozenLibcCandidates();

  /** Frozen symbol rows, dispatch order. */
  private static final String[] NAMES = {
    "read", "lseek", "close", "dup", "dup2", "ftruncate", "write",
    "open", "fcntl", "fcntl", "isatty", "poll", "fsync", "fcntl",
  };

  private static final int READ = 0;
  private static final int LSEEK = 1;
  private static final int CLOSE = 2;
  private static final int DUP = 3;
  private static final int DUP2 = 4;
  private static final int FTRUNCATE = 5;
  private static final int WRITE = 6;
  // W250: open(2) plus the two fcntl(2) arities (two-arg read form,
  // three-arg write form). Both fcntl rows resolve the same libc symbol
  // with different descriptors.
  private static final int OPEN = 7;
  private static final int FCNTL2 = 8;
  private static final int FCNTL3 = 9;
  // W257: libc isatty(2) (int isatty(int)).
  private static final int ISATTY = 10;
  // w275: libc poll(2) (int poll(struct pollfd*, nfds_t, int)).
  private static final int POLL = 11;
  // w284: libc fsync(2) (int fsync(int)), the hFlush doFlush leg.
  private static final int FSYNC = 12;
  // Address-carrying fcntl(2): int fcntl(int, int, struct flock*) (the
  // Posix.Internals c_fcntl_lock wrapper); same libc symbol, pointer
  // descriptor. See fcntlAddr.
  private static final int FCNTL_ADDR = 13;

  /** Downcall descriptors in dispatch order; 64-bit off_t/size_t. */
  private static final FunctionDescriptor[] DESCRIPTORS = {
    // ssize_t read(int, void*, size_t)
    FunctionDescriptor.of(
        ValueLayout.JAVA_LONG, ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.JAVA_LONG),
    // off_t lseek(int, off_t, int)
    FunctionDescriptor.of(
        ValueLayout.JAVA_LONG, ValueLayout.JAVA_INT, ValueLayout.JAVA_LONG, ValueLayout.JAVA_INT),
    // int close(int)
    FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.JAVA_INT),
    // int dup(int)
    FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.JAVA_INT),
    // int dup2(int, int)
    FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.JAVA_INT, ValueLayout.JAVA_INT),
    // int ftruncate(int, off_t)
    FunctionDescriptor.of(
        ValueLayout.JAVA_INT, ValueLayout.JAVA_INT, ValueLayout.JAVA_LONG),
    // ssize_t write(int, const void*, size_t)
    FunctionDescriptor.of(
        ValueLayout.JAVA_LONG, ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.JAVA_LONG),
    // int open(const char*, int, int): the fixed three-arg use of the
    // variadic libc entry (mode_t rides int, like C callers pass it).
    FunctionDescriptor.of(
        ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.JAVA_INT, ValueLayout.JAVA_INT),
    // int fcntl(int, int): two-arg commands (F_GETFL, F_GETFD).
    FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.JAVA_INT, ValueLayout.JAVA_INT),
    // int fcntl(int, int, ...): three-arg commands (F_SETFL, F_SETFD);
    // the CLong arg rides long (LP64 long).
    FunctionDescriptor.of(
        ValueLayout.JAVA_INT, ValueLayout.JAVA_INT, ValueLayout.JAVA_INT, ValueLayout.JAVA_LONG),
    // int isatty(int)
    FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.JAVA_INT),
    // int poll(struct pollfd*, nfds_t, int): 8-byte stride (int fd,
    // short events, short revents) on both pinned profiles.
    FunctionDescriptor.of(
        ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.JAVA_LONG, ValueLayout.JAVA_INT),
    // int fsync(int)
    FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.JAVA_INT),
    // int fcntl(int, int, struct flock*): the variadic pointer form
    // (classic F_GETLK/F_SETLK over the host struct flock).
    FunctionDescriptor.of(
        ValueLayout.JAVA_INT, ValueLayout.JAVA_INT, ValueLayout.JAVA_INT, ValueLayout.ADDRESS),
  };

  /**
   * Per-row extra downcall options. The variadic libc entries ({@code
   * open}, three-arg {@code fcntl}) take {@code firstVariadicArg(2)} (the
   * MallocOps variadic-downcall precedent); every other row takes none.
   * The errno-capture option rides every row (see {@link #linkHandle}).
   */
  private static final Linker.Option[][] EXTRA_OPTIONS = {
    {}, {}, {}, {}, {}, {}, {},
    {Linker.Option.firstVariadicArg(2)},
    {},
    {Linker.Option.firstVariadicArg(2)},
    {},
    {},
    {},
    {Linker.Option.firstVariadicArg(2)},
  };

  /** Captured-state layout ({@code struct{int errno}}); the state segment leads each call. */
  private static final MemoryLayout ERRNO_LAYOUT = Linker.Option.captureStateLayout();

  /**
   * W21-4: carrier-thread-local preallocated errno capture segment. Every
   * hot syscall below invoked {@code Arena.ofConfined()} per call just to
   * hold the 4-byte capture state; this segment is allocated once from
   * {@code Arena.ofAuto()} and reused across calls with zero per-call
   * allocation. Race-free by construction: each FFM downcall overwrites
   * the segment through the capture handle and the caller reads
   * {@code errno} from it in the same straight-line region before
   * returning or yielding, so no stale or torn state can cross calls;
   * virtual threads keep their own thread-confined segment (migration
   * only happens at suspension points, never mid-downcall while the
   * carrier is pinned), and the downcall's synchronous native transition
   * is the only writer.
   */
  private static final ThreadLocal<MemorySegment> ERRNO_STATE =
      ThreadLocal.withInitial(() -> Arena.ofAuto().allocate(ERRNO_LAYOUT));

  /**
   * Test seam: the calling thread's preallocated errno capture segment
   * (identity-stable across calls by construction).
   */
  static MemorySegment errnoStateForTest() {
    return ERRNO_STATE.get();
  }

  /**
   * Strip a CAPI mangling prefix from a foreign symbol: CAPI imports reach
   * the runtime mangled (e.g. {@code ...ZC22...ZCread}), so the bare libc
   * name is the substring after the last {@code ZC}. Unmangled symbols pass
   * through unchanged. Package-visible: {@link MallocOps} fd-ordering checks
   * share this exact normalization.
   */
  static String stripCapiPrefix(String symbol) {
    if (symbol == null || symbol.isEmpty()) {
      return symbol == null ? "" : symbol;
    }
    int zc = symbol.lastIndexOf("ZC");
    if (zc >= 0 && zc + 2 < symbol.length()) {
      return symbol.substring(zc + 2);
    }
    return symbol;
  }

  /**
   * All-or-nothing native binding: eagerly validated symbol addresses plus
   * the winning library path. Downcall handles are built lazily on first
   * use (thread-safe per-handle init), so cold-start selection pays only
   * the dlopen + symbol validation cost.
   */
  private static final class Binding {
    final MemorySegment[] addresses;
    final String library;
    final Object handleLock = new Object();
    volatile MethodHandle[] handles;

    Binding(MemorySegment[] addresses, String library) {
      this.addresses = addresses;
      this.library = library;
      this.handles = new MethodHandle[NAMES.length];
    }
  }

  private static final Object SELECT_LOCK = new Object();

  /** Null until {@link #selectNativeProfile} succeeds; never cleared. */
  private static volatile Binding nativeBinding;

  /**
   * True once {@link #selectNativeProfile} has succeeded. Never unsets.
   * Package-private: trusted in-package callers only.
   */
  static boolean isNativeProfile() {
    return nativeBinding != null;
  }

  // VM permission to bind FFM and the guest's selected I/O profile are
  // independent. A pure launch may have VM permission for another library.
  static void requireNativeProfile() {
    if (!isNativeProfile()) {
      throw new IllegalStateException("REFUSED: POSIX operation requires the native profile");
    }
    requireNativeAccess();
  }

  /**
   * The bound libc path. Requires the native profile. Package-private:
   * binding provenance for checks and review records.
   */
  static String boundLibrary() {
    Binding binding = nativeBinding;
    if (binding == null) {
      throw new IllegalStateException(
          "REFUSED: PosixFdOps boundLibrary requires the native profile");
    }
    return binding.library;
  }

  /**
   * Fail-closed native-access gate. Package-private: trusted in-package
   * callers only.
   */
  static void requireNativeAccess() {
    if (!PosixFdOps.class.getModule().isNativeAccessEnabled()) {
      throw new IllegalStateException(
          "REFUSED: PosixFdOps requires JVM native access for this module"
              + " (--enable-native-access=ALL-UNNAMED); refusing to bind libc"
              + " without the grant");
    }
  }

  /**
   * One-way, idempotent native-profile selection. Passes the gate, then
   * resolves every frozen symbol from the first winning candidate, or
   * throws leaving the pure profile (and its refusal behavior) in force.
   * Package-private: startup selection and same-package checks only.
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

  // The restricted call below (explicit library load) is part of the native
  // surface of this seam; the downcall link moved to linkHandle (lazy, on
  // first use). Suppression is scoped to these methods only, and the JVM
  // still requires --enable-native-access at run time.
  //
  // <p>Startup contract: every frozen symbol must resolve here, eagerly, or
  // selection throws leaving the pure profile in force (fail-closed exit 5
  // upstream). Only the downcallHandle adapter construction is deferred.
  @SuppressWarnings("restricted")
  private static Binding bind() {
    RuntimeException last = null;
    for (String candidate : PosixLibcLookup.candidates()) {
      SymbolLookup lookup;
      try {
        lookup = SymbolLookup.libraryLookup(candidate, Arena.global());
      } catch (RuntimeException e) {
        last = e;
        continue;
      }
      MemorySegment[] addresses = new MemorySegment[NAMES.length];
      boolean complete = true;
      for (int i = 0; i < NAMES.length; i++) {
        var found = lookup.find(NAMES[i]);
        if (found.isEmpty()) {
          complete = false;
          break;
        }
        addresses[i] = found.get();
      }
      if (!complete) {
        continue;
      }
      return new Binding(addresses, candidate);
    }
    throw new IllegalStateException(
        "PosixFdOps native-profile selection failed: no frozen libc candidate"
            + " provided every symbol"
            + (last == null ? "" : ": " + last),
        last);
  }

  /** Lazily links (and memoizes) one downcall handle; thread-safe per handle. */
  @SuppressWarnings("restricted")
  private static MethodHandle linkHandle(Binding binding, int index) {
    try {
      Linker.Option[] extra = EXTRA_OPTIONS[index];
      Linker.Option[] options = new Linker.Option[extra.length + 1];
      options[0] = Linker.Option.captureCallState("errno");
      System.arraycopy(extra, 0, options, 1, extra.length);
      return Linker.nativeLinker()
          .downcallHandle(binding.addresses[index], DESCRIPTORS[index], options);
    } catch (IllegalCallerException e) {
      throw new IllegalStateException(
          "REFUSED: PosixFdOps native-profile selection denied while linking: " + e, e);
    } catch (RuntimeException e) {
      throw new IllegalStateException("PosixFdOps downcall linking failed: " + e, e);
    }
  }

  private static MethodHandle handle(int index, String facade) {
    Binding binding = nativeBinding;
    if (binding == null) {
      throw refuseNoBinding(facade);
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

  private static int checkedFd(long fd, String what) {
    // B3 I/O hot-path cold outlining: the refusal rides refuseCheckedFd
    // so every fd entry carries zero string concatenation.
    if (fd != (int) fd) {
      throw refuseCheckedFd(fd, what);
    }
    return (int) fd;
  }

  /**
   * B3 I/O hot-path cold outlining: cold refusal constructors for the fd
   * entries, so the hot paths above carry zero string concatenation. Same
   * messages as the inline throws they replace.
   */
  private static IllegalStateException refuseNoBinding(String facade) {
    return new IllegalStateException(
        "REFUSED: PosixFdOps " + facade + " requires the native profile;"
            + " pure profile has no libc binding");
  }

  /** B3 I/O hot-path cold outlining: cold out-of-lane-fd refusal constructor. */
  private static IllegalStateException refuseCheckedFd(long fd, String what) {
    return new IllegalStateException(
        "REFUSED: PosixFdOps " + what + " fd " + fd + " outside the int32 lane");
  }

  /**
   * A live NATIVE storage slice for {@code count} bytes at the address.
   * Direction-aware validation, all BEFORE any syscall: refuses null,
   * non-NATIVE profiles, closed/missing owners, negative offsets,
   * unsigned overruns, and any FULL-range intersection of the span with
   * a registered lifted cell (F-STAB: a libc store must not clobber a
   * lifted cell's non-authoritative bytes; a libc load must not read
   * them either). Output spans additionally refuse read-only targets
   * (libc would write through the slice); input spans allow them. On
   * refusal there is no native call, the target bytes are preserved,
   * and errno is untouched.
   *
   * @param output true for a libc store target, false for a libc load source
   */
  private static MemorySegment storageSlice(Addr buf, long count, String what, boolean output) {
    // B3 I/O hot-path cold outlining: every refusal below rides a cold
    // helper so this entry carries zero string concatenation.
    if (buf == null) {
      throw refuseNullAddr(what);
    }
    if (buf.profile() != Addr.Profile.NATIVE) {
      throw refuseNonNative(what);
    }
    if (!(buf.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw refuseClosedOwner(what);
    }
    long offset = buf.token;
    long size = seg.byteSize();
    if (offset < 0L
        || Long.compareUnsigned(offset, size) > 0
        || Long.compareUnsigned(count, size - offset) > 0) {
      throw refuseOverrun(what, offset, count, size);
    }
    if (output && seg.segment().isReadOnly()) {
      throw refuseReadOnly(what);
    }
    // B3 Posix-IO (See Note [B3 Posix IO Inline Budget]): the only call
    // sites pass ("read", true) and ("write", false), so the output flag
    // selects the precomputed probe label with no concatenation.
    probeLifted(buf, output ? LiftedLabel.READ : LiftedLabel.WRITE, seg, offset, count);
    return seg.segment().asSlice(offset, count);
  }

  /**
   * B3 I/O hot-path cold outlining: lifted-cell intersection probe for
   * {@link #storageSlice}. Throws the probe's own refusal unchanged; the
   * entry stays free of concatenation.
   *
   * <p>B3 Posix-IO (See Note [B3 Posix IO Inline Budget]): the probe label
   * is a precomputed constant per call site, not a per-call
   * concatenation. The only call sites are the {@code read} (output),
   * {@code write} (input), and {@code open} (input path) facades, so
   * three constants cover every success path with zero transient
   * allocation.
   */
  private static void probeLifted(
      Addr buf, LiftedLabel label, NativeSegment seg, long offset, long count) {
    // B3 Posix-IO (See Note [B3 Posix IO Inline Budget]): the probe (and
    // its label load) runs only when a lifted table is installed. With
    // no table the shared probe returns at its own identical fast guard,
    // so skipping the call refuses nothing new; with a table the exact
    // original call (and byte-identical message) applies.
    if (seg.hasLiftedCells()) {
      buf.refuseIfLiftedIntersect(label.text, offset, count);
    }
  }

  /**
   * B3 Posix-IO (See Note [B3 Posix IO Inline Budget]): precomputed
   * lifted-cell probe labels. The refusal text is byte-identical to the
   * former {@code "PosixFdOps " + what} concatenation; the constant only
   * moves the assembly off the hot entry.
   */
  private enum LiftedLabel {
    /** The {@code read} output-target probe label. */
    READ("PosixFdOps read"),
    /** The {@code write} input-source probe label. */
    WRITE("PosixFdOps write"),
    /** The {@code open} input-source (path) probe label. */
    OPEN("PosixFdOps open"),
    /** The OFD {@code struct flock} span probe label. */
    OFD("PosixFdOps fcntlOfdLock"),
    /** The classic {@code struct flock} span probe label. */
    FCNTLADDR("PosixFdOps fcntlAddr"),
    /** W286 path-stat output probe label. */
    STAT("PosixFdOps stat"),
    /** W286 lstat output probe label. */
    LSTAT("PosixFdOps lstat"),
    /** W286 access input-path probe label. */
    ACCESS("PosixFdOps access"),
    /** W286 creat input-path probe label. */
    CREAT("PosixFdOps creat"),
    /** W286 chmod input-path probe label. */
    CHMOD("PosixFdOps chmod"),
    /** W296 utimensat input-path probe label. */
    UTIMENSAT("PosixFdOps utimensat"),
    /** W296 lutimes input-path probe label. */
    LUTIMES("PosixFdOps lutimes"),
    /** W296 utime input-path probe label. */
    UTIME("PosixFdOps utime"),
    /** W296 dlopen input-path probe label. */
    DLOPEN("PosixFdOps dlopen"),
    /** W298 openat input-path probe label. */
    OPENAT("PosixFdOps openat"),
    /** W298 mkfifo input-path probe label. */
    MKFIFO("PosixFdOps mkfifo"),
    /** W298 _NSGetExecutablePath output-buffer probe label. */
    EXECPATH("PosixFdOps executablePath");

    final String text;

    LiftedLabel(String text) {
      this.text = text;
    }
  }

  /** B3 I/O hot-path cold outlining: cold null-Addr refusal constructor. */
  private static IllegalStateException refuseNullAddr(String what) {
    return new IllegalStateException("REFUSED: PosixFdOps " + what + " with null Addr");
  }

  /** B3 I/O hot-path cold outlining: cold non-NATIVE refusal constructor. */
  private static IllegalStateException refuseNonNative(String what) {
    return new IllegalStateException(
        "REFUSED: PosixFdOps " + what + " address is not a NATIVE Addr");
  }

  /** B3 I/O hot-path cold outlining: cold closed-owner refusal constructor. */
  private static IllegalStateException refuseClosedOwner(String what) {
    return new IllegalStateException(
        "REFUSED: PosixFdOps " + what + " native Addr owner closed or missing");
  }

  /** B3 I/O hot-path cold outlining: cold overrun-refusal constructor. */
  private static IllegalStateException refuseOverrun(
      String what, long offset, long count, long size) {
    return new IllegalStateException(
        "REFUSED: PosixFdOps "
            + what
            + " span "
            + Long.toUnsignedString(offset)
            + "+"
            + Long.toUnsignedString(count)
            + " over segment of "
            + size);
  }

  /** B3 I/O hot-path cold outlining: cold read-only-target refusal constructor. */
  private static IllegalStateException refuseReadOnly(String what) {
    return new IllegalStateException(
        "REFUSED: PosixFdOps " + what + " on read-only native storage");
  }

  /** B3 I/O hot-path cold outlining: cold lseek-whence refusal constructor. */
  private static IllegalStateException refuseWhence(long whence) {
    return new IllegalStateException(
        "REFUSED: PosixFdOps lseek whence " + whence + " outside the int32 lane");
  }

  private static int capturedErrno(MemorySegment state) {
    return state.get(ValueLayout.JAVA_INT, 0);
  }

  private static IllegalStateException failed(String symbol, Throwable cause) {
    return new IllegalStateException("PosixFdOps downcall failed: " + symbol + ": " + cause, cause);
  }

  /**
   * {@code ssize_t read(int fd, void* buf, size_t count)}: bytes land
   * directly in the NATIVE segment through its real address (zero-copy).
   * Short counts and 0 at EOF preserve errno, like C; -1 sets the cell.
   * The target is output-validated before the call: read-only and
   * lifted-intersecting targets refuse with no call, bytes preserved,
   * errno untouched.
   *
   * @param fd file descriptor (int32 lane)
   * @param buf NATIVE {@link Addr} with {@code offset + count} in span
   * @param count unsigned byte count
   * @return bytes read, 0 at EOF/empty, or -1 with errno set
   */
  public static long read(long fd, Addr buf, long count) {
    MallocOps.flushCStdioIfNeeded();
    if (fd == 0L) {
      // W19-2: prompts precede blocking input — drain buffered stdout
      // before any stdin read (cheap no-op when nothing is buffered).
      DeviceWrite.flushStdout();
    }
    MethodHandle h = handle(READ, "read");
    int ifd = checkedFd(fd, "read");
    MemorySegment dst = storageSlice(buf, count, "read", true);
    MemorySegment state = ERRNO_STATE.get();
    try {
      long rc = (long) h.invokeExact(state, ifd, dst, count);
      if (rc < 0L) {
        DeviceErrno.set(capturedErrno(state));
      }
      return rc;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("read", t);
    }
  }

  /**
   * {@code ssize_t write(int fd, const void* buf, size_t count)}: bytes
   * are read directly from the NATIVE segment through its real address
   * (zero-copy). Short counts preserve errno, like C; -1 sets the cell.
   * The source is input-validated before the call (read-only storage is
   * a valid source); lifted-intersecting sources refuse with no call.
   *
   * @param fd file descriptor (int32 lane)
   * @param buf NATIVE {@link Addr} with {@code offset + count} in span
   * @param count unsigned byte count
   * @return bytes written, or -1 with errno set
   */
  public static long write(long fd, Addr buf, long count) {
    MallocOps.flushCStdioIfNeeded();
    MethodHandle h = handle(WRITE, "write");
    int ifd = checkedFd(fd, "write");
    MemorySegment src = storageSlice(buf, count, "write", false);
    if (ifd == 1) {
      // W19-2: stdout coalescing — validation above already ran with the
      // exact legacy refusals (null/non-NATIVE/overrun); the buffered
      // copy keeps the same return contract.
      // W185-06: the buffered path bypasses the kernel, so a recorded
      // close of fd 1 must fail closed here (like C's EBADF on a closed
      // stdout) instead of buffering bytes for a later flush against a
      // closed channel. A later recorded dup2 onto 1 re-admits the number
      // via noteAlias, matching the kernel, which reopens it. The table
      // is authoritative for recorded paths only (see its discipline
      // note); unrecorded reuse stays a kernel question, as before.
      if (PosixFdTable.isKnownClosed(1)) {
        DeviceErrno.set(DeviceErrno.EBADF);
        return -1L;
      }
      return DeviceWrite.writeStdoutNative(src, count);
    }
    if (ifd == 2) {
      // w277-s3c trace001: an fd-2 (stderr/trace) write must drain coalesced
      // stdout first, exactly like DeviceWrite.write, or the trace line
      // overtakes earlier stdout on a merged pipe/file. After validation,
      // so a refused payload has no flush side effect.
      DeviceWrite.flushStdout();
    }
    // W21-4: carrier-ThreadLocal capture-state segment (no per-call
    // confined arena). Same capture/preserve-errno contract as before.
    MemorySegment state = ERRNO_STATE.get();
    try {
      long rc = (long) h.invokeExact(state, ifd, src, count);
      if (rc < 0L) {
        DeviceErrno.set(capturedErrno(state));
      }
      return rc;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("write", t);
    }
  }

  /**
   * {@code off_t lseek(int fd, off_t offset, int whence)}: no
   * pre-validation of {@code whence} (the kernel reports EINVAL, like C).
   *
   * @return new offset, or -1 with errno set
   */
  public static long lseek(long fd, long offset, long whence) {
    MallocOps.flushCStdioIfNeeded();
    MethodHandle h = handle(LSEEK, "lseek");
    int ifd = checkedFd(fd, "lseek");
    if (whence != (int) whence) {
      // B3 I/O hot-path cold outlining: cold refusal, zero concatenation here.
      throw refuseWhence(whence);
    }
    MemorySegment state = ERRNO_STATE.get();
    try {
      long rc = (long) h.invokeExact(state, ifd, offset, (int) whence);
      if (rc < 0L) {
        DeviceErrno.set(capturedErrno(state));
      }
      return rc;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("lseek", t);
    }
  }

  /**
   * {@code int close(int fd)}: really closes, like C (including stdio
   * fds; the Haskell program owns its fds). Success records the
   * {@link PosixFdTable} close and preserves errno; failure sets the
   * cell and records nothing. The syscall plus the mirror commit hold the
   * owned {@link PosixFdTable} lifecycle lock as one transaction.
   *
   * @return 0, or -1 with errno set
   */
  public static int close(long fd) {
    MallocOps.flushCStdioIfNeeded();
    if (fd == 1L) {
      // W19-2: closing stdout first drains the coalesced bytes (outside
      // the lifecycle lock; a concurrent write races as in native code).
      DeviceWrite.flushStdout();
    }
    MethodHandle h = handle(CLOSE, "close");
    int ifd = checkedFd(fd, "close");
    synchronized (PosixFdTable.lifecycleLock()) {
      MemorySegment state = ERRNO_STATE.get();
      try {
        int rc = (int) h.invokeExact(state, ifd);
        if (rc == 0) {
          PosixFdTable.noteClosed(ifd);
          // W253: kernel close kills OFD locks; the map must follow.
          ofdReleaseLocked(ifd);
        } else {
          DeviceErrno.set(capturedErrno(state));
        }
        return rc;
      } catch (IllegalStateException e) {
        throw e;
      } catch (Throwable t) {
        throw failed("close", t);
      }
    }
  }

  /**
   * {@code int dup(int fd)}: success records the
   * {@link PosixFdTable} alias and preserves errno; -1 sets the cell.
   * The syscall plus the mirror commit hold the owned
   * {@link PosixFdTable} lifecycle lock as one transaction.
   *
   * @return the new fd, or -1 with errno set
   */
  public static int dup(long fd) {
    MallocOps.flushCStdioIfNeeded();
    MethodHandle h = handle(DUP, "dup");
    int ifd = checkedFd(fd, "dup");
    synchronized (PosixFdTable.lifecycleLock()) {
      MemorySegment state = ERRNO_STATE.get();
      try {
        int rc = (int) h.invokeExact(state, ifd);
        if (rc < 0) {
          DeviceErrno.set(capturedErrno(state));
        } else {
          PosixFdTable.noteAlias(rc, ifd);
          // W253: a fresh number carries no OFD past (stale-guard).
          ofdReleaseLocked(rc);
        }
        return rc;
      } catch (IllegalStateException e) {
        throw e;
      } catch (Throwable t) {
        throw failed("dup", t);
      }
    }
  }

  /**
   * {@code int dup2(int oldfd, int newfd)}: success records the
   * {@link PosixFdTable} alias (replacing any prior entry, like the
   * kernel, which closes the target first) and preserves errno; -1 sets
   * the cell. The syscall plus the mirror commit hold the owned
   * {@link PosixFdTable} lifecycle lock as one transaction.
   *
   * @return {@code newfd}, or -1 with errno set
   */
  public static int dup2(long oldfd, long newfd) {
    MallocOps.flushCStdioIfNeeded();
    if (oldfd == 1L || newfd == 1L) {
      // W19-2: replacing or aliasing fd 1 first drains the coalesced
      // bytes so they land on the pre-dup2 target (outside the lifecycle
      // lock; concurrent writes race as in native code).
      DeviceWrite.flushStdout();
    }
    MethodHandle h = handle(DUP2, "dup2");
    int iold = checkedFd(oldfd, "dup2 oldfd");
    int inew = checkedFd(newfd, "dup2 newfd");
    synchronized (PosixFdTable.lifecycleLock()) {
      MemorySegment state = ERRNO_STATE.get();
      try {
        int rc = (int) h.invokeExact(state, iold, inew);
        if (rc < 0) {
          DeviceErrno.set(capturedErrno(state));
        } else {
          PosixFdTable.noteAlias(inew, iold);
          // W253/W306: the kernel closed the target first, killing its OFD
          // locks -- except self-dup2(old,old), a kernel no-op that closes
          // nothing (noteAlias likewise bumps no epoch on the unchanged
          // description). Releasing here would drop a live hold the kernel
          // still owns; a distinct target keeps the release.
          if (iold != inew) {
            ofdReleaseLocked(inew);
          }
        }
        return rc;
      } catch (IllegalStateException e) {
        throw e;
      } catch (Throwable t) {
        throw failed("dup2", t);
      }
    }
  }

  /**
   * {@code int ftruncate(int fd, off_t size)} (the
   * {@code __hscore_ftruncate} row body on POSIX, HsBase.h:281-286).
   * Negative sizes ride through to the kernel (EINVAL), like C.
   *
   * @return 0, or -1 with errno set
   */
  public static int ftruncate(long fd, long size) {
    MallocOps.flushCStdioIfNeeded();
    MethodHandle h = handle(FTRUNCATE, "ftruncate");
    int ifd = checkedFd(fd, "ftruncate");
    MemorySegment state = ERRNO_STATE.get();
    try {
      int rc = (int) h.invokeExact(state, ifd, size);
      if (rc != 0) {
        DeviceErrno.set(capturedErrno(state));
      }
      return rc;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("ftruncate", t);
    }
  }

  /**
   * {@code int fsync(int fd)}: the {@code hFlush} {@code doFlush} leg for
   * FileHandles (buffered bytes are drained by the Haskell handle layer
   * first, exactly like native; this leg only forces kernel writeback).
   * On fd 1 the coalesced stdout buffer drains first, like {@link #close},
   * so a sync never overtakes pending bytes. Success preserves errno;
   * failure (negative or bad fd) sets the cell from the capture.
   *
   * @return 0, or -1 with errno set
   */
  public static int fsync(long fd) {
    MallocOps.flushCStdioIfNeeded();
    if (fd == 1L) {
      DeviceWrite.flushStdout();
    }
    MethodHandle h = handle(FSYNC, "fsync");
    int ifd = checkedFd(fd, "fsync");
    MemorySegment state = ERRNO_STATE.get();
    try {
      int rc = (int) h.invokeExact(state, ifd);
      if (rc != 0) {
        DeviceErrno.set(capturedErrno(state));
      }
      return rc;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("fsync", t);
    }
  }

  /**
   * POSIX {@code lseek} whence constants ({@code SEEK_SET=0}, {@code SEEK_CUR=1}, {@code
   * SEEK_END=2} on every profile: POSIX.1, Darwin {@code sys/unistd.h}, Linux {@code
   * unistd.h}). Pure constants, errno untouched.
   */
  public static int seekSet() {
    return 0;
  }

  /** {@code SEEK_CUR}: 1 on every profile. Pure constant, errno untouched. */
  public static int seekCur() {
    return 1;
  }

  /** {@code SEEK_END}: 2 on every profile. Pure constant, errno untouched. */
  public static int seekEnd() {
    return 2;
  }

  /**
   * {@code int open(const char* path, int flags, int mode)} (the
   * {@code __hscore_open} row body on POSIX): the fixed three-arg use of
   * the variadic libc entry. The path is an input NATIVE {@code Addr}
   * holding a NUL-terminated byte string (the {@code withFilePath} route);
   * read-only storage is a legal source, and the NUL must land inside the
   * owner's remaining span. Success records the fresh open description in
   * {@link PosixFdTable} and preserves errno; {@code -1} sets the cell
   * and records nothing. Only the mirror commit ({@code noteOpened} plus
   * the OFD stale-guard release) holds the owned lifecycle lock; the
   * {@code open(2)} downcall itself runs WITHOUT it. {@code open(2)} can
   * block indefinitely (FIFO rendezvous, NFS/FUSE), and holding the
   * lifecycle lock across it stalls every close/dup/OFD-registry
   * operation behind a peer that may itself need one of those
   * operations to arrive. Splitting syscall from commit is safe here
   * (unlike {@code close}, whose lock is load-bearing below): the
   * returned fd number is unpublished until this method returns and
   * the kernel keeps it occupied in between, so no other thread can
   * close, dup onto, or be handed that number before the commit under
   * the lock records it (a recycled number still replaces any prior
   * entry instead of aliasing it, and the commit's epoch bump is the
   * linearization point in-flight waits observe). {@code close} keeps
   * syscall-plus-commit under the lock because a closed number CAN be
   * reused inside the window, and a split would let a stale
   * {@code noteClosed} mark the reuser's descriptor closed.
   *
   * <p>See Note [W250 Fcntl Open]: synchronous on the capability.
   *
   * @return the new fd, or -1 with errno set
   */
  public static int open(Addr path, long flags, long mode) {
    MallocOps.flushCStdioIfNeeded();
    MethodHandle h = handle(OPEN, "open");
    if (flags != (int) flags) {
      throw refuseOpenFlags(flags);
    }
    if (mode != (int) mode) {
      throw refuseOpenMode(mode);
    }
    MemorySegment cPath = openPathSlice(path);
    // The blocking downcall runs WITHOUT the lifecycle lock (see the
    // method doc): a FIFO/NFS rendezvous must not stall close/dup/OFD
    // registry work. The thread-local errno capture state makes the
    // unlocked syscall race-free (the ftruncate/fsync discipline).
    MemorySegment state = ERRNO_STATE.get();
    int rc;
    try {
      rc = (int) h.invokeExact(state, cPath, (int) flags, (int) mode);
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("open", t);
    }
    if (rc < 0) {
      DeviceErrno.set(capturedErrno(state));
    } else {
      // Mirror commit under the lifecycle lock, exactly as before.
      synchronized (PosixFdTable.lifecycleLock()) {
        PosixFdTable.noteOpened(rc);
        // W253: a recycled number carries no OFD past (stale-guard).
        ofdReleaseLocked(rc);
      }
    }
    return rc;
  }

  /**
   * {@code int fcntl(int fd, int cmd)}: two-arg commands ({@code F_GETFL},
   * {@code F_GETFD}). No table interaction (flags are not identity), errno
   * set on {@code -1} only, like C. See Note [W250 Fcntl Open].
   *
   * @return the command answer, or -1 with errno set
   */
  public static int fcntlRead(long fd, long cmd) {
    MallocOps.flushCStdioIfNeeded();
    MethodHandle h = handle(FCNTL2, "fcntl");
    int ifd = checkedFd(fd, "fcntl");
    if (cmd != (int) cmd) {
      throw refuseFcntlCmd(cmd);
    }
    MemorySegment state = ERRNO_STATE.get();
    try {
      int rc = (int) h.invokeExact(state, ifd, (int) cmd);
      if (rc < 0) {
        DeviceErrno.set(capturedErrno(state));
      }
      return rc;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("fcntl", t);
    }
  }

  /**
   * {@code int fcntl(int fd, int cmd, long arg)}: three-arg commands
   * ({@code F_SETFL}, {@code F_SETFD}); the CLong arg rides long (LP64
   * long, the MallocOps variadic-downcall precedent). No table
   * interaction, errno set on {@code -1} only, like C. See Note [W250
   * Fcntl Open].
   *
   * @return 0, or -1 with errno set
   */
  public static int fcntlWrite(long fd, long cmd, long arg) {
    MallocOps.flushCStdioIfNeeded();
    MethodHandle h = handle(FCNTL3, "fcntl");
    int ifd = checkedFd(fd, "fcntl");
    if (cmd != (int) cmd) {
      throw refuseFcntlCmd(cmd);
    }
    MemorySegment state = ERRNO_STATE.get();
    try {
      int rc = (int) h.invokeExact(state, ifd, (int) cmd, arg);
      if (rc < 0) {
        DeviceErrno.set(capturedErrno(state));
      }
      return rc;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("fcntl", t);
    }
  }

  /**
   * {@code int fcntl(int fd, int cmd, struct flock *flock)}: the
   * address-carrying variadic form (the {@code Posix.Internals}
   * {@code c_fcntl_lock} wrapper; classic {@code F_GETLK}/{@code
   * F_SETLK} locks and their release over the HOST {@code struct
   * flock} storage the pinned frontend pokes -- offsets and total
   * size are the host's, because the guest buffer is laid out by the
   * same pinned frontend that baked the command). This is a direct
   * kernel downcall, errno captured on {@code -1} exactly like
   * {@link #fcntlWrite}; it is NOT the emulated OFD envelope
   * ({@link #fcntlOfdLock}, whose commands and Linux-layout storage
   * are a different row). The span is validated before any syscall:
   * NATIVE profile, live owner, at least the host flock size
   * remaining (32 bytes on Linux, 24 on Darwin), writable storage
   * (the query form writes the answer back), and no lifted-cell
   * intersection. The call runs synchronously in the native call
   * itself -- no Java monitor park and no scheduler suspension is
   * introduced here; only non-blocking F_GETLK and F_SETLK are accepted.
   *
   * @param fd file descriptor (int32 lane)
   * @param cmd host fcntl command (int32 lane)
   * @param flock NATIVE {@link Addr} holding the host-layout flock
   * @return 0, or -1 with errno set
   */
  public static int fcntlAddr(long fd, long cmd, Addr flock) {
    int ifd = checkedFd(fd, "fcntl");
    if (cmd != (int) cmd) {
      throw refuseFcntlCmd(cmd);
    }
    // A struct flock span is only a valid buffer for lock commands.
    // Reject arbitrary fcntl commands before entering native code.
    // The blocking OFD lock has its own scheduler-aware entry point.
    boolean darwin = PosixLibcLookup.isDarwinOs(System.getProperty("os.name", ""));
    if (cmd != (darwin ? 7 : 5) && cmd != (darwin ? 8 : 6)) {
      DeviceErrno.set(DeviceErrno.EINVAL);
      return -1;
    }
    MemorySegment span = fcntlFlockSlice(flock);
    MallocOps.flushCStdioIfNeeded();
    MethodHandle h = handle(FCNTL_ADDR, "fcntl");
    MemorySegment state = ERRNO_STATE.get();
    try {
      int rc = (int) h.invokeExact(state, ifd, (int) cmd, span);
      if (rc < 0) {
        DeviceErrno.set(capturedErrno(state));
      }
      return rc;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("fcntl", t);
    }
  }

  /** Host {@code struct flock} size: 32 bytes on Linux, 24 on Darwin. */
  private static long flockBytesForHost() {
    return PosixLibcLookup.isDarwinOs(System.getProperty("os.name", ""))
        ? 24L
        : 32L;
  }

  /**
   * The validated host-flock span for {@link #fcntlAddr}: every check
   * runs BEFORE any syscall and refusals throw with errno untouched.
   */
  private static MemorySegment fcntlFlockSlice(Addr flock) {
    long bytes = flockBytesForHost();
    if (flock == null) {
      throw refuseNullAddr("fcntlAddr");
    }
    if (flock.profile() != Addr.Profile.NATIVE) {
      throw refuseNonNative("fcntlAddr");
    }
    if (!(flock.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw refuseClosedOwner("fcntlAddr");
    }
    long offset = flock.token;
    long size = seg.byteSize();
    if (offset < 0L
        || Long.compareUnsigned(offset, size) > 0
        || Long.compareUnsigned(bytes, size - offset) > 0) {
      throw refuseOverrun("fcntlAddr", offset, bytes, size);
    }
    if (seg.segment().isReadOnly()) {
      throw refuseReadOnly("fcntlAddr");
    }
    if (seg.hasLiftedCells()) {
      flock.refuseIfLiftedIntersect(LiftedLabel.FCNTLADDR.text, offset, bytes);
    }
    return seg.segment().asSlice(offset, bytes);
  }

  /*
   * Note [W257 Fcntl Dup Tty Seek]
   *
   * <p>The {@code withFile} fd row that died 15+ times in job-1692 ran
   * through the two narrow {@code fcntl} arities plus ad-hoc
   * {@code dup}/{@code dup2} call sites with no single command
   * envelope: an unknown command reached the kernel instead of failing
   * closed, and {@code dup}-family, {@code isatty}, and large-offset
   * seek legs had no {@code PosixFdOps} home at all. This note owns the
   * single envelope:
   *
   * <ul>
   *   <li>{@link #c_fcntl} is the only multi-command entry: {@code
   *   F_DUPFD}/{@code F_GETFD}/{@code F_SETFD}/{@code F_GETFL}/
   *   {@code F_SETFL} (0/1/2/3/4 on every profile: POSIX.1, Darwin
   *   {@code sys/fcntl.h}, Linux asm-generic {@code fcntl.h})
   *   dispatch to the frozen two-arg (get) or three-arg (set/dup)
   *   downcall; any other command answers {@code -1} with {@code
   *   EINVAL} before any syscall. Bad fds stay a kernel question
   *   ({@code EBADF} on {@code -1}), like C. The narrow {@link
   *   #fcntlRead}/{@link #fcntlWrite} legs stay intact underneath.</li>
   *   <li>{@code dup}/{@code dup2} ({@link #dup}/{@link #dup2}) and the
   *   {@code F_DUPFD} arm record the fresh number via {@code
   *   noteAlias} under the owned lifecycle lock and drop its stale
   *   OFD past, exactly like the kernel, which installs a fresh
   *   description; every other arm leaves the tables alone (flags
   *   are not identity).</li>
   *   <li>{@link #isatty} is the direct libc {@code isatty(2)}
   *   downcall over every fd (unlike the stdio-only {@code
   *   DeviceTty} heuristic): {@code 1} preserves errno, {@code 0}
   *   publishes the kernel errno ({@code ENOTTY} for a non-terminal,
   *   {@code EBADF} for a bad fd).</li>
   *   <li>{@link #lseek64} rides the same 64-bit {@code lseek} handle:
   *   on every 64-bit profile {@code off_t} is 64 bits, so {@code
   *   lseek64} and {@code lseek} are the same kernel call (there is
   *   no separate {@code lseek64} symbol on Darwin).</li>
   * </ul>
   */

  /** {@code F_DUPFD} command value: 0 on every profile. */
  public static final int F_DUPFD = 0;

  /** {@code F_GETFD} command value: 1 on every profile. */
  public static final int F_GETFD = 1;

  /**
   * {@code F_DUPFD}: 0 on every profile. Pure constant, errno untouched.
   * See Note [W257 Fcntl Dup Tty Seek].
   */
  public static int fcntlDupfd() {
    return F_DUPFD;
  }

  /**
   * {@code F_GETFD}: 1 on every profile. Pure constant, errno untouched.
   * See Note [W257 Fcntl Dup Tty Seek].
   */
  public static int fcntlGetfd() {
    return F_GETFD;
  }

  /**
   * {@code F_SETFD}: 2 on every profile. Pure constant, errno untouched.
   * See Note [W257 Fcntl Dup Tty Seek].
   */
  public static int fcntlSetfd() {
    return 2;
  }

  /**
   * {@code FD_CLOEXEC}: 1 on every profile. Pure constant, errno untouched.
   * See Note [W257 Fcntl Dup Tty Seek].
   *
   * <p>Note [W266 FD_CLOEXEC lane]: the pinned {@code __hscore_fd_cloexec}
   * JSTG result rep is INT64 (Admission {@code openDirConst}, the
   * MallocOps plan returning {@code 1L}, and Codegen's INT64 lane with no
   * i2l), unlike the INT32 fcntl/open-flag consts above. This leg
   * therefore rides the long lane; an {@code int} return here is a
   * descriptor mismatch for every INT64-lane caller.
   */
  public static long fdCloexec() {
    return 1L;
  }

  /**
   * The unified {@code int fcntl(int fd, int cmd, ...)} dispatcher (the
   * job-1692 {@code c_fcntl} row): admitted commands ride the frozen
   * two-arg ({@code F_GETFD}, {@code F_GETFL}) or three-arg
   * ({@code F_SETFD}, {@code F_SETFL}, {@code F_DUPFD}) downcall with
   * errno set on {@code -1} only, like C; any other command answers
   * {@code -1} with {@code EINVAL} before any syscall. A successful
   * {@code F_DUPFD} records the fresh number exactly like {@link #dup}.
   * See Note [W257 Fcntl Dup Tty Seek].
   *
   * @param fd file descriptor (int32 lane)
   * @param cmd one of {@code F_DUPFD}/{@code F_GETFD}/{@code F_SETFD}/
   *     {@code F_GETFL}/{@code F_SETFL}
   * @param arg the three-arg command argument (ignored by the get form)
   * @return the command answer, or -1 with errno set
   */
  public static int c_fcntl(long fd, long cmd, long arg) {
    MallocOps.flushCStdioIfNeeded();
    int ifd = checkedFd(fd, "fcntl");
    if (cmd != (int) cmd) {
      throw refuseFcntlCmd(cmd);
    }
    int icmd = (int) cmd;
    if (icmd == fcntlGetfd() || icmd == fcntlGetfl()) {
      MethodHandle h = handle(FCNTL2, "fcntl");
      MemorySegment state = ERRNO_STATE.get();
      try {
        int rc = (int) h.invokeExact(state, ifd, icmd);
        if (rc < 0) {
          DeviceErrno.set(capturedErrno(state));
        }
        return rc;
      } catch (IllegalStateException e) {
        throw e;
      } catch (Throwable t) {
        throw failed("fcntl", t);
      }
    }
    if (icmd == fcntlSetfd() || icmd == fcntlSetfl() || icmd == fcntlDupfd()) {
      MethodHandle h = handle(FCNTL3, "fcntl");
      if (icmd == fcntlDupfd()) {
        synchronized (PosixFdTable.lifecycleLock()) {
          MemorySegment state = ERRNO_STATE.get();
          try {
            int rc = (int) h.invokeExact(state, ifd, icmd, arg);
            if (rc < 0) {
              DeviceErrno.set(capturedErrno(state));
            } else {
              PosixFdTable.noteAlias(rc, ifd);
              ofdReleaseLocked(rc);
            }
            return rc;
          } catch (IllegalStateException e) {
            throw e;
          } catch (Throwable t) {
            throw failed("fcntl", t);
          }
        }
      }
      MemorySegment state = ERRNO_STATE.get();
      try {
        int rc = (int) h.invokeExact(state, ifd, icmd, arg);
        if (rc < 0) {
          DeviceErrno.set(capturedErrno(state));
        }
        return rc;
      } catch (IllegalStateException e) {
        throw e;
      } catch (Throwable t) {
        throw failed("fcntl", t);
      }
    }
    DeviceErrno.set(DeviceErrno.EINVAL);
    return -1;
  }

  /**
   * {@code int isatty(int fd)}: the direct libc probe over every fd
   * (unlike the stdio-only {@code DeviceTty} heuristic). {@code 1}
   * preserves errno; {@code 0} publishes the kernel errno ({@code
   * ENOTTY} for a non-terminal, {@code EBADF} for a bad fd). See Note
   * [W257 Fcntl Dup Tty Seek].
   *
   * @return 1 on a terminal, else 0 with errno set
   */
  public static int isatty(long fd) {
    MallocOps.flushCStdioIfNeeded();
    MethodHandle h = handle(ISATTY, "isatty");
    int ifd = checkedFd(fd, "isatty");
    MemorySegment state = ERRNO_STATE.get();
    try {
      int rc = (int) h.invokeExact(state, ifd);
      if (rc == 0) {
        DeviceErrno.set(capturedErrno(state));
      }
      return rc;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("isatty", t);
    }
  }

  /**
   * {@code off_t lseek64(int fd, off_t offset, int whence)}: rides the
   * same 64-bit {@code lseek} handle (on every 64-bit profile {@code
   * off_t} is 64 bits, so this is the same kernel call; Darwin exposes
   * no separate {@code lseek64} symbol). Errno set on {@code -1} only,
   * like C. See Note [W257 Fcntl Dup Tty Seek].
   *
   * @return new offset, or -1 with errno set
   */
  public static long lseek64(long fd, long offset, long whence) {
    MallocOps.flushCStdioIfNeeded();
    MethodHandle h = handle(LSEEK, "lseek");
    int ifd = checkedFd(fd, "lseek64");
    if (whence != (int) whence) {
      throw refuseWhence(whence);
    }
    MemorySegment state = ERRNO_STATE.get();
    try {
      long rc = (long) h.invokeExact(state, ifd, offset, (int) whence);
      if (rc < 0L) {
        DeviceErrno.set(capturedErrno(state));
      }
      return rc;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("lseek", t);
    }
  }

  /**
   * W253 OFD commands, Linux vocabulary (asm-generic {@code fcntl.h}:
   * {@code F_OFD_GETLK}=36, {@code F_OFD_SETLK}=37,
   * {@code F_OFD_SETLKW}=38), baked as Haskell literals by a Linux
   * frontend. Public: the run probe and diagnostics share this single
   * source of truth. These three values keep their historical meaning;
   * the Darwin vocabulary lives in {@link #DARWIN_F_OFD_GETLK} and kin
   * below (the pinned frontend is Darwin, so guest code actually
   * arrives with 90/91/92).
   */
  public static final int F_OFD_GETLK = 36;
  public static final int F_OFD_SETLK = 37;
  public static final int F_OFD_SETLKW = 38;

  /**
   * OFD commands, Darwin vocabulary (macOS SDK {@code sys/fcntl.h}:
   * {@code F_OFD_SETLK}=90, {@code F_OFD_SETLKW}=91,
   * {@code F_OFD_GETLK}=92; the pinned Darwin frontend bakes 90/91 as
   * literals in {@code GHC.Internal.IO.Handle.Lock.LinuxOFD}).
   */
  public static final int DARWIN_F_OFD_SETLK = 90;
  public static final int DARWIN_F_OFD_SETLKW = 91;
  public static final int DARWIN_F_OFD_GETLK = 92;

  /**
   * Classic POSIX lock commands for the ZC15 {@code c_fcntl_lock} row
   * ({@code System.Posix.Internals}, routed through this shared API by
   * its caller): Darwin {@code F_GETLK}/{@code F_SETLK}/{@code
   * F_SETLKW} = 7/8/9 (macOS SDK {@code sys/fcntl.h}); Linux = 5/6/7
   * (asm-generic). Note {@code 7} is both Darwin {@code F_GETLK} and
   * Linux {@code F_SETLKW}: the three-argument {@link #fcntlOfdLock}
   * resolves 7 as Darwin {@code F_GETLK} (the pinned frontend), and
   * callers carrying a Linux guest must use the explicit-layout
   * overload.
   */
  public static final int DARWIN_F_GETLK = 7;
  public static final int DARWIN_F_SETLK = 8;
  public static final int DARWIN_F_SETLKW = 9;
  public static final int LINUX_F_GETLK = 5;
  public static final int LINUX_F_SETLK = 6;
  public static final int LINUX_F_SETLKW = 7;

  /**
   * Lock types, Linux vocabulary ({@code F_RDLCK}=0/{@code
   * F_WRLCK}=1/{@code F_UNLCK}=2).
   */
  public static final int F_RDLCK = 0;
  public static final int F_WRLCK = 1;
  public static final int F_UNLCK = 2;

  /**
   * Lock types, Darwin vocabulary (macOS SDK {@code sys/fcntl.h}:
   * {@code F_RDLCK}=1/{@code F_UNLCK}=2/{@code F_WRLCK}=3; the pinned
   * Darwin frontend bakes these as the {@code l_type} literals).
   */
  public static final int DARWIN_F_RDLCK = 1;
  public static final int DARWIN_F_UNLCK = 2;
  public static final int DARWIN_F_WRLCK = 3;

  /** Canonical lock kinds the registry speaks (guest values convert at the seam). */
  private enum LockKind {
    READ,
    WRITE,
    UNLOCK
  }

  /** Canonical lock actions the shared API speaks (OFD and POSIX commands map here). */
  private enum LockAction {
    GETLK,
    SETLK,
    SETLKW
  }

  /**
   * Guest {@code struct flock} layouts (see Note [W253 OFD File
   * Locking]). Darwin (LP64 macOS SDK {@code struct flock}: {@code
   * off_t l_start; off_t l_len; pid_t l_pid; short l_type; short
   * l_whence;}): start 0, len 8, pid 16, type 20, whence 22, 24 bytes.
   * Linux (asm-generic x86_64/aarch64): type 0, whence 2, start 8, len
   * 16, pid 24, 32 bytes. Both carry an {@code off_t}, so the C struct
   * alignment is 8 on both; a guest base not 8-aligned refuses rather
   * than reading/writing fields through a misaligned span. The
   * {@code rd/wr/un} fields are the lock-type values in that guest
   * vocabulary, for input canonicalization and {@code GETLK} output
   * conversion.
   */
  private enum FlockLayout {
    DARWIN(24L, 0L, 8L, 16L, 20L, 22L, DARWIN_F_RDLCK, DARWIN_F_WRLCK, DARWIN_F_UNLCK),
    LINUX(32L, 8L, 16L, 24L, 0L, 2L, F_RDLCK, F_WRLCK, F_UNLCK);

    final long bytes;
    final long startOff;
    final long lenOff;
    final long pidOff;
    final long typeOff;
    final long whenceOff;
    final int rdVal;
    final int wrVal;
    final int unVal;

    FlockLayout(
        long bytes,
        long startOff,
        long lenOff,
        long pidOff,
        long typeOff,
        long whenceOff,
        int rdVal,
        int wrVal,
        int unVal) {
      this.bytes = bytes;
      this.startOff = startOff;
      this.lenOff = lenOff;
      this.pidOff = pidOff;
      this.typeOff = typeOff;
      this.whenceOff = whenceOff;
      this.rdVal = rdVal;
      this.wrVal = wrVal;
      this.unVal = unVal;
    }

    /** Canonicalizes one guest {@code l_type} value; null when outside the vocabulary. */
    LockKind kindOf(int guestType) {
      if (guestType == rdVal) {
        return LockKind.READ;
      }
      if (guestType == wrVal) {
        return LockKind.WRITE;
      }
      if (guestType == unVal) {
        return LockKind.UNLOCK;
      }
      return null;
    }

    /** The guest {@code l_type} value for one canonical kind (GETLK output). */
    int valueOf(LockKind kind) {
      return switch (kind) {
        case READ -> rdVal;
        case WRITE -> wrVal;
        case UNLOCK -> unVal;
      };
    }
  }

  /** One emulated OFD hold: the conflict identity plus writer/shared mode. */
  private record OfdLock(long dev, long ino, boolean forWriting) {}

  /**
   * Active OFD holds by fd. Separate from the {@code PosixFdTable}
   * FD-path table by design (see Note [W253 OFD File Locking]).
   * Every read and write happens under {@link PosixFdTable#lifecycleLock}.
   */
  private static final ConcurrentHashMap<Integer, OfdLock> OFD_LOCKS = new ConcurrentHashMap<>();

  /**
   * {@code int fcntl(int fd, int cmd, struct flock *flock)} — the real
   * variadic C ABI third argument is a {@code struct flock *} — for the
   * {@code LinuxOFD} row and, through this same shared API, the ZC15
   * {@code c_fcntl_lock} POSIX row: the whole-file lock, the blocking
   * lock, the {@code GETLK} query, and the {@code F_UNLCK} release over
   * the emulated in-process registry (see Note [W253 OFD File
   * Locking]). Never a kernel downcall.
   *
   * <p>The command selects BOTH the action and the guest layout (the
   * command vocabularies never overlap except the documented {@code 7}):
   * Darwin OFD 90/91/92 and Darwin POSIX 7/8/9 read the 24-byte Darwin
   * layout with Darwin lock types; Linux OFD 36/37/38 and Linux POSIX
   * 5/6 read the 32-byte Linux layout with Linux lock types. {@code 7}
   * resolves as Darwin {@code F_GETLK} here (the pinned frontend); a
   * caller carrying a Linux guest, whose {@code F_SETLKW} is also 7,
   * MUST use {@link #fcntlOfdLock(long, long, Addr, boolean)} with
   * {@code darwinLayout=false} so the vocabulary is never guessed from
   * buffer bytes. POSIX commands routed here inherit the per-description
   * OFD conflict semantics of the shared registry (see the Note).
   *
   * @param fd file descriptor (int32 lane)
   * @param cmd a lock command in either guest vocabulary (see above)
   * @param flock NATIVE 8-aligned {@link Addr} holding the guest-layout
   *     {@code struct flock} (validated before any effect; the query form
   *     is output-validated for the writeback, the set forms are
   *     input-validated and never write the buffer)
   * @return 0, or -1 with errno set ({@code EAGAIN} on a nonblocking
   *     conflict, {@code EINVAL} on an unknown command, bad type,
   *     range, or whence, the {@code fstat} errno on an unfstatable
   *     fd, {@code EINTR} on an interrupted blocking wait)
   */
  public static int fcntlOfdLock(long fd, long cmd, Addr flock) {
    int ifd = checkedFd(fd, "fcntlOfdLock");
    if (cmd != (int) cmd) {
      throw refuseFcntlCmd(cmd);
    }
    int icmd = (int) cmd;
    FlockLayout layout;
    LockAction action;
    if (icmd == DARWIN_F_OFD_SETLK || icmd == DARWIN_F_SETLK) {
      layout = FlockLayout.DARWIN;
      action = LockAction.SETLK;
    } else if (icmd == DARWIN_F_OFD_SETLKW || icmd == DARWIN_F_SETLKW) {
      layout = FlockLayout.DARWIN;
      action = LockAction.SETLKW;
    } else if (icmd == DARWIN_F_OFD_GETLK || icmd == DARWIN_F_GETLK) {
      layout = FlockLayout.DARWIN;
      action = LockAction.GETLK;
    } else if (icmd == F_OFD_SETLK || icmd == LINUX_F_SETLK) {
      layout = FlockLayout.LINUX;
      action = LockAction.SETLK;
    } else if (icmd == F_OFD_SETLKW) {
      layout = FlockLayout.LINUX;
      action = LockAction.SETLKW;
    } else if (icmd == F_OFD_GETLK || icmd == LINUX_F_GETLK) {
      layout = FlockLayout.LINUX;
      action = LockAction.GETLK;
    } else {
      DeviceErrno.set(DeviceErrno.EINVAL);
      return -1;
    }
    return fcntlOfdLock(ifd, action, layout, flock);
  }

  /**
   * Explicit-layout form of {@link #fcntlOfdLock(long, long, Addr)}: the
   * caller (which knows its wrapper's guest vocabulary — Darwin for the
   * pinned frontend's ZC0/ZC15 rows, Linux for a Linux frontend) pins
   * the layout, so the ambiguous {@code 7} (Darwin {@code F_GETLK} vs
   * Linux {@code F_SETLKW}) is resolved by the caller, never by sniffing
   * buffer bytes. Within the pinned layout both the OFD and the POSIX
   * command numbers of that vocabulary are accepted; every other
   * command is {@code EINVAL}. All other semantics (validation,
   * interruptible blocking wait, errno) are identical to the
   * three-argument form.
   *
   * @param darwinLayout true for the Darwin vocabulary/layout, false for Linux
   */
  public static int fcntlOfdLock(long fd, long cmd, Addr flock, boolean darwinLayout) {
    int ifd = checkedFd(fd, "fcntlOfdLock");
    if (cmd != (int) cmd) {
      throw refuseFcntlCmd(cmd);
    }
    int icmd = (int) cmd;
    FlockLayout layout = darwinLayout ? FlockLayout.DARWIN : FlockLayout.LINUX;
    LockAction action;
    if (darwinLayout) {
      if (icmd == DARWIN_F_OFD_SETLK || icmd == DARWIN_F_SETLK) {
        action = LockAction.SETLK;
      } else if (icmd == DARWIN_F_OFD_SETLKW || icmd == DARWIN_F_SETLKW) {
        action = LockAction.SETLKW;
      } else if (icmd == DARWIN_F_OFD_GETLK || icmd == DARWIN_F_GETLK) {
        action = LockAction.GETLK;
      } else {
        DeviceErrno.set(DeviceErrno.EINVAL);
        return -1;
      }
    } else {
      if (icmd == F_OFD_SETLK || icmd == LINUX_F_SETLK) {
        action = LockAction.SETLK;
      } else if (icmd == F_OFD_SETLKW || icmd == LINUX_F_SETLKW) {
        action = LockAction.SETLKW;
      } else if (icmd == F_OFD_GETLK || icmd == LINUX_F_GETLK) {
        action = LockAction.GETLK;
      } else {
        DeviceErrno.set(DeviceErrno.EINVAL);
        return -1;
      }
    }
    return fcntlOfdLock(ifd, action, layout, flock);
  }

  /** Shared worker: canonical kind in, guest-layout fields at the seam. */
  private static int fcntlOfdLock(int ifd, LockAction action, FlockLayout layout, Addr flock) {
    boolean query = action == LockAction.GETLK;
    MemorySegment span = ofdFlockSlice(flock, query, layout);
    int guestType = Short.toUnsignedInt(span.get(ValueLayout.JAVA_SHORT, layout.typeOff));
    int whence = Short.toUnsignedInt(span.get(ValueLayout.JAVA_SHORT, layout.whenceOff));
    long start = span.get(ValueLayout.JAVA_LONG, layout.startOff);
    long len = span.get(ValueLayout.JAVA_LONG, layout.lenOff);
    if (whence != 0 || start != 0L || len != 0L) {
      DeviceErrno.set(DeviceErrno.EINVAL);
      return -1;
    }
    LockKind kind = layout.kindOf(guestType);
    if (kind == null) {
      DeviceErrno.set(DeviceErrno.EINVAL);
      return -1;
    }
    if (query) {
      return ofdGetlk(span, ifd, kind, layout);
    }
    if (kind == LockKind.UNLOCK) {
      ofdUnlock(ifd);
      return 0;
    }
    boolean wantWrite = kind == LockKind.WRITE;
    if (action == LockAction.SETLK) {
      return ofdSetlk(ifd, wantWrite);
    }
    return ofdSetlkw(ifd, wantWrite);
  }

  /** Cold misaligned-flock-base refusal constructor (struct alignment is 8). */
  private static IllegalStateException refuseMisalignedFlock(long offset) {
    return new IllegalStateException(
        "REFUSED: PosixFdOps fcntlOfdLock flock base offset "
            + offset
            + " is not 8-aligned (struct flock alignment)");
  }

  /**
   * The validated guest-layout {@code struct flock} span (exact layout
   * size — never a weakened smaller span): direction-aware checks
   * BEFORE any effect (the query form writes back, so read-only targets
   * refuse; the set forms only read). Refusals throw with errno
   * untouched. The lifted-cell probe uses the precomputed OFD label.
   */
  private static MemorySegment ofdFlockSlice(Addr flock, boolean output, FlockLayout layout) {
    if (flock == null) {
      throw refuseNullAddr("fcntlOfdLock");
    }
    if (flock.profile() != Addr.Profile.NATIVE) {
      throw refuseNonNative("fcntlOfdLock");
    }
    if (!(flock.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw refuseClosedOwner("fcntlOfdLock");
    }
    long offset = flock.token;
    long size = seg.byteSize();
    if (offset < 0L
        || Long.compareUnsigned(offset, size) > 0
        || Long.compareUnsigned(layout.bytes, size - offset) > 0) {
      throw refuseOverrun("fcntlOfdLock", offset, layout.bytes, size);
    }
    if ((offset & 7L) != 0L) {
      throw refuseMisalignedFlock(offset);
    }
    if (output && seg.segment().isReadOnly()) {
      throw refuseReadOnly("fcntlOfdLock");
    }
    if (seg.hasLiftedCells()) {
      flock.refuseIfLiftedIntersect(LiftedLabel.OFD.text, offset, layout.bytes);
    }
    return seg.segment().asSlice(offset, layout.bytes);
  }

  /**
   * Whether an OFD request conflicts with a recorded hold on the same
   * identity from another fd. Exclusive wants conflict with anything;
   * shared wants conflict only with exclusive. Same-fd holds never
   * conflict here: the set path converts them (kernel replace
   * semantics). Caller holds the lifecycle lock.
   */
  private static boolean ofdConflictsLocked(int fd, long dev, long ino, boolean wantWrite) {
    for (java.util.Map.Entry<Integer, OfdLock> e : OFD_LOCKS.entrySet()) {
      if (e.getKey().intValue() == fd) {
        continue;
      }
      OfdLock other = e.getValue();
      if (other.dev() == dev && other.ino() == ino && (wantWrite || other.forWriting())) {
        return true;
      }
    }
    return false;
  }

  /**
   * The blocker type on a conflicting identity, or -1 when nothing
   * conflicts. A shared request yields to an exclusive holder only;
   * an exclusive request yields to any holder (first hit wins: the
   * Haskell side only branches on blocked vs free). Caller holds the
   * lifecycle lock.
   */
  private static LockKind ofdBlockerLocked(int fd, long dev, long ino, boolean wantWrite) {
    for (java.util.Map.Entry<Integer, OfdLock> e : OFD_LOCKS.entrySet()) {
      if (e.getKey().intValue() == fd) {
        continue;
      }
      OfdLock other = e.getValue();
      if (other.dev() == dev && other.ino() == ino && (wantWrite || other.forWriting())) {
        return other.forWriting() ? LockKind.WRITE : LockKind.READ;
      }
    }
    return null;
  }

  /**
   * The kernel-authoritative {@code (dev, ino)} identity of an open fd
   * via {@code fstat} plus the canonical stat offsets (identity-grade:
   * equality only). Returns null on {@code fstat} failure with the
   * {@code fstat} errno already published. The scratch stat is always
   * freed. Caller holds the lifecycle lock (fd meaning cannot change
   * under the stat plus the registry commit).
   */
  private static long[] ofdIdentityLocked(int fd) {
    if (PosixStatFieldsOps.stDevWidth() != 4 || PosixStatFieldsOps.stInoWidth() != 8) {
      throw new IllegalStateException(
          "REFUSED: PosixFdOps fcntlOfdLock identity needs dev32+ino64 stat widths");
    }
    Addr stat = MallocOps.malloc(PosixTermOps.statStructSize());
    try {
      if (PosixTermOps.fstat(fd, stat) == -1) {
        return null;
      }
      NativeSegment seg = (NativeSegment) stat.owner;
      long base = stat.token;
      long dev =
          Integer.toUnsignedLong(seg.getInt(base + PosixStatFieldsOps.stDevOff()));
      long ino = seg.getLong(base + PosixStatFieldsOps.stInoOff());
      return new long[] {dev, ino};
    } finally {
      MallocOps.free(stat);
    }
  }

  /**
   * The {@code GETLK} query (OFD or POSIX command, either guest
   * vocabulary): reports the blocker type converted back into the
   * guest {@code l_type} value at the guest {@code l_type}/{@code
   * l_pid} offsets (pid 0, documented unknown) or the guest {@code
   * F_UNLCK} value, never mutates the registry, never touches errno.
   */
  private static int ofdGetlk(MemorySegment span, int fd, LockKind kind, FlockLayout layout) {
    Object guard = PosixFdTable.lifecycleLock();
    synchronized (guard) {
      if (kind == LockKind.UNLOCK) {
        span.set(ValueLayout.JAVA_SHORT, layout.typeOff, (short) layout.valueOf(LockKind.UNLOCK));
        return 0;
      }
      long[] id = ofdIdentityLocked(fd);
      if (id == null) {
        return -1;
      }
      LockKind blocker = ofdBlockerLocked(fd, id[0], id[1], kind == LockKind.WRITE);
      if (blocker == null) {
        span.set(ValueLayout.JAVA_SHORT, layout.typeOff, (short) layout.valueOf(LockKind.UNLOCK));
        return 0;
      }
      span.set(ValueLayout.JAVA_SHORT, layout.typeOff, (short) layout.valueOf(blocker));
      span.set(ValueLayout.JAVA_INT, layout.pidOff, 0);
      return 0;
    }
  }

  /**
   * The nonblocking {@code SETLK} lock: records the hold (same-fd
   * re-lock converts) or refuses the conflict with {@code EAGAIN}.
   */
  private static int ofdSetlk(int fd, boolean wantWrite) {
    Object guard = PosixFdTable.lifecycleLock();
    synchronized (guard) {
      long[] id = ofdIdentityLocked(fd);
      if (id == null) {
        return -1;
      }
      if (ofdConflictsLocked(fd, id[0], id[1], wantWrite)) {
        DeviceErrno.set(DeviceErrno.EAGAIN);
        return -1;
      }
      OFD_LOCKS.put(Integer.valueOf(fd), new OfdLock(id[0], id[1], wantWrite));
      return 0;
    }
  }

  /**
   * The blocking {@code SETLKW} lock: parks on the lifecycle
   * monitor until the identity frees (spurious-safe re-check; a Java
   * interrupt surfaces as {@code EINTR} for the Haskell retry loop,
   * like a signal during the native call). Holds the capability while
   * waiting, like the synchronous open leg on a slow filesystem. The
   * interruptible semantics are vocabulary-independent: OFD and POSIX
   * blocking commands in either layout land here.
   */
  private static int ofdSetlkw(int fd, boolean wantWrite) {
    Object guard = PosixFdTable.lifecycleLock();
    synchronized (guard) {
      for (;;) {
        long[] id = ofdIdentityLocked(fd);
        if (id == null) {
          return -1;
        }
        if (!ofdConflictsLocked(fd, id[0], id[1], wantWrite)) {
          OFD_LOCKS.put(Integer.valueOf(fd), new OfdLock(id[0], id[1], wantWrite));
          return 0;
        }
        try {
          guard.wait();
        } catch (InterruptedException interrupted) {
          Thread.currentThread().interrupt();
          DeviceErrno.set(DeviceErrno.EINTR);
          return -1;
        }
      }
    }
  }

  /** The {@code F_UNLCK} release: drops the fd hold (absent is a silent 0). */
  private static void ofdUnlock(int fd) {
    Object guard = PosixFdTable.lifecycleLock();
    synchronized (guard) {
      ofdReleaseLocked(fd);
    }
  }

  /**
   * Drops one fd's OFD hold after its meaning changed (close,
   * dup2-target, open-recycle, dup-fresh: kernel close semantics kill
   * OFD locks, so the map must never outlive the kernel state). Wakes
   * blocking waiters only when a hold actually left. Caller holds the
   * lifecycle lock.
   */
  private static void ofdReleaseLocked(int fd) {
    if (OFD_LOCKS.remove(Integer.valueOf(fd)) != null) {
      PosixFdTable.lifecycleLock().notifyAll();
    }
  }

  /**
   * W250 fcntl/open const legs (pure, errno untouched, no park). The
   * {@code f_} commands agree on Darwin and Linux; the {@code o_} flags
   * ride the {@code PosixSignalOps} OS pins the interpreter path uses
   * (see {@code MallocOps.invokeForeign}). The C int result returns via
   * the established {@code i2l} convention at the call site. See Note
   * [W250 Fcntl Open].
   */
  public static int fcntlGetfl() {
    return 3;
  }

  /** {@code F_SETFL}: 4 on every profile. Pure constant, errno untouched. */
  public static int fcntlSetfl() {
    return 4;
  }

  /** {@code O_NONBLOCK}: the OS-pinned bit. Pure constant, errno untouched. */
  public static int oNonblock() {
    return PosixSignalOps.oNonblock();
  }

  /** {@code O_RDONLY}: 0 on every profile. Pure constant, errno untouched. */
  public static int oRdonly() {
    return 0;
  }

  /** {@code O_WRONLY}: 1 on every profile. Pure constant, errno untouched. */
  public static int oWronly() {
    return 1;
  }

  /** {@code O_RDWR}: 2 on every profile. Pure constant, errno untouched. */
  public static int oRdwr() {
    return 2;
  }

  /** {@code O_APPEND}: the OS-pinned bit. Pure constant, errno untouched. */
  public static int oAppend() {
    return PosixSignalOps.oAppend();
  }

  /** {@code O_CREAT}: the OS-pinned bit. Pure constant, errno untouched. */
  public static int oCreat() {
    return PosixSignalOps.oCreat();
  }

  /** {@code O_NOCTTY}: the OS-pinned bit. Pure constant, errno untouched. */
  public static int oNoctty() {
    return PosixSignalOps.oNoctty();
  }

  /** {@code O_NOFOLLOW}: the OS-pinned bit. Pure constant, errno untouched. */
  public static int oNofollow() {
    return PosixOpenFlags.O_NOFOLLOW;
  }

  /** {@code O_DIRECTORY}: the OS-pinned bit. Pure constant, errno untouched. */
  public static int oDirectory() {
    return PosixOpenFlags.O_DIRECTORY;
  }

  /** {@code O_CLOEXEC}: the OS-pinned bit. Pure constant, errno untouched. */
  public static int oCloexec() {
    return PosixOpenFlags.O_CLOEXEC;
  }

  /** {@code O_SYNC}: the OS-pinned bit. Pure constant, errno untouched. */
  public static int oSync() {
    return PosixOpenFlags.O_SYNC;
  }

  /**
   * {@code int poll(struct pollfd* fds, nfds_t nfds, int timeout)}:
   * real {@code poll(2)} over the caller's NATIVE {@code struct pollfd}
   * array (8-byte stride: int fd, short events, short revents; revents
   * written back in place, so pipe EOF arrives as
   * {@code POLLIN|POLLHUP} — classify with {@link DevicePoll}). The
   * span is output-validated ({@code nfds * 8} bytes) before the call;
   * negative {@code nfds} or an overflowing byte count refuses loudly
   * with no syscall. {@code nfds == 0} with a null Addr is the C sleep
   * shape ({@code poll(NULL, 0, timeout)}): the kernel call runs over a
   * null segment and answers 0 at the deadline (w284). Negative timeouts canonicalize to {@code -1}
   * (infinite) and oversized finite timeouts clamp to the C int
   * ceiling, exactly like {@link DevicePoll#clampPollMillis}.
   *
   * @return number of ready fds, 0 on timeout, or -1 with errno set
   */
  public static int poll(Addr fds, long nfds, long timeoutMs) {
    if (nfds < 0L) {
      throw refusePollNfds(nfds);
    }
    final long bytes;
    try {
      bytes = Math.multiplyExact(nfds, 8L);
    } catch (ArithmeticException overflow) {
      throw refusePollNfds(nfds);
    }
    MethodHandle h = handle(POLL, "poll");
    // w284: nfds==0 + null Addr is the C sleep shape, not a refusal.
    MemorySegment set = (nfds == 0L && fds == null)
        ? MemorySegment.NULL
        : storageSlice(fds, bytes, "poll", true);
    int timeout = (int) DevicePoll.clampPollMillis(timeoutMs);
    MemorySegment state = ERRNO_STATE.get();
    try {
      int rc = (int) h.invokeExact(state, set, nfds, timeout);
      if (rc < 0) {
        DeviceErrno.set(capturedErrno(state));
      }
      return rc;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("poll", t);
    }
  }

  private static IllegalStateException refusePollNfds(long nfds) {
    return new IllegalStateException("REFUSED: PosixFdOps poll nfds " + nfds + " is invalid");
  }

  /** Pinned {@code kqueue()} leg (delegates to {@link FdWaitOps}). */
  public static int kqueue() {
    return FdWaitOps.nativeKqueue();
  }

  /** Pinned {@code kevent()} leg (delegates to {@link FdWaitOps}). */
  public static int nativeKevent(long kqfd, Object changelist, long nchanges,
      Object eventlist, Object timespec) {
    return FdWaitOps.nativeKevent(kqfd, changelist, nchanges, eventlist, timespec);
  }

  /** B3 I/O hot-path cold outlining: cold out-of-int32-lane open-flags refusal. */
  private static IllegalStateException refuseOpenFlags(long flags) {
    return new IllegalStateException(
        "REFUSED: PosixFdOps open flags " + flags + " outside the int32 lane");
  }

  /** B3 I/O hot-path cold outlining: cold out-of-int32-lane open-mode refusal. */
  private static IllegalStateException refuseOpenMode(long mode) {
    return new IllegalStateException(
        "REFUSED: PosixFdOps open mode " + mode + " outside the int32 lane");
  }

  /** B3 I/O hot-path cold outlining: cold out-of-int32-lane fcntl-command refusal. */
  private static IllegalStateException refuseFcntlCmd(long cmd) {
    return new IllegalStateException(
        "REFUSED: PosixFdOps fcntl cmd " + cmd + " outside the int32 lane");
  }

  /**
   * The NUL-terminated path slice for {@link #open}: direction-aware
   * validation BEFORE any syscall. Refuses null, non-NATIVE profiles,
   * closed/missing owners, negative offsets, and any FULL-range
   * intersection of {@code [offset, nul]} with a registered lifted cell
   * (an input source must not read lifted cells' non-authoritative
   * bytes); a missing NUL inside the owner's remaining span refuses
   * before any native call with errno untouched. On refusal there is no
   * native call and errno is untouched.
   */
  private static MemorySegment openPathSlice(Addr path) {
    return pathSlice(path, "open", LiftedLabel.OPEN);
  }

  /**
   * W286 generalized NUL-terminated path slice (the {@code open} discipline
   * above, per-op refusal/probe labels): stat/lstat/access/creat/chmod
   * paths ride the same bounded scan with no syscall on refusal.
   */
  private static MemorySegment pathSlice(Addr path, String what, LiftedLabel label) {
    // B3 I/O hot-path cold outlining: every refusal below rides a cold
    // helper so this entry carries zero string concatenation.
    if (path == null) {
      throw refuseNullAddr(what);
    }
    if (path.profile() != Addr.Profile.NATIVE) {
      throw refuseNonNative(what);
    }
    if (!(path.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw refuseClosedOwner(what);
    }
    long offset = path.token;
    long size = seg.byteSize();
    if (offset < 0L || Long.compareUnsigned(offset, size) > 0) {
      throw refuseOverrun(what, offset, 0L, size);
    }
    // Bounded NUL scan (the owner's remaining span is the bound): every
    // byte is probed through the segment, never past it.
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
      throw refuseOpenNoNul(remaining);
    }
    // Input-direction lifted probe over exactly the bytes the kernel
    // reads (the NUL terminator rides along, never past it).
    probeLifted(path, label, seg, offset, len + 1);
    return mem.asSlice(offset, len + 1);
  }

  /** B3 I/O hot-path cold outlining: cold unterminated-path refusal. */
  private static IllegalStateException refuseOpenNoNul(long remaining) {
    return new IllegalStateException(
        "REFUSED: PosixFdOps open path has no NUL in " + remaining + " bytes");
  }

  /**
   * Note [W254 Timer Wakeup Errno]
   *
   * <p>The RTS event manager owns two kernel fds per process: the timer
   * manager's control fd (timerfd/eventfd the manager polls) and the I/O
   * manager's wakeup fd (the eventfd that wakes a blocked poll). Base
   * publishes them through two synchronous setters ({@code
   * GHC.Internal.Event.TimerManager.setTimerManagerControlFd} and {@code
   * GHC.Internal.Event.Thread.setIOManagerWakeupFd}, each {@code CInt ->
   * IO ()}); the native setters just store the int ({@code
   * rts/Event.c}), so this backend stores them in two process-wide
   * atomics instead of a downcall. The registry answers identically on
   * every host (no kernel object is created here; the fds themselves are
   * created and owned by the Haskell side exactly as on native).
   *
   * <p>{@code -1} is the native disabled sentinel (no manager bound yet)
   * and the initial value of both cells; any other int32 value,
   * including {@code 0}/{@code 1}/{@code 2}, stores verbatim (the
   * program owns its fds, exactly like {@link #close}). Out-of-int32
   * lane values refuse loudly before any store. The setters never
   * consult or publish {@link DeviceErrno}: a registry publish is not a
   * syscall and C {@code errno} is untouched, matching native.
   *
   * <p>{@code __hscore_set_errno} ({@code
   * GHC.Internal.Foreign.C.Error}, {@code CInt -> IO ()}) writes the
   * same fiber/host cell {@code __hscore_get_errno} reads ({@link
   * DeviceErrno}): set-then-get round-trips, and a later failing
   * downcall overwrites the cell exactly like C. No native {@code
   * errno} is published (there is no downcall on this leg); the
   * int32 lane is enforced like the fd setters.
   */
  private static final AtomicInteger TIMER_MANAGER_CONTROL_FD = new AtomicInteger(-1);

  /** The I/O-manager wakeup fd registry cell; {@code -1} while unbound. */
  private static final AtomicInteger IO_MANAGER_WAKEUP_FD = new AtomicInteger(-1);

  /**
   * {@code setTimerManagerControlFd(int32)}: publish the timer-manager
   * control fd. No park, no downcall, errno untouched.
   */
  public static void setTimerManagerControlFd(long fd) {
    TIMER_MANAGER_CONTROL_FD.set(checkedRegistryFd(fd, "setTimerManagerControlFd"));
  }

  /** Reads back the last published timer-manager control fd ({@code -1} while unbound). */
  public static int getTimerManagerControlFd() {
    return TIMER_MANAGER_CONTROL_FD.get();
  }

  /**
   * {@code setIOManagerWakeupFd(int32)}: publish the I/O-manager wakeup
   * fd. No park, no downcall, errno untouched.
   */
  public static void setIOManagerWakeupFd(long fd) {
    IO_MANAGER_WAKEUP_FD.set(checkedRegistryFd(fd, "setIOManagerWakeupFd"));
  }

  /** Reads back the last published I/O-manager wakeup fd ({@code -1} while unbound). */
  public static int getIOManagerWakeupFd() {
    return IO_MANAGER_WAKEUP_FD.get();
  }

  /**
   * {@code __hscore_set_errno(int32)}: write the fiber/host errno cell.
   * No park, no downcall; the write itself is the errno effect.
   */
  public static void setErrno(long value) {
    if (value != (int) value) {
      throw new IllegalStateException(
          "REFUSED: PosixFdOps setErrno value " + value + " outside the int32 lane");
    }
    DeviceErrno.set((int) value);
  }

  /** Narrows a registry fd with an out-of-lane refusal backstop. */
  private static int checkedRegistryFd(long fd, String what) {
    if (fd != (int) fd) {
      throw new IllegalStateException(
          "REFUSED: PosixFdOps " + what + " fd " + fd + " outside the int32 lane");
    }
    return (int) fd;
  }

  /*
   * Note [W270 pipe2 leg]
   * ~~~~~~~~~~~~~~~~~~~~~~
   * The event-manager wakeup/control pairs are created with pipe(2)
   * (GHC.Internal.System.Posix / Event.Manager), the one POSIX fd row
   * this lane still lacked: every other fd verb existed, so programs
   * reaching pipe creation link-refused at admission. pipe2(2) is
   * bound lazily and optionally (never in the mandatory NAMES set, so
   * a libc without it cannot fail the whole profile): pipe2 where the
   * candidate provides it, else the pipe(2) fallback with the
   * O_CLOEXEC/O_NONBLOCK bits applied by fcntl F_SETFD/F_SETFL — the
   * same kernel-visible flags, answered identically on Darwin (whose
   * libSystem symbol set varies by release) and Linux. Only the two
   * pipe2 flag bits admit; any other bit is the kernel's EINVAL
   * (-1, cell set, no call), never a silent truncation. The fd pair
   * lands in an output-validated NATIVE Addr (8 bytes, two int32);
   * success mirror-commits both numbers under the lifecycle lock
   * exactly like open/dup, and preserves errno.
   */

  /** Lazily resolved {pipe2-or-null, pipe-or-null} handles; empty until first use. Native profile only. */
  private static volatile MethodHandle[] pipeHandles;

  @SuppressWarnings("restricted")
  private static MethodHandle[] pipeHandles() {
    MethodHandle[] h = pipeHandles;
    if (h != null) {
      return h;
    }
    synchronized (SELECT_LOCK) {
      h = pipeHandles;
      if (h != null) {
        return h;
      }
      PosixFdOps.requireNativeProfile();
      MethodHandle pipe2 = null;
      MethodHandle pipe = null;
      FunctionDescriptor desc2 = FunctionDescriptor.of(
          ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.JAVA_INT);
      FunctionDescriptor desc1 = FunctionDescriptor.of(
          ValueLayout.JAVA_INT, ValueLayout.ADDRESS);
      for (String candidate : PosixLibcLookup.candidates()) {
        SymbolLookup lookup;
        try {
          lookup = SymbolLookup.libraryLookup(candidate, Arena.global());
        } catch (RuntimeException e) {
          continue;
        }
        if (pipe2 == null) {
          var found = lookup.find("pipe2");
          if (found.isPresent()) {
            try {
              pipe2 = Linker.nativeLinker().downcallHandle(
                  found.get(), desc2, Linker.Option.captureCallState("errno"));
            } catch (RuntimeException e) {
              pipe2 = null;
            }
          }
        }
        if (pipe == null) {
          var found = lookup.find("pipe");
          if (found.isPresent()) {
            try {
              pipe = Linker.nativeLinker().downcallHandle(
                  found.get(), desc1, Linker.Option.captureCallState("errno"));
            } catch (RuntimeException e) {
              pipe = null;
            }
          }
        }
        if (pipe2 != null || pipe != null) {
          break;
        }
      }
      h = new MethodHandle[] {pipe2, pipe};
      pipeHandles = h;
      return h;
    }
  }

  /**
   * {@code int pipe2(int fds[2], int flags)}: creates a pipe, writes
   * the read end at {@code fds[0]} and the write end at {@code fds[1]}
   * (int32 lanes), returning 0. Unsupported flag bits return {@code -1}
   * with {@code EINVAL} and no call, like the kernel; a libc with
   * neither symbol returns {@code -1} with {@code ENOSYS}. The output
   * Addr must be NATIVE with at least 8 bytes in span (the
   * {@code storageSlice} output discipline); malformed storage refuses
   * loudly before any syscall.
   *
   * @return 0 on success (errno preserved), or -1 with errno set
   */
  public static int pipe2(Addr fds, long flags) {
    MallocOps.flushCStdioIfNeeded();
    if (flags != (int) flags) {
      throw refuseOpenFlags(flags);
    }
    int iflags = (int) flags;
    int cloexec = PosixOpenFlags.O_CLOEXEC;
    int nonblock = PosixSignalOps.oNonblock();
    if ((iflags & ~(cloexec | nonblock)) != 0) {
      DeviceErrno.set(DeviceErrno.EINVAL);
      return -1;
    }
    MemorySegment seg = storageSlicePipe2(fds);
    MethodHandle[] h = pipeHandles();
    if (h[0] == null && h[1] == null) {
      DeviceErrno.set("Mac OS X".equals(System.getProperty("os.name")) ? 78 : 38);
      return -1;
    }
    synchronized (PosixFdTable.lifecycleLock()) {
      MemorySegment state = ERRNO_STATE.get();
      int rc;
      try {
        if (h[0] != null) {
          rc = (int) h[0].invokeExact(state, seg, iflags);
        } else {
          rc = (int) h[1].invokeExact(state, seg);
          if (rc == 0 && !applyPipeFallbackFlags(seg, iflags, cloexec, nonblock)) {
            // w277-s3c: requested O_CLOEXEC/O_NONBLOCK could not be applied;
            // returning success would leak non-cloexec ends into exec'd
            // children (peers then never see EOF). Fail closed like the
            // kernel: close both ends, publish the fcntl errno, answer -1.
            int savedErrno = DeviceErrno.get();
            int rfd = seg.get(ValueLayout.JAVA_INT, 0L);
            int wfd = seg.get(ValueLayout.JAVA_INT, 4L);
            close(rfd);
            close(wfd);
            DeviceErrno.set(savedErrno != 0 ? savedErrno : DeviceErrno.EIO);
            return -1;
          }
        }
      } catch (IllegalStateException e) {
        throw e;
      } catch (Throwable t) {
        throw failed("pipe2", t);
      }
      if (rc < 0) {
        DeviceErrno.set(capturedErrno(state));
        return -1;
      }
      int rfd = seg.get(ValueLayout.JAVA_INT, 0L);
      int wfd = seg.get(ValueLayout.JAVA_INT, 4L);
      PosixFdTable.noteOpened(rfd);
      ofdReleaseLocked(rfd);
      PosixFdTable.noteOpened(wfd);
      ofdReleaseLocked(wfd);
      return 0;
    }
  }

  /**
   * pipe(2) fallback flag application (see Note [W270 pipe2 leg]).
   * w277-s3c: every requested flag must actually land; any fcntl refusal
   * answers false so the caller fails closed instead of silently returning
   * a pipe without the requested O_CLOEXEC/O_NONBLOCK semantics.
   */
  private static boolean applyPipeFallbackFlags(
      MemorySegment seg, int iflags, int cloexec, int nonblock) {
    int rfd = seg.get(ValueLayout.JAVA_INT, 0L);
    int wfd = seg.get(ValueLayout.JAVA_INT, 4L);
    int[] pair = {rfd, wfd};
    for (int fd : pair) {
      if ((iflags & cloexec) != 0 && fcntlWrite(fd, fcntlSetfd(), 1L) != 0) {
        return false;
      }
      if ((iflags & nonblock) != 0) {
        int fl = fcntlRead(fd, fcntlGetfl());
        if (fl < 0 || fcntlWrite(fd, fcntlSetfl(), (long) (fl | nonblock)) != 0) {
          return false;
        }
      }
    }
    return true;
  }

  /** Output-validated 8-byte fd-pair slice for {@link #pipe2} (cold label). */
  private static MemorySegment storageSlicePipe2(Addr fds) {
    if (fds == null) {
      throw refuseNullAddr("pipe2");
    }
    if (fds.profile() != Addr.Profile.NATIVE) {
      throw refuseNonNative("pipe2");
    }
    if (!(fds.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw refuseClosedOwner("pipe2");
    }
    long offset = fds.token;
    long size = seg.byteSize();
    if (offset < 0L
        || Long.compareUnsigned(offset, size) > 0
        || Long.compareUnsigned(8L, size - offset) > 0) {
      throw refuseOverrun("pipe2", offset, 8L, size);
    }
    if (seg.segment().isReadOnly()) {
      throw refuseReadOnly("pipe2");
    }
    if (seg.hasLiftedCells()) {
      fds.refuseIfLiftedIntersect("PosixFdOps pipe2", offset, 8L);
    }
    return seg.segment().asSlice(offset, 8L);
  }

  /*
   * Note [W286 Path Ops]
   * ~~~~~~~~~~~~~~~~~~~~~
   * The remaining {@code GHC.Internal.System.Posix.Internals} /
   * {@code GHC.Internal.System.IO} path rows ({@code c_stat}/
   * {@code __hscore_stat}, {@code lstat}/ {@code __hscore_lstat},
   * {@code c_access}, {@code c_umask}, {@code c_pipe}, {@code c_creat},
   * {@code c_chmod}, and the {@code openBinaryTempFile5} {@code
   * __hscore_open} O_CREAT|O_EXCL shape above) share one lazy FFM
   * binding, resolved per symbol from the frozen candidates exactly
   * like {@link #pipeHandles} (never in the mandatory NAMES set, so a
   * libc missing one row cannot fail the whole profile). stat/lstat
   * resolve through {@link PosixStatFieldsOps#resolvedStatSymbol}
   * (Darwin x86_64 {@code $INODE64}, bare elsewhere) with a bare-name
   * fallback. Paths ride {@link #pathSlice}; stat buffers are
   * output-validated at the pinned {@code sizeof(struct stat)} span;
   * mode lanes refuse outside int32 before any syscall. Success
   * preserves errno; {@code -1} publishes the captured C errno;
   * {@code creat} mirror-commits like {@code open}; {@code umask}
   * returns the previous mask and never fails, like C.
   */

  private static final int P_STAT = 0;
  private static final int P_LSTAT = 1;
  private static final int P_ACCESS = 2;
  private static final int P_UMASK = 3;
  private static final int P_CREAT = 4;
  private static final int P_CHMOD = 5;
  // W296: utimensat(2)/lutimes(2)/utime(2) timestamp setters (appended
  // rows only; the six frozen indices above never move).
  private static final int P_UTIMENSAT = 6;
  private static final int P_LUTIMES = 7;
  private static final int P_UTIME = 8;
  // W298: openat(2)/mkfifo(2)/_NSGetExecutablePath(3) (appended rows only;
  // the nine frozen indices above never move). openat is variadic in libc
  // (mode rides only with O_CREAT/O_TMPFILE): firstVariadicArg(3).
  private static final int P_OPENAT = 9;
  private static final int P_MKFIFO = 10;
  private static final int P_NSGETEXEC = 11;
  private static volatile MethodHandle[] pathOpHandles;

  @SuppressWarnings("restricted")
  private static MethodHandle[] pathOpHandles() {
    MethodHandle[] h = pathOpHandles;
    if (h != null) {
      return h;
    }
    synchronized (SELECT_LOCK) {
      h = pathOpHandles;
      if (h != null) {
        return h;
      }
      PosixFdOps.requireNativeProfile();
      String[] logical = {
        "stat", "lstat", "access", "umask", "creat", "chmod",
        "utimensat", "lutimes", "utime", "openat", "mkfifo", "_NSGetExecutablePath",
      };
      FunctionDescriptor[] descs = {
        FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.ADDRESS),
        FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.ADDRESS),
        FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.JAVA_INT),
        FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.JAVA_INT),
        FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.JAVA_INT),
        FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.JAVA_INT),
        // int utimensat(int, const char*, const struct timespec[2], int)
        FunctionDescriptor.of(
            ValueLayout.JAVA_INT, ValueLayout.JAVA_INT, ValueLayout.ADDRESS,
            ValueLayout.ADDRESS, ValueLayout.JAVA_INT),
        // int lutimes(const char*, const struct timeval[2])
        FunctionDescriptor.of(
            ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.ADDRESS),
        // int utime(const char*, const struct utimbuf*)
        FunctionDescriptor.of(
            ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.ADDRESS),
        // int openat(int, const char*, int, ...): fixed use with mode last.
        FunctionDescriptor.of(
            ValueLayout.JAVA_INT, ValueLayout.JAVA_INT, ValueLayout.ADDRESS,
            ValueLayout.JAVA_INT, ValueLayout.JAVA_INT),
        // int mkfifo(const char*, mode_t)
        FunctionDescriptor.of(
            ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.JAVA_INT),
        // int _NSGetExecutablePath(char*, uint32_t*) (Darwin libSystem only)
        FunctionDescriptor.of(
            ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.ADDRESS),
      };
      h = new MethodHandle[logical.length];
      for (int i = 0; i < logical.length; i++) {
        String[] syms = i < 2
            ? new String[] {PosixStatFieldsOps.resolvedStatSymbol(logical[i]), logical[i]}
            : new String[] {logical[i]};
        for (String candidate : PosixLibcLookup.candidates()) {
          SymbolLookup lookup;
          try {
            lookup = SymbolLookup.libraryLookup(candidate, Arena.global());
          } catch (RuntimeException e) {
            continue;
          }
          for (String sym : syms) {
            var found = lookup.find(sym);
            if (found.isPresent()) {
              try {
                h[i] = i == P_OPENAT
                    ? Linker.nativeLinker().downcallHandle(found.get(), descs[i],
                        Linker.Option.captureCallState("errno"),
                        Linker.Option.firstVariadicArg(3))
                    : Linker.nativeLinker().downcallHandle(found.get(), descs[i],
                        Linker.Option.captureCallState("errno"));
              } catch (RuntimeException e) {
                h[i] = null;
              }
              break;
            }
          }
          if (h[i] != null) {
            break;
          }
        }
      }
      pathOpHandles = h;
      return h;
    }
  }

  private static MethodHandle pathOp(int index, String facade) {
    MethodHandle h = pathOpHandles()[index];
    if (h == null) {
      throw refuseNoBinding(facade);
    }
    return h;
  }

  private static int checkedMode(long mode, String what) {
    if (mode != (int) mode) {
      throw new IllegalStateException(
          "REFUSED: PosixFdOps " + what + " mode " + mode + " outside the int32 lane");
    }
    return (int) mode;
  }

  /** {@code int stat(const char* path, struct stat* buf)} ({@code __hscore_stat}). */
  public static int stat(Addr path, Addr buf) {
    return statLike(path, buf, P_STAT, "stat", LiftedLabel.STAT);
  }

  /** {@code int lstat(const char* path, struct stat* buf)} ({@code __hscore_lstat}). */
  public static int lstat(Addr path, Addr buf) {
    return statLike(path, buf, P_LSTAT, "lstat", LiftedLabel.LSTAT);
  }

  private static int statLike(Addr path, Addr buf, int index, String what, LiftedLabel label) {
    MallocOps.flushCStdioIfNeeded();
    MethodHandle h = pathOp(index, what);
    MemorySegment cPath = pathSlice(path, what, label);
    MemorySegment dst = storageSlice(buf, PosixTermOps.statStructSize(), what, true);
    MemorySegment state = ERRNO_STATE.get();
    try {
      int rc = (int) h.invokeExact(state, cPath, dst);
      if (rc < 0) {
        DeviceErrno.set(capturedErrno(state));
      }
      return rc;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed(what, t);
    }
  }

  /** {@code int access(const char* path, int mode)} ({@code c_access}). */
  public static int access(Addr path, long mode) {
    MallocOps.flushCStdioIfNeeded();
    MethodHandle h = pathOp(P_ACCESS, "access");
    int imode = checkedMode(mode, "access");
    MemorySegment cPath = pathSlice(path, "access", LiftedLabel.ACCESS);
    MemorySegment state = ERRNO_STATE.get();
    try {
      int rc = (int) h.invokeExact(state, cPath, imode);
      if (rc < 0) {
        DeviceErrno.set(capturedErrno(state));
      }
      return rc;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("access", t);
    }
  }

  /** {@code mode_t umask(mode_t mask)} ({@code c_umask}): returns the previous mask. */
  public static int umask(long mask) {
    MethodHandle h = pathOp(P_UMASK, "umask");
    int imask = checkedMode(mask, "umask");
    MemorySegment state = ERRNO_STATE.get();
    try {
      return (int) h.invokeExact(state, imask);
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("umask", t);
    }
  }

  /** {@code int creat(const char* path, mode_t mode)} ({@code c_creat}). */
  public static int creat(Addr path, long mode) {
    MallocOps.flushCStdioIfNeeded();
    MethodHandle h = pathOp(P_CREAT, "creat");
    int imode = checkedMode(mode, "creat");
    MemorySegment cPath = pathSlice(path, "creat", LiftedLabel.CREAT);
    synchronized (PosixFdTable.lifecycleLock()) {
      MemorySegment state = ERRNO_STATE.get();
      try {
        int rc = (int) h.invokeExact(state, cPath, imode);
        if (rc < 0) {
          DeviceErrno.set(capturedErrno(state));
        } else {
          PosixFdTable.noteOpened(rc);
          ofdReleaseLocked(rc);
        }
        return rc;
      } catch (IllegalStateException e) {
        throw e;
      } catch (Throwable t) {
        throw failed("creat", t);
      }
    }
  }

  /** {@code int chmod(const char* path, mode_t mode)} ({@code c_chmod}). */
  public static int chmod(Addr path, long mode) {
    MallocOps.flushCStdioIfNeeded();
    MethodHandle h = pathOp(P_CHMOD, "chmod");
    int imode = checkedMode(mode, "chmod");
    MemorySegment cPath = pathSlice(path, "chmod", LiftedLabel.CHMOD);
    MemorySegment state = ERRNO_STATE.get();
    try {
      int rc = (int) h.invokeExact(state, cPath, imode);
      if (rc < 0) {
        DeviceErrno.set(capturedErrno(state));
      }
      return rc;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("chmod", t);
    }
  }

  /**
   * {@code int openat(int dirfd, const char* path, int flags, int mode)}:
   * the {@code openat(2)} row ({@code AT_FDCWD} = -100 rides the int32
   * lane like any fd). The fixed three-value use of the variadic libc
   * entry (mode rides last, {@code firstVariadicArg(3)} at bind). Path
   * validation, errno, and the mirror commit mirror {@link #open}
   * exactly (the syscall plus {@code noteOpened} hold the lifecycle
   * lock as one transaction).
   *
   * @return the new fd, or -1 with errno set
   */
  public static int openat(long dirfd, Addr path, long flags, long mode) {
    MallocOps.flushCStdioIfNeeded();
    MethodHandle h = pathOp(P_OPENAT, "openat");
    int idirfd = checkedFd(dirfd, "openat");
    if (flags != (int) flags) {
      throw refuseOpenFlags(flags);
    }
    int imode = checkedMode(mode, "openat");
    MemorySegment cPath = pathSlice(path, "openat", LiftedLabel.OPENAT);
    synchronized (PosixFdTable.lifecycleLock()) {
      MemorySegment state = ERRNO_STATE.get();
      try {
        int rc = (int) h.invokeExact(state, idirfd, cPath, (int) flags, imode);
        if (rc < 0) {
          DeviceErrno.set(capturedErrno(state));
        } else {
          PosixFdTable.noteOpened(rc);
          ofdReleaseLocked(rc);
        }
        return rc;
      } catch (IllegalStateException e) {
        throw e;
      } catch (Throwable t) {
        throw failed("openat", t);
      }
    }
  }

  /**
   * {@code int mkfifo(const char* path, mode_t mode)}: creates a FIFO
   * (named pipe) node. No fd is opened, so no table interaction;
   * success preserves errno, {@code -1} publishes the captured C errno
   * (e.g. {@code EEXIST} when the node already exists).
   *
   * @return 0 on success, or -1 with errno set
   */
  public static int mkfifo(Addr path, long mode) {
    MallocOps.flushCStdioIfNeeded();
    MethodHandle h = pathOp(P_MKFIFO, "mkfifo");
    int imode = checkedMode(mode, "mkfifo");
    MemorySegment cPath = pathSlice(path, "mkfifo", LiftedLabel.MKFIFO);
    MemorySegment state = ERRNO_STATE.get();
    try {
      int rc = (int) h.invokeExact(state, cPath, imode);
      if (rc < 0) {
        DeviceErrno.set(capturedErrno(state));
      }
      return rc;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("mkfifo", t);
    }
  }

  /**
   * {@code int _NSGetExecutablePath(char* buf, uint32_t* bufsize)}:
   * the Darwin libSystem row behind {@code getExecutablePath}. The
   * caller passes its buffer capacity in {@code *bufsize}; on success
   * the NUL-terminated path lands in {@code buf}, {@code *bufsize}
   * holds the needed capacity (path bytes + NUL), and 0 returns. A
   * too-small buffer returns -1 with {@code *bufsize} updated to the
   * needed capacity (no errno: the C contract reports via the return
   * value and the size cell). Both addresses are output-validated
   * NATIVE slices BEFORE any call; a capacity claiming more than the
   * buffer span refuses loudly. Resolved only through
   * {@link PosixLibcLookup} candidates (never {@code defaultLookup});
   * a libc without the symbol (every Linux profile) refuses fail-closed
   * via {@link #pathOp} — base's Linux lane reads {@code /proc/self/exe}
   * in Haskell and never reaches this row.
   *
   * @return 0 on success, -1 when the buffer is too small
   */
  public static int executablePath(Addr buf, Addr sizePtr) {
    MallocOps.flushCStdioIfNeeded();
    MethodHandle h = pathOp(P_NSGETEXEC, "_NSGetExecutablePath");
    MemorySegment sizeSlice = storageSlice(sizePtr, 4L, "executablePath", true);
    long capacity = sizeSlice.get(ValueLayout.JAVA_INT_UNALIGNED, 0L) & 0xffffffffL;
    MemorySegment bufSlice = storageSlice(buf, capacity, "executablePath", true);
    MemorySegment state = ERRNO_STATE.get();
    try {
      return (int) h.invokeExact(state, bufSlice, sizeSlice);
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("_NSGetExecutablePath", t);
    }
  }

  /** {@code int pipe(int fds[2])} ({@code c_pipe}): {@link #pipe2} with no flags. */
  public static int pipe(Addr fds) {
    return pipe2(fds, 0L);
  }

  /*
   * Note [W296 Timestamp Setters And Dlopen]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The closure-archive census refuses utimensat/lutimes/utime (the
   * System.Posix.Files setFileTimes chain) and dlopen (the dynamic
   * loader the RTS's own FFI admission path names). All four ride the
   * same lazy per-symbol discipline as the path rows above:
   *
   * <ul>
   * <li>{@code utimensat(dirfd, path, times[2], flag)} and
   * {@code lutimes(path, times[2])}: the times span is two 16-byte
   * records on both pinned profiles (Darwin/Linux {@code timespec}
   * and {@code timeval} are {sec i64, nsec/usec i64-with-padding}
   * pairs), so the input slice is exactly 32 bytes. A Java
   * {@code null}/{@code nullAddr} times crosses as C {@code NULL}
   * (both timestamps set to now, the C contract); {@code UTIME_NOW}/
   * {@code UTIME_OMIT} encodings inside the guest's own timespec
   * bytes pass through verbatim (see
   * {@link PosixLibcLookup#utimeNowFor}). The only flag bit admitted
   * besides 0 is this OS's {@code AT_SYMLINK_NOFOLLOW}
   * ({@link PosixLibcLookup#atSymlinkNofollowFor}); any other bit
   * publishes EINVAL and answers -1 with no syscall, like C on a bad
   * flag. {@code lutimes} is the nofollow spelling on both profiles
   * (glibc declares it in {@code <sys/time.h>} over its 64-bit-time
   * redirect; Darwin declares it natively there too).</li>
   * <li>{@code utime(path, utimbuf)}: the legacy 16-byte
   * {@code {actime i64, modtime i64}} span, NULL times allowed with
   * the same now-semantics.</li>
   * <li>{@code dlopen(path, flags)}: providers come from
   * {@link PosixLibcLookup#dlopenCandidatesFor} (Darwin libSystem;
   * Linux libdl rows then libc rows), bound lazily per symbol like
   * the path rows (never in the mandatory NAMES set, so a libc
   * missing dlopen cannot fail the whole profile). The handle rides
   * back as the raw pointer value in the {@code long} lane (0 on
   * failure). dlopen does not set errno on failure (the reason lives
   * in dlerror's buffer), so a NULL answer publishes the captured
   * errno when the capture is non-empty and EIO otherwise; success
   * preserves the cell. The path still rides {@link #pathSlice}:
   * an unterminated or non-NATIVE path refuses before any load, and
   * a NULL path (dlopen(NULL) = main-program handle) refuses the
   * same way rather than handing out a handle to ourselves.</li>
   * </ul>
   *
   * Errno discipline matches the path rows: success preserves the
   * cell; -1 (or NULL for dlopen) publishes the captured C errno.
   */

  /** Bytes in one {@code timespec[2]}/{@code timeval[2]} span (2 x 16B, both profiles). */
  private static final long TIMES_PAIR_BYTES = 32L;

  /** Bytes in one legacy {@code struct utimbuf} span ({@code actime}, {@code modtime}). */
  private static final long UTIMBUF_BYTES = 16L;

  /** The times slice for a timestamp leg: NULL crosses as C NULL, else the full input span. */
  private static MemorySegment timesSliceOrNull(Addr times, long bytes, String what) {
    if (times == null || (times.profile() == Addr.Profile.PURE && times.token == 0L)) {
      return MemorySegment.NULL;
    }
    return storageSlice(times, bytes, what, false);
  }

  /**
   * {@code int utimensat(int dirfd, const char* path, const struct
   * timespec times[2], int flag)} ({@code c_utimensat}): sets
   * access/modification times at nanosecond precision. {@code dirfd}
   * rides verbatim (AT_FDCWD=-100 included); only flag 0 and this OS's
   * AT_SYMLINK_NOFOLLOW are admitted (other bits: EINVAL, -1, no call).
   * {@code times} may be NULL (both now). See Note [W296 Timestamp
   * Setters And Dlopen].
   */
  public static int utimensat(long dirfd, Addr path, Addr times, long flag) {
    MallocOps.flushCStdioIfNeeded();
    MethodHandle h = pathOp(P_UTIMENSAT, "utimensat");
    if (dirfd != (int) dirfd) {
      throw new IllegalStateException(
          "REFUSED: PosixFdOps utimensat dirfd " + dirfd + " outside the int32 lane");
    }
    if (flag != (int) flag) {
      throw new IllegalStateException(
          "REFUSED: PosixFdOps utimensat flag " + flag + " outside the int32 lane");
    }
    int nofollow = PosixLibcLookup.atSymlinkNofollowFor(System.getProperty("os.name", ""));
    if (nofollow < 0 || (flag != 0L && flag != (long) nofollow)) {
      DeviceErrno.set(DeviceErrno.EINVAL);
      return -1;
    }
    MemorySegment cPath = pathSlice(path, "utimensat", LiftedLabel.UTIMENSAT);
    MemorySegment cTimes = timesSliceOrNull(times, TIMES_PAIR_BYTES, "utimensat");
    MemorySegment state = ERRNO_STATE.get();
    try {
      int rc = (int) h.invokeExact(state, (int) dirfd, cPath, cTimes, (int) flag);
      if (rc < 0) {
        DeviceErrno.set(capturedErrno(state));
      }
      return rc;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("utimensat", t);
    }
  }

  /**
   * {@code int lutimes(const char* path, const struct timeval
   * times[2])} ({@code c_lutimes}): like {@link #utimensat} with
   * AT_SYMLINK_NOFOLLOW implied (the link itself is stamped, never
   * its target). {@code times} may be NULL (both now).
   */
  public static int lutimes(Addr path, Addr times) {
    MallocOps.flushCStdioIfNeeded();
    MethodHandle h = pathOp(P_LUTIMES, "lutimes");
    MemorySegment cPath = pathSlice(path, "lutimes", LiftedLabel.LUTIMES);
    MemorySegment cTimes = timesSliceOrNull(times, TIMES_PAIR_BYTES, "lutimes");
    MemorySegment state = ERRNO_STATE.get();
    try {
      int rc = (int) h.invokeExact(state, cPath, cTimes);
      if (rc < 0) {
        DeviceErrno.set(capturedErrno(state));
      }
      return rc;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("lutimes", t);
    }
  }

  /**
   * {@code int utime(const char* path, const struct utimbuf* times)}
   * ({@code c_utime}): the legacy second-precision setter over the
   * 16-byte {@code {actime, modtime}} span. {@code times} may be NULL
   * (both now). Follows symlinks, like C.
   */
  public static int utime(Addr path, Addr times) {
    MallocOps.flushCStdioIfNeeded();
    MethodHandle h = pathOp(P_UTIME, "utime");
    MemorySegment cPath = pathSlice(path, "utime", LiftedLabel.UTIME);
    MemorySegment cTimes = timesSliceOrNull(times, UTIMBUF_BYTES, "utime");
    MemorySegment state = ERRNO_STATE.get();
    try {
      int rc = (int) h.invokeExact(state, cPath, cTimes);
      if (rc < 0) {
        DeviceErrno.set(capturedErrno(state));
      }
      return rc;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("utime", t);
    }
  }

  /** Lazily bound {@code dlopen} handle (per-symbol, providers via PosixLibcLookup w296 rows). */
  private static volatile MethodHandle dlopenHandle;
  private static volatile boolean dlopenTried;

  @SuppressWarnings("restricted")
  private static MethodHandle dlopenHandle() {
    MethodHandle h = dlopenHandle;
    if (h != null || dlopenTried) {
      return h;
    }
    synchronized (SELECT_LOCK) {
      if (dlopenTried) {
        return dlopenHandle;
      }
      PosixFdOps.requireNativeProfile();
      FunctionDescriptor desc = FunctionDescriptor.of(
          ValueLayout.ADDRESS, ValueLayout.ADDRESS, ValueLayout.JAVA_INT);
      for (String candidate : PosixLibcLookup.dlopenCandidates()) {
        SymbolLookup lookup;
        try {
          lookup = SymbolLookup.libraryLookup(candidate, Arena.global());
        } catch (RuntimeException e) {
          continue;
        }
        var found = lookup.find("dlopen");
        if (found.isPresent()) {
          try {
            h = Linker.nativeLinker().downcallHandle(
                found.get(), desc, Linker.Option.captureCallState("errno"));
          } catch (RuntimeException e) {
            h = null;
          }
          break;
        }
      }
      dlopenHandle = h;
      dlopenTried = true;
      return h;
    }
  }

  /**
   * {@code void* dlopen(const char* path, int flags)}: loads the
   * shared object at {@code path} (RTLD_* flags ride the int32 lane
   * verbatim) and answers its handle as the raw pointer value, or 0
   * on failure with errno published (captured, else EIO; dlopen
   * itself reports the real cause via dlerror, not errno). A NULL or
   * unterminated path refuses before any load. See Note [W296
   * Timestamp Setters And Dlopen].
   */
  public static long dlopen(Addr path, long flags) {
    MallocOps.flushCStdioIfNeeded();
    MethodHandle h = dlopenHandle();
    if (h == null) {
      throw refuseNoBinding("dlopen");
    }
    int iflags = checkedMode(flags, "dlopen");
    MemorySegment cPath = pathSlice(path, "dlopen", LiftedLabel.DLOPEN);
    MemorySegment state = ERRNO_STATE.get();
    try {
      MemorySegment handle = (MemorySegment) h.invokeExact(state, cPath, iflags);
      if (handle == null || handle.address() == 0L) {
        int captured = capturedErrno(state);
        DeviceErrno.set(captured != 0 ? captured : DeviceErrno.EIO);
        return 0L;
      }
      return handle.address();
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable t) {
      throw failed("dlopen", t);
    }
  }
}
