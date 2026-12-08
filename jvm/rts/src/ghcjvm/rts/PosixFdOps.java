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
 *   <li>W250 {@code open} row: {@code ccall __hscore_open}, safe and
 *   interruptible, {@code (addr,int32,word32,void#)->int32} (the label is
 *   the {@code __hscore_} wrapper, HsBase.h, which calls {@code
 *   open(2)}).</li>
 *   <li>W250 {@code fcntl} rows: {@code capi} wrappers {@code
 *   ...ZC17...ZCfcntl} ({@code (int32,int32,void#)->int32}, read) and
 *   {@code ...ZC16...ZCfcntl} ({@code (int32,int32,int64,void#)->int32},
 *   write), plus the nullary {@code __hscore_f_getfl}/{@code
 *   __hscore_f_setfl} command consts and the {@code __hscore_o_*}
 *   open-flag consts. See Note [W250 Fcntl Open] below.</li>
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
   * Frozen libc candidates, absolute paths only, tried in order. First
   * entry is Darwin libSystem (dyld-cache-resident; the String lookup
   * passes the path verbatim to the loader, per the NativeMath note);
   * the rest are glibc locations (Linux, predicted, unverified on this
   * host). The first library providing every frozen symbol wins; none
   * means selection fails closed.
   */
  static final String[] LIBRARY_CANDIDATES = {
    "/usr/lib/libSystem.B.dylib",
    "/lib/x86_64-linux-gnu/libc.so.6",
    "/usr/lib/x86_64-linux-gnu/libc.so.6",
    "/lib/aarch64-linux-gnu/libc.so.6",
    "/usr/lib/aarch64-linux-gnu/libc.so.6",
    "/lib64/libc.so.6",
  };

  /** Frozen symbol rows, dispatch order. */
  private static final String[] NAMES = {
    "read", "lseek", "close", "dup", "dup2", "ftruncate", "write",
    "open", "fcntl", "fcntl",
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
    OPEN("PosixFdOps open");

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
   * and records nothing. The syscall plus the mirror commit hold the owned
   * lifecycle lock as one transaction (the dup2 discipline: a recycled
   * number replaces any prior entry instead of aliasing it).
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
    synchronized (PosixFdTable.lifecycleLock()) {
      MemorySegment state = ERRNO_STATE.get();
      try {
        int rc = (int) h.invokeExact(state, cPath, (int) flags, (int) mode);
        if (rc < 0) {
          DeviceErrno.set(capturedErrno(state));
        } else {
          PosixFdTable.noteOpened(rc);
        }
        return rc;
      } catch (IllegalStateException e) {
        throw e;
      } catch (Throwable t) {
        throw failed("open", t);
      }
    }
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
    // B3 I/O hot-path cold outlining: every refusal below rides a cold
    // helper so this entry carries zero string concatenation.
    if (path == null) {
      throw refuseNullAddr("open");
    }
    if (path.profile() != Addr.Profile.NATIVE) {
      throw refuseNonNative("open");
    }
    if (!(path.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw refuseClosedOwner("open");
    }
    long offset = path.token;
    long size = seg.byteSize();
    if (offset < 0L || Long.compareUnsigned(offset, size) > 0) {
      throw refuseOverrun("open", offset, 0L, size);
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
    probeLifted(path, LiftedLabel.OPEN, seg, offset, len + 1);
    return mem.asSlice(offset, len + 1);
  }

  /** B3 I/O hot-path cold outlining: cold unterminated-path refusal. */
  private static IllegalStateException refuseOpenNoNul(long remaining) {
    return new IllegalStateException(
        "REFUSED: PosixFdOps open path has no NUL in " + remaining + " bytes");
  }
}
