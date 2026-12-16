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
 * FFI-B (Goal 0024 Hello FFI frontier): termios/stat/signal helpers for the
 * six reachable-refused Posix bindings ({@code lflag/poke_lflag},
 * {@code ptr_c_cc}, {@code st_size/st_mode}, {@code fstat}, {@code tcgetattr},
 * {@code sigemptyset/sigaddset/sigprocmask}).
 *
 * <p>Frozen surface (coordinator freeze 2026-10-14): every C-string/pointer/
 * count storage argument is an owned {@link Addr} ref reusing the frozen
 * physical REF route (owner/span/lifetime metadata); raw scalar addresses
 * are forbidden for storage. FD/size/offset/whence/signo stay scalar.
 * {@link #ccAddr} retains the SAME {@link NativeSegment} owner at the
 * verified {@code c_cc} offset.
 *
 * <p>Pinned layouts (64-bit LP64 only; offsets/widths read from the
 * system headers, cross-checked against the pinned GHC {@code HsBase.h}
 * wrappers):
 *
 * <pre>
 *   Darwin (aarch64+x86_64, Apple SDK 15.4 sys/termios.h, sys/stat.h
 *   SHA-256 31c8f252b05785343ca577c007657c0fbab45a182b60fc5b73994c621dc318d4,
 *   sys/cdefs.h SHA-256 12c3f06e56e972e13185e7d0463a605ec893b67e2e28c09381162e7d6016a69e,
 *   sys/signal.h, sys/_types.h): termios 72 bytes, tcflag_t u64,
 *   c_lflag@24, c_cc@32 len 20 (NCCS); stat 144 bytes (64-bit ino),
 *   st_mode@4 u16, st_size@96 i64; sigset_t u32 (4 bytes, NSIG=32);
 *   SIGTTOU=22, SIG_BLOCK=1, SIG_SETMASK=3; S_IFMT=0170000,
 *   S_IFREG=0100000. fstat resolves to fstat$INODE64 on x86_64
 *   (__DARWIN_ONLY_64_BIT_INO_T=0) and bare fstat on arm64 (ONLY=1).
 *   Linux x86_64 (glibc bits/termios-struct.h, bits/struct_stat.h
 *   __x86_64__ branch, asm-generic/signal-defs.h, bits/stat.h):
 *   termios 60 bytes, tcflag_t u32, c_lflag@12, c_line@16, c_cc@17
 *   len 32 (NCCS); stat 144 bytes, st_mode@24 u32, st_size@48 i64;
 *   sigset_t 128 bytes (16 x u64, _NSIG=65); SIGTTOU=22,
 *   SIG_BLOCK=0, SIG_SETMASK=2; S_IFMT/S_IFREG as Darwin.
 *   Linux aarch64 (same glibc, generic struct_stat.h, LP64
 *   typesizes): termios as x86_64; stat 128 bytes, st_mode@16 u32
 *   (nlink_t is u32 here), st_size@48 i64; sigset/signals as x86_64.
 * </pre>
 *
 * <p>Linux rows are test branches selecting pinned layouts for the
 * direct-check suite; they are not a native-qualification claim (which
 * requires a Linux run, not supplied here).
 *
 * <p>The Hello205 corpus is Darwin-profiled (JSTG result reps
 * {@code word16} for {@code st_mode} and {@code word64} for
 * {@code lflag} match Darwin's {@code mode_t=u16} / {@code
 * tcflag_t=u64}). Layout selection follows {@code os.name}/
 * {@code os.arch} per call; unknown platforms refuse loudly.
 *
 * <p>Memory helpers ({@link #lflag}, {@link #pokeLflag}, {@link #ccAddr},
 * {@link #statSize}, {@link #statMode}) are plain owner/span-checked
 * loads/stores through the existing {@link Addr}/{@link NativeSegment}
 * APIs and need no libc binding. They never touch the {@link DeviceErrno}
 * cell, matching the C inline wrappers (which read/write memory only).
 *
 * <p>Syscall helpers ({@link #fstat}, {@link #tcgetattr}, {@link
 * #sigemptyset}, {@link #sigaddset}, {@link #sigprocmask}) are FFM
 * downcalls to the real libc entry points (no reimplemented bit maps,
 * no fake ops). Binding discipline follows {@link NativeMath}:
 * explicit {@link SymbolLookup#libraryLookup(String, Arena)} against
 * frozen absolute paths only (Darwin {@code
 * /usr/lib/libSystem.B.dylib}; Linux an ordered frozen multiarch
 * {@code libc.so.6} candidate list, first load resolving all six
 * symbols wins and is recorded), all-or-nothing bind, no
 * {@code defaultLookup}, no bare-name search, no JNI, no {@code Unsafe}.
 * Every downcall captures {@code errno} ({@link
 * Linker.Option#captureCallState}); the {@link DeviceErrno} cell is set
 * from the capture exactly when the call returns {@code -1} (success
 * preserves, like C). Pointers cross as address slices of the caller's
 * live owner (span pre-validated, no partial effects); output targets
 * ({@code fstat/tcgetattr/sigemptyset/sigaddset/sigprocmask-oldset},
 * {@code pokeLflag} field) refuse the WHOLE span before effects when
 * read-only or lifted-intersected (no call, bytes preserved, errno
 * untouched); the const {@code sigprocmask} set input allows read-only.
 * A Java {@code null} or {@code Addr.nullAddr()} reference means C
 * {@code NULL} where the C API allows it ({@code sigprocmask}
 * set/oldset only) and is refused everywhere else.
 *
 * <p>Profile selection is explicit and immutable per JVM. The default
 * refuses every syscall helper loudly; {@link #selectNativeProfile()}
 * performs the one-way transition. Only the ten frozen facade methods
 * are public, for the emitter's {@code invokestatic} call sites;
 * selection, the gate, layouts, constants, and provenance are
 * package-private (guest bytecode must not reach them).
 */
public final class PosixTermOps {
  private PosixTermOps() {}

  /** One platform's pinned struct layout (all offsets in bytes). */
  private static final class Layout {
    final String name;
    final int termiosSize;
    final int lflagOff;
    final int lflagWidth;
    final int ccOff;
    final int ccLen;
    final int statSize;
    final int stModeOff;
    final int stModeWidth;
    final int stSizeOff;
    final int stMtimeOff;
    final int sigsetBytes;
    final int sigttou;
    final int sigBlock;
    final int sigSetmask;
    final int icanon;
    final int echo;
    final int vmin;
    final int vtime;
    final int tcsanow;
    final int bufsiz;

    Layout(
        String name,
        int termiosSize,
        int lflagOff,
        int lflagWidth,
        int ccOff,
        int ccLen,
        int statSize,
        int stModeOff,
        int stModeWidth,
        int stSizeOff,
        int stMtimeOff,
        int sigsetBytes,
        int sigttou,
        int sigBlock,
        int sigSetmask,
        int icanon,
        int echo,
        int vmin,
        int vtime,
        int tcsanow,
        int bufsiz) {
      this.name = name;
      this.termiosSize = termiosSize;
      this.lflagOff = lflagOff;
      this.lflagWidth = lflagWidth;
      this.ccOff = ccOff;
      this.ccLen = ccLen;
      this.statSize = statSize;
      this.stModeOff = stModeOff;
      this.stModeWidth = stModeWidth;
      this.stSizeOff = stSizeOff;
      this.stMtimeOff = stMtimeOff;
      this.sigsetBytes = sigsetBytes;
      this.sigttou = sigttou;
      this.sigBlock = sigBlock;
      this.sigSetmask = sigSetmask;
      this.icanon = icanon;
      this.echo = echo;
      this.vmin = vmin;
      this.vtime = vtime;
      this.tcsanow = tcsanow;
      this.bufsiz = bufsiz;
    }
  }

  private static final Layout DARWIN =
      new Layout("darwin64", 72, 24, 8, 32, 20, 144, 4, 2, 96, 48, 4, 22, 1, 3, 256, 8, 16, 17, 0, 1024);

  private static final Layout LINUX_X86_64 =
      new Layout("linux-x86_64", 60, 12, 4, 17, 32, 144, 24, 4, 48, 88, 128, 22, 0, 2, 2, 8, 6, 5, 0, 8192);

  private static final Layout LINUX_AARCH64 =
      // D-183: st_mtime is the third 8-byte time field (st_mtim @ 88), not
      // st_atim @ 72, under glibc's generic 128-byte struct stat.
      new Layout("linux-aarch64", 60, 12, 4, 17, 32, 128, 16, 4, 48, 88, 128, 22, 0, 2, 2, 8, 6, 5, 0, 8192);

  /**
   * The pinned layout for this JVM. Refuses loudly on anything but a
   * known 64-bit Darwin/Linux platform. Package-private: the same-package
   * check reads the pinned values; production callers go through the
   * public facade.
   */
  static Layout layout() {
    return layoutFor(
        System.getProperty("os.name", ""), System.getProperty("os.arch", ""));
  }

  /**
   * The pinned layout for an explicit {@code os.name}/{@code os.arch}
   * probe (hermetic seam for unit checks). OS detection mirrors {@link
   * PosixOpenFlags#isDarwin}/{@link PosixOpenFlags#isLinux} (case-insensitive
   * contains, covering {@code Darwin}/{@code macOS} spellings), and Linux
   * accepts both {@code aarch64} and {@code arm64} arch spellings.
   */
  static Layout layoutFor(String os, String arch) {
    String lower = os.toLowerCase(java.util.Locale.ROOT);
    if (lower.contains("mac") || lower.contains("darwin")) {
      if (arch.equals("aarch64")
          || arch.equals("arm64")
          || arch.equals("x86_64")
          || arch.equals("amd64")) {
        return DARWIN;
      }
      throw new IllegalStateException(
          "REFUSED: PosixTermOps has no pinned Darwin layout for os.arch="
              + arch
              + " (supported LP64: aarch64/arm64, x86_64/amd64)");
    }
    if (lower.contains("linux") && (arch.equals("amd64") || arch.equals("x86_64"))) {
      return LINUX_X86_64;
    }
    if (lower.contains("linux") && (arch.equals("aarch64") || arch.equals("arm64"))) {
      return LINUX_AARCH64;
    }
    throw new IllegalStateException(
        "REFUSED: PosixTermOps has no pinned layout for os.name="
            + os
            + " os.arch="
            + arch);
  }

  /** Case-insensitive Darwin probe shared by layout/binding selection. */
  static boolean isDarwinOs(String os) {
    String lower = os.toLowerCase(java.util.Locale.ROOT);
    return lower.contains("mac") || lower.contains("darwin");
  }

  /** Case-insensitive Linux probe shared by layout/binding selection. */
  static boolean isLinuxOs(String os) {
    return os.toLowerCase(java.util.Locale.ROOT).contains("linux");
  }

  static String layoutName() {
    return layout().name;
  }

  /** Hermetic layout-name seam for {@link #layoutFor} probes. */
  static String layoutNameFor(String os, String arch) {
    return layoutFor(os, arch).name;
  }

  static int termiosSize() {
    return layout().termiosSize;
  }

  static int lflagOff() {
    return layout().lflagOff;
  }

  static int lflagWidth() {
    return layout().lflagWidth;
  }

  static int ccOff() {
    return layout().ccOff;
  }

  static int ccLen() {
    return layout().ccLen;
  }

  static int statStructSize() {
    return layout().statSize;
  }

  static int stModeOff() {
    return layout().stModeOff;
  }

  static int stModeWidth() {
    return layout().stModeWidth;
  }

  static int stSizeOff() {
    return layout().stSizeOff;
  }

  /** D-054/D-183: the pinned {@code st_mtime} offset (Darwin 48, Linux x86_64 88, Linux aarch64 88). */
  static int stMtimeOff() {
    return layout().stMtimeOff;
  }

  static int sigsetBytes() {
    return layout().sigsetBytes;
  }

  /**
   * {@code __hscore_sigttou}: the pinned {@code SIGTTOU} signal
   * number (22 on all profiles: Darwin sys/signal.h, Linux
   * asm-generic/signal.h). Pure constant, errno untouched.
   */
  public static int sigttou() {
    return layout().sigttou;
  }

  /**
   * {@code __hscore_sig_block}: the pinned {@code SIG_BLOCK}
   * how value (Darwin 1; Linux 0). Pure constant, errno
   * untouched.
   */
  public static int sigBlock() {
    return layout().sigBlock;
  }

  /**
   * {@code __hscore_sig_setmask}: the pinned {@code SIG_SETMASK}
   * how value (Darwin 3; Linux 2). Pure constant, errno
   * untouched.
   */
  public static int sigSetmask() {
    return layout().sigSetmask;
  }

  /**
   * {@code __hscore_sizeof_termios}: pinned {@code sizeof(struct
   * termios)} (Darwin 72; Linux 60). Pure constant, errno untouched.
   */
  public static long sizeofTermios() {
    return termiosSize();
  }

  /**
   * {@code __hscore_sizeof_stat}: pinned {@code sizeof(struct stat)}
   * (144 on Darwin aarch64 and Linux x86_64, 128 on Linux aarch64).
   * Pure constant, errno untouched.
   */
  public static long sizeofStat() {
    return statStructSize();
  }

  /**
   * {@code __hscore_sizeof_sigset_t}: pinned {@code sizeof(sigset_t)}
   * (Darwin 4; Linux 128). Pure constant, errno untouched.
   */
  public static long sizeofSigset() {
    return sigsetBytes();
  }

  /**
   * {@code __hscore_bufsiz}: pinned {@code BUFSIZ} (Darwin 1024
   * from host stdio.h probe; Linux 8192 from pinned glibc 2.42
   * stdio.h). Pure constant, errno untouched.
   */
  public static long bufsiz() {
    return layout().bufsiz;
  }

  /**
   * {@code __hscore_icanon}: the pinned {@code ICANON} bit (Darwin 256
   * from host sys/termios.h probe; Linux 2 = 0000002 from pinned
   * glibc 2.42 bits/termios-c_lflag.h). Pure constant, errno untouched.
   */
  public static int icanon() {
    return layout().icanon;
  }

  /**
   * {@code __hscore_echo}: the pinned {@code ECHO} bit (Darwin 8;
   * Linux 8 = 0000010). Pure constant, errno untouched.
   */
  public static int echo() {
    return layout().echo;
  }

  /**
   * {@code __hscore_vmin}: the pinned {@code VMIN} c_cc index
   * (Darwin 16; Linux 6). Pure constant, errno untouched.
   */
  public static int vmin() {
    return layout().vmin;
  }

  /**
   * {@code __hscore_vtime}: the pinned {@code VTIME} c_cc index
   * (Darwin 17; Linux 5). Pure constant, errno untouched.
   */
  public static int vtime() {
    return layout().vtime;
  }

  /**
   * {@code __hscore_tcsanow}: the pinned {@code TCSANOW} action
   * (0 on both profiles). Pure constant, errno untouched.
   */
  public static int tcsanow() {
    return layout().tcsanow;
  }

  /**
   * {@code __hscore_lflag}: the {@code c_lflag} word of the termios struct
   * at {@code termios}, zero-extended to a long (u64 on Darwin, u32 on
   * Linux). JSTG {@code ccall unsafe (termiosPtr,void#)->word64}. Reads
   * memory only; errno is never touched.
   */
  public static long lflag(Addr termios) {
    Layout layout = layout();
    NativeSegment seg = segOf(termios, "lflag");
    long base = termios.token;
    requireSpan(seg, base, layout.termiosSize, "lflag", "termios");
    long at = add(base, layout.lflagOff);
    if (layout.lflagWidth == 8) {
      return seg.getLong(at);
    }
    return seg.getInt(at) & 0xFFFFFFFFL;
  }

  /**
   * {@code __hscore_poke_lflag}: store {@code value} into {@code c_lflag},
   * truncated to the platform width exactly like the C assignment {@code
   * ts->c_lflag = t} (low 64 bits on Darwin, low 32 on Linux). JSTG
   * {@code ccall unsafe (termiosPtr,value,void#)->void}. Writes memory
   * only; errno is never touched. The {@code c_lflag} field span refuses
   * before any store when the target is read-only or intersects a
   * registered lifted cell (bytes preserved, errno untouched).
   */
  public static void pokeLflag(Addr termios, long value) {
    Layout layout = layout();
    NativeSegment seg = segOf(termios, "pokeLflag");
    long base = termios.token;
    requireSpan(seg, base, layout.termiosSize, "pokeLflag", "termios");
    long at = add(base, layout.lflagOff);
    requireWritableTarget(seg, at, layout.lflagWidth, termios, "pokeLflag", "c_lflag");
    if (layout.lflagWidth == 8) {
      seg.setLong(at, value);
    } else {
      seg.setInt(at, (int) value);
    }
  }

  /**
   * {@code __hscore_ptr_c_cc}: the address of the {@code c_cc} array as an
   * owned {@link Addr} retaining the SAME {@link NativeSegment} owner at
   * {@code base + c_cc offset}. Same-owner address arithmetic like {@code
   * &ts->c_cc} (no memory touched, errno untouched); the VERIFIED FULL
   * {@code c_cc} span {@code [base + c_cc, base + c_cc + NCCS)} must lie
   * in-span, else REFUSE before returning (not just one byte). JSTG
   * {@code ccall unsafe (termiosPtr,void#)->addr}.
   *
   * <p>Contract boundary (FIELD span only, no full-struct expansion):
   * only the final {@code c_cc} array span is validated, not the
   * termios base. A negative base such as {@code seg.addr(-ccOff)}
   * reaches final offset 0 and passes when the array fits; the
   * original base is not checked. Later accesses use the same
   * whole-owner bounds.
   */
  public static Addr ccAddr(Addr termios) {
    Layout layout = layout();
    NativeSegment seg = segOf(termios, "ccAddr");
    long at = add(termios.token, layout.ccOff);
    requireSpan(seg, at, layout.ccLen, "ccAddr", "c_cc");
    return Addr.nativeAddr(seg, at);
  }

  /**
   * {@code __hscore_st_size}: the {@code st_size} field (signed 64-bit on
   * every pinned platform) of the struct stat at {@code stat}. JSTG
   * {@code ccall unsafe (p_stat,void#)->int64}. Reads memory only; errno
   * is never touched.
   */
  public static long statSize(Addr stat) {
    Layout layout = layout();
    NativeSegment seg = segOf(stat, "statSize");
    long base = stat.token;
    requireSpan(seg, base, layout.statSize, "statSize", "stat");
    return seg.getLong(add(base, layout.stSizeOff));
  }

  /**
   * {@code __hscore_st_mode}: the {@code st_mode} field of the struct stat
   * at {@code stat} (u16 on Darwin, u32 on Linux) as an int. In-range
   * values are non-negative (file-type and permission bits never reach
   * the sign bit). JSTG {@code ccall unsafe (p_stat,void#)->word16} on
   * the Darwin corpus. Reads memory only; errno is never touched.
   */
  public static int statMode(Addr stat) {
    Layout layout = layout();
    NativeSegment seg = segOf(stat, "statMode");
    long base = stat.token;
    requireSpan(seg, base, layout.statSize, "statMode", "stat");
    long at = add(base, layout.stModeOff);
    if (layout.stModeWidth == 2) {
      return seg.getShort(at) & 0xFFFF;
    }
    return seg.getInt(at);
  }

  /**
   * {@code __hscore_st_mtime}: D-130. The {@code st_mtime} field of the
   * struct stat at {@code stat} as a long. Same owner/span refusals as
   * {@link #statSize}/{@link #statMode}: pure tokens, static strings, and
   * buffers shorter than {@link #statStructSize()} refuse here instead of
   * reading past the owner.
   */
  public static long statMtime(Addr stat) {
    Layout layout = layout();
    NativeSegment seg = segOf(stat, "statMtime");
    long base = stat.token;
    requireSpan(seg, base, layout.statSize, "statMtime", "stat");
    return seg.getLong(add(base, layout.stMtimeOff));
  }

  /**
   * {@code __hscore_fstat}: {@code int fstat(int fd, struct stat *buf)}.
   * True passthrough for any fd number (C decides EBADF); fills the full
   * pinned 144-byte struct at {@code stat}. The logical row resolves to
   * the platform's exact native symbol ({@link #resolvedSymbol}):
   * {@code fstat$INODE64} on Darwin x86_64, bare {@code fstat} on
   * Darwin arm64 and Linux. JSTG {@code ccall unsafe
   * (fd,buf,void#)->int32}. On {@code -1} the {@link DeviceErrno} cell is
   * set from the captured C errno, else preserved.
   */
  public static int fstat(long fd, Addr stat) {
    Layout layout = layout();
    MemorySegment buf = sliceOfOutput(stat, layout.statSize, "fstat", "stat");
    MemorySegment state = ERRNO_STATE.get();
    int rc = invokeFstat(state, checkedCInt(fd, "fstat", "fd"), buf);
    if (rc == -1) {
      publishCapturedErrno(state);
    }
    return rc;
  }

  /**
   * {@code tcgetattr}: {@code int tcgetattr(int fd, struct termios
   * *termios_p)}. True passthrough for any fd number; fills the full
   * pinned termios at {@code termios}. JSTG {@code capi unsafe
   * (fd,tios,void#)->int32} (ZC10 wrapper). Errno discipline as {@link
   * #fstat}.
   */
  public static int tcgetattr(long fd, Addr termios) {
    Layout layout = layout();
    MemorySegment buf = sliceOfOutput(termios, layout.termiosSize, "tcgetattr", "termios");
    MemorySegment state = ERRNO_STATE.get();
    int rc = invokeTcgetattr(state, checkedCInt(fd, "tcgetattr", "fd"), buf);
    if (rc == -1) {
      publishCapturedErrno(state);
    }
    return rc;
  }

  /**
   * {@code tcsetattr}: {@code int tcsetattr(int fd, int action, const
   * struct termios *termios_p)}. True passthrough for any fd number;
   * applies the full pinned termios at {@code termios} (read-only
   * input slice; the C struct is never reimplemented). JSTG {@code
   * capi unsafe (fd,action,tios,void#)->int32} (ZC9 wrapper). Errno
   * discipline as {@link #fstat}.
   */
  public static int tcsetattr(long fd, long action, Addr termios) {
    Layout layout = layout();
    MemorySegment buf = sliceOf(termios, layout.termiosSize, "tcsetattr", "termios");
    MemorySegment state = ERRNO_STATE.get();
    int rc = invokeTcsetattr(state, checkedCInt(fd, "tcsetattr", "fd"),
        checkedCInt(action, "tcsetattr", "action"), buf);
    if (rc == -1) {
      publishCapturedErrno(state);
    }
    return rc;
  }

  /**
   * {@code sigemptyset}: {@code int sigemptyset(sigset_t *set)}. Clears
   * the full pinned set through libc. JSTG {@code capi unsafe
   * (set,void#)->int32} (ZC13 wrapper). Errno discipline as {@link
   * #fstat} (success preserves).
   */
  public static int sigemptyset(Addr set) {
    Layout layout = layout();
    MemorySegment buf = sliceOfOutput(set, layout.sigsetBytes, "sigemptyset", "set");
    MemorySegment state = ERRNO_STATE.get();
    int rc = invokeSigemptyset(state, buf);
    if (rc == -1) {
      publishCapturedErrno(state);
    }
    return rc;
  }

  /**
   * {@code sigaddset}: {@code int sigaddset(sigset_t *set, int signo)}.
   * Adds {@code signo} through libc (the C bit map is never
   * reimplemented). JSTG {@code capi unsafe (set,signo,void#)->int32}
   * (ZC12 wrapper). Errno discipline as {@link #fstat} (EINVAL surfaces
   * from C on a bad signal number).
   */
  public static int sigaddset(Addr set, long signo) {
    Layout layout = layout();
    MemorySegment buf = sliceOfOutput(set, layout.sigsetBytes, "sigaddset", "set");
    MemorySegment state = ERRNO_STATE.get();
    int rc = invokeSigaddset(state, buf, checkedCInt(signo, "sigaddset", "signo"));
    if (rc == -1) {
      publishCapturedErrno(state);
    }
    return rc;
  }

  /**
   * {@code sigprocmask}: {@code int sigprocmask(int how, const sigset_t
   * *set, sigset_t *oldset)}. True passthrough; either set pointer may be
   * C {@code NULL} (Java {@code null} or {@code Addr.nullAddr()}), which
   * is exactly how the JSTG restore leg passes {@code nullPtr} for
   * oldset and the query idiom passes {@code NULL} for set. Callers that
   * change the process mask must restore it strictly (try/finally); this
   * helper itself only performs the one call. JSTG {@code capi unsafe
   * (how,set,oldset,void#)->int32} (ZC11 wrapper). Errno discipline as
   * {@link #fstat}.
   */
  public static int sigprocmask(long how, Addr set, Addr oldset) {
    Layout layout = layout();
    MemorySegment setSeg = sliceOrNull(set, layout.sigsetBytes, "sigprocmask", "set");
    MemorySegment oldSeg = sliceOrNullOutput(oldset, layout.sigsetBytes, "sigprocmask", "oldset");
    MemorySegment state = ERRNO_STATE.get();
    int rc = invokeSigprocmask(state, checkedCInt(how, "sigprocmask", "how"), setSeg, oldSeg);
    if (rc == -1) {
      publishCapturedErrno(state);
    }
    return rc;
  }

  // ---- FFM binding (NativeMath discipline) ----

  /** Frozen Darwin provider. */
  private static final String[] DARWIN_LIBS = {"/usr/lib/libSystem.B.dylib"};

  /** Frozen ordered Linux providers; first load resolving all rows wins. */
  private static final String[] LINUX_LIBS = {
    "/lib/x86_64-linux-gnu/libc.so.6",
    "/lib/aarch64-linux-gnu/libc.so.6",
    "/lib64/libc.so.6",
    "/usr/lib/libc.so.6",
    "/lib/libc.so.6",
  };

  /**
   * Frozen LOGICAL binding rows; each resolves to the platform's exact
   * native symbol via {@link #resolvedSymbol} at bind time. Descriptors
   * are fixed below.
   */
  private static final List<String> TABLE =
      List.of("fstat", "tcgetattr", "sigemptyset", "sigaddset", "sigprocmask", "tcsetattr");

  private static final int FSTAT = 0;
  private static final int TCGETATTR = 1;
  private static final int SIGEMPTYSET = 2;
  private static final int SIGADDSET = 3;
  private static final int SIGPROCMASK = 4;
  private static final int TCSETATTR = 5;

  /** Frozen symbol name to dispatch index. */
  private static final Map<String, Integer> INDEX = new HashMap<>();

  static {
    for (int i = 0; i < TABLE.size(); i++) {
      if (INDEX.put(TABLE.get(i), i) != null) {
        throw new AssertionError("PosixTermOps duplicate symbol: " + TABLE.get(i));
      }
    }
    if (TABLE.size() != 6 || INDEX.size() != 6) {
      throw new AssertionError("PosixTermOps frozen table must hold 6 symbols");
    }
  }

  /** Capture-state layout and errno member offset (pure layout, no binding). */
  private static final StructLayout CAPTURE_LAYOUT = Linker.Option.captureStateLayout();

  /**
   * B3 Posix-IO (See Note [B3 Posix IO Inline Budget] in {@link
   * PosixFdOps}): carrier-thread-local preallocated errno capture
   * segment. Every facade below used to open a confined arena per call
   * just to hold the capture state; this segment is allocated once per
   * carrier thread and reused with zero per-call allocation. Race-free by
   * construction: each FFM downcall overwrites the segment through the
   * capture handle and the caller reads {@code errno} from it in the same
   * straight-line region before returning, so no stale or torn state can
   * cross calls; the synchronous native transition is the only writer.
   */
  private static final ThreadLocal<MemorySegment> ERRNO_STATE =
      ThreadLocal.withInitial(() -> Arena.ofAuto().allocate(CAPTURE_LAYOUT));

  private static final long ERRNO_OFF =
      CAPTURE_LAYOUT.byteOffset(MemoryLayout.PathElement.groupElement("errno"));

  /**
   * All-or-nothing native binding: eagerly validated symbol addresses plus
   * the provider path. Downcall handles are built lazily on first use
   * (thread-safe per-handle init), so cold-start selection pays only the
   * dlopen + symbol validation cost.
   */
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
   * Published frozen table view. Pure metadata: available in every
   * profile without binding anything. Package-private.
   */
  static List<String> symbolTable() {
    return TABLE;
  }

  /**
   * True on Darwin x86_64 (LP64 Intel Mac), where the 64-bit-inode
   * stat ABI requires the suffixed symbol. Package-private.
   */
  static boolean isDarwinX86_64() {
    String os = System.getProperty("os.name", "");
    String arch = System.getProperty("os.arch", "");
    return isDarwinOs(os) && (arch.equals("x86_64") || arch.equals("amd64"));
  }

  /**
   * The exact native symbol for a logical table row on this JVM.
   * Darwin x86_64 {@code fstat} resolves to {@code fstat$INODE64}
   * (SDK 15.4 sys/cdefs.h: {@code __DARWIN_ONLY_64_BIT_INO_T=0});
   * Darwin arm64 ({@code ONLY=1}) and Linux resolve to the bare
   * name. All other rows resolve to themselves. Pure metadata:
   * available without binding. Package-private provenance.
   */
  static String resolvedSymbol(String logical) {
    if ("fstat".equals(logical) && isDarwinX86_64()) {
      return "fstat$INODE64";
    }
    return logical;
  }

  /**
   * True once {@link #selectNativeProfile()} has succeeded. Never unsets.
   * Package-private.
   */
  static boolean isNativeProfile() {
    return nativeBinding != null;
  }

  /**
   * Fail-closed native-access gate, before any library load is attempted.
   * Package-private.
   */
  static void requireNativeAccess() {
    if (!PosixTermOps.class.getModule().isNativeAccessEnabled()) {
      throw new IllegalStateException(
          "REFUSED: PosixTermOps requires JVM native access for this module"
              + " (--enable-native-access=ALL-UNNAMED); refusing to bind libc"
              + " without the grant");
    }
  }

  /**
   * One-way, idempotent native-profile selection: gate, then resolve all
   * all six symbols from the frozen provider with errno capture, or throw
   * leaving the pure profile in force. Package-private: trusted
   * in-package callers only (startup selection and the same-package
   * check).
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

  /**
   * The bound provider path. Requires the native profile. Read-only
   * observation for binding provenance records. Package-private.
   */
  static String boundLibrary() {
    Binding binding = nativeBinding;
    if (binding == null) {
      throw new IllegalStateException(
          "REFUSED: PosixTermOps boundLibrary requires the native profile");
    }
    return binding.library;
  }

  /**
   * Native address of one frozen LOGICAL symbol (see {@link #resolvedSymbol}
   * for the exact native name bound). Requires the native profile;
   * unknown names are rejected. Package-private.
   */
  static long symbolAddress(String symbol) {
    Binding binding = nativeBinding;
    if (binding == null) {
      throw new IllegalStateException(
          "REFUSED: PosixTermOps symbolAddress requires the native profile;"
              + " pure profile has no libc binding");
    }
    Integer index = INDEX.get(symbol);
    if (index == null) {
      throw new IllegalArgumentException(
          "PosixTermOps unknown symbol '" + symbol + "'; not one of the frozen " + TABLE.size());
    }
    return binding.addresses[index].address();
  }

  // The restricted call below (explicit library load) is part of the native
  // surface of this seam; the downcall link with errno capture moved to
  // linkHandle (lazy, on first use). Suppression is scoped to these methods
  // only, and the JVM still requires --enable-native-access at run time.
  //
  // <p>Startup contract: every frozen symbol must resolve here, eagerly, or
  // selection throws leaving the pure profile in force (fail-closed exit 5
  // upstream). Only the downcallHandle adapter construction is deferred.
  @SuppressWarnings("restricted")
  private static Binding bind() {
    String os = System.getProperty("os.name", "");
    String[] candidates;
    if (isDarwinOs(os)) {
      candidates = DARWIN_LIBS.clone();
    } else if (isLinuxOs(os)) {
      candidates = PosixLibcLookup.extended(LINUX_LIBS).toArray(new String[0]);
    } else {
      throw new IllegalStateException(
          "REFUSED: PosixTermOps has no pinned libc provider for os.name=" + os);
    }
    String failure = "";
    for (String path : candidates) {
      SymbolLookup lookup;
      try {
        lookup = SymbolLookup.libraryLookup(path, Arena.global());
      } catch (IllegalCallerException e) {
        throw new IllegalStateException(
            "REFUSED: PosixTermOps native-profile selection denied: JVM native"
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
        String nativeName = resolvedSymbol(name);
        MemorySegment symbol;
        try {
          symbol = lookup.find(nativeName).orElse(null);
        } catch (RuntimeException e) {
          failure += " [" + path + "#" + name + " (native " + nativeName + "): " + e + "]";
          rowFailed = true;
          break;
        }
        if (symbol == null) {
          failure += " [" + path + ": missing symbol " + name + " (native " + nativeName + ")]";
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
        "PosixTermOps native-profile selection failed: no frozen provider"
            + " resolved all " + TABLE.size() + " symbols:"
            + failure);
  }

  private static FunctionDescriptor descriptor(int index) {
    return switch (index) {
      case FSTAT, TCGETATTR ->
          FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.JAVA_INT, ValueLayout.ADDRESS);
      case SIGEMPTYSET -> FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS);
      case SIGADDSET ->
          FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.JAVA_INT);
      case SIGPROCMASK ->
          FunctionDescriptor.of(
              ValueLayout.JAVA_INT,
              ValueLayout.JAVA_INT,
              ValueLayout.ADDRESS,
              ValueLayout.ADDRESS);
      case TCSETATTR ->
          FunctionDescriptor.of(
              ValueLayout.JAVA_INT,
              ValueLayout.JAVA_INT,
              ValueLayout.JAVA_INT,
              ValueLayout.ADDRESS);
      default -> throw new AssertionError("PosixTermOps bad dispatch index " + index);
    };
  }

  private static MethodHandle handle(int index, String facade) {
    Binding binding = nativeBinding;
    if (binding == null) {
      throw new IllegalStateException(
          "REFUSED: PosixTermOps " + facade + " requires the native profile;"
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
          "REFUSED: PosixTermOps native-profile selection denied while linking " + name + ": " + e,
          e);
    } catch (RuntimeException e) {
      throw new IllegalStateException(
          "PosixTermOps downcall linking failed: " + name + ": " + e, e);
    }
  }

  private static IllegalStateException failed(String symbol, Throwable cause) {
    return new IllegalStateException(
        "PosixTermOps downcall failed: " + symbol + ": " + cause, cause);
  }

  private static int invokeFstat(MemorySegment state, int fd, MemorySegment buf) {
    MethodHandle h = handle(FSTAT, "fstat");
    try {
      return (int) h.invokeExact(state, fd, buf);
    } catch (Throwable t) {
      throw failed(resolvedSymbol("fstat"), t);
    }
  }

  private static int invokeTcgetattr(MemorySegment state, int fd, MemorySegment buf) {
    MethodHandle h = handle(TCGETATTR, "tcgetattr");
    try {
      return (int) h.invokeExact(state, fd, buf);
    } catch (Throwable t) {
      throw failed("tcgetattr", t);
    }
  }

  private static int invokeSigemptyset(MemorySegment state, MemorySegment buf) {
    MethodHandle h = handle(SIGEMPTYSET, "sigemptyset");
    try {
      return (int) h.invokeExact(state, buf);
    } catch (Throwable t) {
      throw failed("sigemptyset", t);
    }
  }

  private static int invokeSigaddset(MemorySegment state, MemorySegment buf, int signo) {
    MethodHandle h = handle(SIGADDSET, "sigaddset");
    try {
      return (int) h.invokeExact(state, buf, signo);
    } catch (Throwable t) {
      throw failed("sigaddset", t);
    }
  }

  private static int invokeSigprocmask(
      MemorySegment state, int how, MemorySegment set, MemorySegment oldset) {
    MethodHandle h = handle(SIGPROCMASK, "sigprocmask");
    try {
      return (int) h.invokeExact(state, how, set, oldset);
    } catch (Throwable t) {
      throw failed("sigprocmask", t);
    }
  }

  private static int invokeTcsetattr(
      MemorySegment state, int fd, int action, MemorySegment buf) {
    MethodHandle h = handle(TCSETATTR, "tcsetattr");
    try {
      return (int) h.invokeExact(state, fd, action, buf);
    } catch (Throwable t) {
      throw failed("tcsetattr", t);
    }
  }

  // ---- Addr bridging (FingerprintMd5 discipline) ----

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
   * The live address slice for a required (non-NULL) storage argument:
   * the full struct span is pre-validated, so a short buffer refuses
   * before any libc call. A Java {@code null} or {@code nullAddr} here is
   * refused (C would fault; fail closed instead).
   */
  private static MemorySegment sliceOf(Addr a, long size, String op, String what) {
    NativeSegment seg = segOf(a, op);
    long base = a.token;
    // B3 Posix-IO (See Note [B3 Posix IO Inline Budget] in {@link
    // PosixFdOps}): op/what ride separately so the success path builds no
    // label string; the refusal assembles it cold.
    requireSpan(seg, base, size, op, what);
    return seg.segment().asSlice(base, size);
  }

  /**
   * The live address slice for a nullable storage argument ({@code
   * sigprocmask} set/oldset only): a Java {@code null} or {@code
   * Addr.nullAddr()} (pure zero token) crosses as C {@code NULL}; any
   * other non-native Addr is refused.
   */
  private static MemorySegment sliceOrNull(Addr a, long size, String op, String what) {
    if (a == null || (a.profile() == Addr.Profile.PURE && a.token == 0L)) {
      return MemorySegment.NULL;
    }
    return sliceOf(a, size, op, what);
  }

  /**
   * The live address slice for a required OUTPUT storage argument: the
   * full struct span is pre-validated AND the target must be writable
   * with no lifted-cell intersection, else the WHOLE span is REFUSED
   * before any libc call (no partial effects, target bytes preserved,
   * errno untouched). Read-only targets refuse here (native writes
   * bypass the FFM read-only guard); const inputs use {@link #sliceOf}
   * where read-only stays legal.
   */
  private static MemorySegment sliceOfOutput(Addr a, long size, String op, String what) {
    NativeSegment seg = segOf(a, op);
    long base = a.token;
    requireSpan(seg, base, size, op, what);
    requireWritableTarget(seg, base, size, a, op, what);
    return seg.segment().asSlice(base, size);
  }

  /**
   * Nullable OUTPUT slice ({@code sigprocmask} oldset only): NULL passes
   * through, otherwise the {@link #sliceOfOutput} guards apply.
   */
  private static MemorySegment sliceOrNullOutput(Addr a, long size, String op, String what) {
    if (a == null || (a.profile() == Addr.Profile.PURE && a.token == 0L)) {
      return MemorySegment.NULL;
    }
    return sliceOfOutput(a, size, op, what);
  }

  /**
   * Output-target validation (FFI-A fix 2 rule): the WHOLE {@code
   * [base, base+len)} output span must be writable and lifted-disjoint,
   * else REFUSE before any native effect. Read-only refuses explicitly
   * (native writes bypass the FFM read-only guard); any full-range
   * lifted intersection refuses via the shared Addr guard (cell bytes
   * are non-authoritative). Call after {@link #requireSpan}, before the
   * native call or store; on refusal the caller performs no effect.
   */
  private static void requireWritableTarget(
      NativeSegment seg, long base, long len, Addr a, String op, String what) {
    if (seg.segment().isReadOnly()) {
      throw coldReadOnlyTarget(op, what, base, len);
    }
    // B3 Posix-IO (See Note [B3 Posix IO Inline Budget] in {@link
    // PosixFdOps}): the probe (and its label string) runs only when a
    // lifted table is installed. With no table the shared probe returns
    // at its own identical fast guard, so skipping the call assembles
    // nothing and refuses nothing new; with a table the exact original
    // call (and message) applies.
    if (seg.hasLiftedCells()) {
      a.refuseIfLiftedIntersect(op + " " + what, base, len);
    }
  }

  /**
   * B3 Posix-IO (See Note [B3 Posix IO Inline Budget] in {@link
   * PosixFdOps}): cold read-only-target refusal constructor, out of line
   * so the success path carries zero concatenation. Same message as the
   * inline throw it replaces.
   */
  private static IllegalStateException coldReadOnlyTarget(
      String op, String what, long base, long len) {
    return new IllegalStateException(
        "REFUSED: " + op + " " + what + " target is read-only; refusing output span ["
            + base + ",+" + len + ")");
  }

  /**
   * Target-defined bounds: the complete declared span {@code [base,
   * base+len)} must lie inside the live segment, else REFUSE before any
   * effect. Overflow-free: no address addition is performed here.
   *
   * <p>B3 Posix-IO (See Note [B3 Posix IO Inline Budget] in {@link
   * PosixFdOps}): op/what ride separately so the success path builds no
   * label string; the refusal assembles it cold. Same message as the
   * former single-label throw.
   */
  private static void requireSpan(NativeSegment seg, long base, long len, String op, String what) {
    long size = seg.byteSize();
    if (base < 0 || len < 0 || base > size || len > size - base) {
      throw new IllegalStateException(
          "REFUSED: " + op + " " + what + " span over [" + base + ",+" + len + ") outside 0.." + size);
    }
  }

  /**
   * Publish the captured errno on a {@code -1} result (EINVAL placeholder
   * when the capture is empty; never publish 0, which pinned
   * {@code throwErrnoIfMinus1} callers would misread as success-shaped).
   * Success-shaped returns never call this, preserving the cell like C.
   */
  private static void publishCapturedErrno(MemorySegment state) {
    int captured = state.get(ValueLayout.JAVA_INT, ERRNO_OFF);
    DeviceErrno.set(captured != 0 ? captured : DeviceErrno.EINVAL);
  }

  /**
   * Narrow a long-lane scalar (fd/action/signo/how) to the CInt lane,
   * refusing loudly BEFORE any downcall when it does not fit. A bare
   * {@code (int)} cast silently truncates (e.g. fd {@code 2^32} became
   * fd 0 and {@code fstat} succeeded on stdin), unlike the sibling
   * {@code PosixCwdOps.fchdir}/{@code PosixFileChangeOps} legs.
   */
  private static int checkedCInt(long value, String op, String what) {
    if (value != (int) value) {
      throw new IllegalStateException(
          "REFUSED: " + op + " " + what + " " + value + " outside the int32 lane");
    }
    return (int) value;
  }

  /** Checked address arithmetic; overflow faults like an out-of-span access. */
  private static long add(long base, long off) {
    try {
      return Math.addExact(base, off);
    } catch (ArithmeticException e) {
      throw new IndexOutOfBoundsException("PosixTermOps span arithmetic overflow");
    }
  }

  /*
   * Note [W296 Openpty]
   * ~~~~~~~~~~~~~~~~~~~~
   * The closure-archive census refuses openpty (9 hits, the
   * System.Posix.Terminal createSession/pty chain) because no RTS leg
   * existed. This leg is a direct libc downcall bound lazily and
   * per-symbol through {@link PosixLibcLookup#ptyCandidates()} (Darwin
   * libSystem; Linux libutil rows then libc rows) — deliberately NOT
   * a seventh row of the frozen six-symbol {@link #TABLE}: that table
   * is all-or-nothing at profile selection, and a libc missing
   * openpty must not fail fstat/tcgetattr selection for every other
   * lane (the PosixFdOps pathOp precedent).
   *
   * <p>Argument discipline follows this class: {@code amaster}/
   * {@code aslave} are required 4-byte OUTPUT spans (the two fd ints);
   * {@code name} is a nullable OUTPUT buffer (NULL asks libc to skip
   * the slave-name copy; a present name buffer must be writable and
   * at least {@link #MIN_OPENPTY_NAME_BUF} bytes of remaining span,
   * which libc fills with the slave name plus NUL — its input bytes,
   * including any early NUL, are not a length);
   * {@code termios} is the nullable pinned-layout const-input span
   * (when non-NULL, openpty installs the terminal attributes from
   * {@code *termp}, so a read-only buffer is legal C) and
   * {@code winsize} the nullable 8-byte const-input
   * {@code struct winsize} span
   * ({@code ws_row/ws_col/ws_xpixel/ws_ypixel}, four u16). A Java
   * {@code null} or {@code Addr.nullAddr()} means C NULL for the
   * three nullable arguments and is refused for the two fd out-params.
   * Errno discipline as {@link #fstat}: success preserves the cell,
   * -1 publishes the captured errno.
   */

  /** {@code struct winsize} span: four unsigned shorts on both profiles. */
  private static final long WINSIZE_BYTES = 8L;

  /** Lazily bound {@code openpty} handle (per-symbol, w296 providers). */
  private static volatile MethodHandle openptyHandle;
  private static volatile boolean openptyTried;

  @SuppressWarnings("restricted")
  private static MethodHandle openptyHandle() {
    MethodHandle h = openptyHandle;
    if (h != null || openptyTried) {
      return h;
    }
    synchronized (SELECT_LOCK) {
      if (openptyTried) {
        return openptyHandle;
      }
      requireNativeAccess();
      FunctionDescriptor desc = FunctionDescriptor.of(
          ValueLayout.JAVA_INT,
          ValueLayout.ADDRESS, ValueLayout.ADDRESS, ValueLayout.ADDRESS,
          ValueLayout.ADDRESS, ValueLayout.ADDRESS);
      for (String candidate : PosixLibcLookup.ptyCandidates()) {
        SymbolLookup lookup;
        try {
          lookup = SymbolLookup.libraryLookup(candidate, Arena.global());
        } catch (RuntimeException e) {
          continue;
        }
        var found = lookup.find("openpty");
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
      openptyHandle = h;
      openptyTried = true;
      return h;
    }
  }

  /**
   * Minimum {@code openpty} slave-name output span (bytes). libc
   * {@code openpty} copies the slave name (its {@code ptsname}) into
   * the caller's {@code name} buffer with no length argument, so the
   * pinned caller passes a PATH_MAX-class buffer; below this floor
   * libc would write past the guest segment end.
   */
  private static final long MIN_OPENPTY_NAME_BUF = 1024L;

  /**
   * Nullable {@code openpty} name OUTPUT span: NULL crosses as C NULL;
   * a present buffer is handed to libc whole ({@code [token,
   * segmentEnd)}), never trimmed to its first NUL — libc ignores any
   * input bytes and writes the slave name plus NUL there. The span
   * must be writable, lifted-disjoint, and at least
   * {@link #MIN_OPENPTY_NAME_BUF} bytes, else refusal BEFORE any
   * downcall (no fds allocated, errno untouched).
   */
  private static MemorySegment nameBufferOrNull(Addr a, String op, String what) {
    if (a == null || (a.profile() == Addr.Profile.PURE && a.token == 0L)) {
      return MemorySegment.NULL;
    }
    NativeSegment seg = segOf(a, op);
    long base = a.token;
    long size = seg.byteSize();
    requireSpan(seg, base, 1L, op, what);
    long remaining = size - base;
    if (remaining < MIN_OPENPTY_NAME_BUF) {
      throw new IllegalStateException(
          "REFUSED: " + op + " " + what + " span " + remaining + " at token " + base
              + " below the slave-name floor " + MIN_OPENPTY_NAME_BUF
              + " (libc writes the slave name unbounded into this buffer)");
    }
    requireWritableTarget(seg, base, remaining, a, op, what);
    return seg.segment().asSlice(base, remaining);
  }

  /**
   * {@code openpty(int *amaster, int *aslave, char *name, const struct
   * termios *termp, const struct winsize *winp)}: allocates a fresh
   * master/slave pty pair, writing the two fds through {@code amaster}
   * and {@code aslave} (required 4-byte output spans). {@code name},
   * {@code termios} and {@code winsize} may each be C NULL. Returns 0
   * on success, -1 with the captured errno published on failure
   * (EMFILE/ENFILE/ENOMEM from libc), like C. See Note [W296 Openpty].
   */
  public static int openpty(Addr amaster, Addr aslave, Addr name, Addr termios, Addr winsize) {
    Layout layout = layout();
    MethodHandle h = openptyHandle();
    if (h == null) {
      throw new IllegalStateException(
          "REFUSED: PosixTermOps.openpty has no libc openpty binding on this JVM");
    }
    MemorySegment master = sliceOfOutput(amaster, 4L, "openpty", "amaster");
    MemorySegment slave = sliceOfOutput(aslave, 4L, "openpty", "aslave");
    MemorySegment cName = nameBufferOrNull(name, "openpty", "name");
    MemorySegment cTermios = sliceOrNull(termios, layout.termiosSize, "openpty", "termios");
    MemorySegment cWinsize = sliceOrNull(winsize, WINSIZE_BYTES, "openpty", "winsize");
    MemorySegment state = ERRNO_STATE.get();
    try {
      int rc = (int) h.invokeExact(state, master, slave, cName, cTermios, cWinsize);
      if (rc == -1) {
        publishCapturedErrno(state);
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
          "REFUSED: PosixTermOps.openpty downcall failed: " + e, e);
    }
  }
}
