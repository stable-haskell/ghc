// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Cross-platform POSIX {@code open(2)} / {@code stat(2)} / {@code fcntl(2)}
 * integer constants for the Pixel blitz (Goal 0005).
 *
 * <p>Values match the platform ABIs GHC's {@code HsBase} {@code __hscore_*}
 * layer reads from the system headers: Darwin (macOS) numbers when the host
 * reports an {@code os.name} containing {@code mac} or {@code darwin}, Linux
 * numbers when it reports {@code linux}, and a fail-closed refusal for any
 * other platform or symbol. The access-mode constants ({@code O_RDONLY},
 * {@code O_WRONLY}, {@code O_RDWR}), the {@code F_*} commands and {@code
 * FD_CLOEXEC} are identical on both platforms; the creation/status flags
 * ({@code O_APPEND}, {@code O_CREAT}, {@code O_EXCL}, {@code O_TRUNC},
 * {@code O_NOCTTY}, {@code O_NONBLOCK}), {@code sizeof(struct stat)},
 * {@code sizeof(struct termios)} and the {@code d_name} offset differ and
 * are resolved per OS. {@code O_BINARY} is {@code 0} on every Unix profile
 * (it exists only for the Windows C runtime).
 *
 * <p>Every {@code __hscore_*} name is resolvable through {@link
 * #lookupConstant(String)} (which also accepts the short POSIX spelling),
 * and deterministically per OS through {@link #constantFor(String, String)}
 * so unit checks stay hermetic without mocking the host.
 */
public final class PosixOpenFlags {
  private PosixOpenFlags() {}

  // Platform-identical access modes (POSIX).
  /** Open read-only. */
  public static final int O_RDONLY = 0;
  /** Open write-only. */
  public static final int O_WRONLY = 1;
  /** Open read/write. */
  public static final int O_RDWR = 2;
  /** Access-mode mask ({@code O_ACCMODE}): {@code flags & O_ACCMODE} decodes the mode. */
  public static final int O_ACCMODE = 3;
  /** No-op on Unix; nonzero only on Windows runtimes. */
  public static final int O_BINARY = 0;

  // Platform-identical access(2) mode bits (POSIX <unistd.h>).
  /** Existence probe ({@code F_OK}). */
  public static final int F_OK = 0;
  /** Readability probe ({@code R_OK}). */
  public static final int R_OK = 4;
  /** Writability probe ({@code W_OK}). */
  public static final int W_OK = 2;
  /** Executability probe ({@code X_OK}). */
  public static final int X_OK = 1;

  // Platform-identical fcntl commands and close-on-exec flag (POSIX).
  /** Duplicate file descriptor ({@code F_DUPFD} not exposed here). */
  public static final int F_GETFD = 1;
  /** Set file descriptor flags. */
  public static final int F_SETFD = 2;
  /** Get file status flags. */
  public static final int F_GETFL = 3;
  /** Set file status flags. */
  public static final int F_SETFL = 4;
  /** Close-on-exec flag bit. */
  public static final int FD_CLOEXEC = 1;

  // Platform-identical file-type bits (POSIX <sys/stat.h>).
  /** Mask for the file-type bits. */
  public static final int S_IFMT = 0170000;
  /** Regular file. */
  public static final int S_IFREG = 0100000;
  /** Directory. */
  public static final int S_IFDIR = 0040000;
  /** FIFO/pipe. */
  public static final int S_IFIFO = 0010000;
  /** Character device. */
  public static final int S_IFCHR = 0020000;
  /** Block device. */
  public static final int S_IFBLK = 0060000;
  /** Socket. */
  public static final int S_IFSOCK = 0140000;
  /** Symbolic link. */
  public static final int S_IFLNK = 0120000;

  // Darwin (macOS) creation/status flags (<sys/fcntl.h>).
  /** Darwin {@code O_NONBLOCK}. */
  public static final int DARWIN_O_NONBLOCK = 0x4;
  /** Darwin {@code O_APPEND}. */
  public static final int DARWIN_O_APPEND = 0x8;
  /** Darwin {@code O_CREAT}. */
  public static final int DARWIN_O_CREAT = 0x200;
  /** Darwin {@code O_TRUNC}. */
  public static final int DARWIN_O_TRUNC = 0x400;
  /** Darwin {@code O_EXCL}. */
  public static final int DARWIN_O_EXCL = 0x800;
  /** Darwin {@code O_NOCTTY}. */
  public static final int DARWIN_O_NOCTTY = 0x20000;
  /** Darwin {@code O_NOFOLLOW} (<sys/fcntl.h>). */
  public static final int DARWIN_O_NOFOLLOW = 0x100;
  /** Darwin {@code O_DIRECTORY} (<sys/fcntl.h>). */
  public static final int DARWIN_O_DIRECTORY = 0x100000;
  /** Darwin {@code O_CLOEXEC} (<sys/fcntl.h>). */
  public static final int DARWIN_O_CLOEXEC = 0x1000000;
  /** Darwin {@code O_SYNC} (<sys/_types/_o_sync.h>). */
  public static final int DARWIN_O_SYNC = 0x80;
  /** Darwin {@code O_DSYNC} (<sys/_types/_o_dsync.h>). */
  public static final int DARWIN_O_DSYNC = 0x400000;
  /** Darwin {@code O_ASYNC} (<sys/fcntl.h>). O_RSYNC/O_DIRECT/O_NOATIME/
   *  O_LARGEFILE/O_PATH/O_TMPFILE do not exist on Darwin: refuse closed. */
  public static final int DARWIN_O_ASYNC = 0x40;
  /** Darwin {@code sizeof(struct stat)} (64-bit). */
  public static final int DARWIN_SIZEOF_STAT = 144;
  /** Darwin {@code sizeof(struct termios)}. */
  public static final int DARWIN_SIZEOF_TERMIOS = 72;
  /** Darwin {@code offsetof(struct dirent, d_name)}. */
  public static final int DARWIN_D_NAME = 21;

  // Linux creation/status flags (asm-generic {@code <fcntl.h>}).
  /** Linux {@code O_NONBLOCK}. */
  public static final int LINUX_O_NONBLOCK = 0x800;
  /** Linux {@code O_APPEND}. */
  public static final int LINUX_O_APPEND = 0x400;
  /** Linux {@code O_CREAT}. */
  public static final int LINUX_O_CREAT = 0x40;
  /** Linux {@code O_TRUNC}. */
  public static final int LINUX_O_TRUNC = 0x200;
  /** Linux {@code O_EXCL}. */
  public static final int LINUX_O_EXCL = 0x80;
  /** Linux {@code O_NOCTTY}. */
  public static final int LINUX_O_NOCTTY = 0x100;
  /** Linux {@code O_NOFOLLOW} (asm-generic: 0400000 octal). */
  public static final int LINUX_O_NOFOLLOW = 0x20000;
  /** Linux {@code O_DIRECTORY} (asm-generic: 0200000 octal). */
  public static final int LINUX_O_DIRECTORY = 0x10000;
  /** Linux {@code O_CLOEXEC} (asm-generic: 02000000 octal). */
  public static final int LINUX_O_CLOEXEC = 0x80000;
  /** Linux {@code O_DSYNC} (asm-generic: 010000 octal). */
  public static final int LINUX_O_DSYNC = 0x1000;
  /** Linux {@code O_RSYNC} (asm-generic {@code __O_SYNC}: 04000000 octal = 0x100000). */
  public static final int LINUX_O_RSYNC = 0x100000;
  /** Linux {@code O_SYNC} ({@code __O_SYNC|O_DSYNC}: 04010000 octal = 0x101000). */
  public static final int LINUX_O_SYNC = 0x101000;
  /** Linux {@code O_DIRECT} (asm-generic: 040000 octal). */
  public static final int LINUX_O_DIRECT = 0x4000;
  /** Linux {@code O_ASYNC} (glibc: 020000 octal). */
  public static final int LINUX_O_ASYNC = 0x2000;
  /** Linux {@code O_LARGEFILE} (asm-generic: 0100000 octal). */
  public static final int LINUX_O_LARGEFILE = 0x8000;
  /** Linux {@code O_NOATIME} (asm-generic: 01000000 octal). */
  public static final int LINUX_O_NOATIME = 0x40000;
  /** Linux {@code O_PATH} (asm-generic: 010000000 octal). */
  public static final int LINUX_O_PATH = 0x200000;
  /** Linux {@code O_TMPFILE} ({@code __O_TMPFILE|O_DIRECTORY}). */
  public static final int LINUX_O_TMPFILE = 0x410000;
  /** Linux {@code sizeof(struct stat)} (x86_64 glibc; aarch64 uses 128). */
  public static final int LINUX_SIZEOF_STAT_X86_64 = 144;
  /** Linux {@code sizeof(struct stat)} (aarch64 glibc). */
  public static final int LINUX_SIZEOF_STAT_AARCH64 = 128;
  /** Linux {@code sizeof(struct termios)} (glibc). */
  public static final int LINUX_SIZEOF_TERMIOS = 60;
  /** Linux {@code offsetof(struct dirent, d_name)} (getdents/glibc). */
  public static final int LINUX_D_NAME = 19;

  /** Host-resolved {@code O_NONBLOCK}. */
  public static final int O_NONBLOCK = resolveHost(
      DARWIN_O_NONBLOCK, LINUX_O_NONBLOCK);
  /** Host-resolved {@code O_NOCTTY}. */
  public static final int O_NOCTTY = resolveHost(
      DARWIN_O_NOCTTY, LINUX_O_NOCTTY);
  /** Host-resolved {@code O_APPEND}. */
  public static final int O_APPEND = resolveHost(
      DARWIN_O_APPEND, LINUX_O_APPEND);
  /** Host-resolved {@code O_CREAT}. */
  public static final int O_CREAT = resolveHost(
      DARWIN_O_CREAT, LINUX_O_CREAT);
  /** Host-resolved {@code O_EXCL}. */
  public static final int O_EXCL = resolveHost(
      DARWIN_O_EXCL, LINUX_O_EXCL);
  /** Host-resolved {@code O_TRUNC}. */
  public static final int O_TRUNC = resolveHost(
      DARWIN_O_TRUNC, LINUX_O_TRUNC);
  /** Host-resolved {@code O_NOFOLLOW}. */
  public static final int O_NOFOLLOW = resolveHost(
      DARWIN_O_NOFOLLOW, LINUX_O_NOFOLLOW);
  /** Host-resolved {@code O_DIRECTORY}. */
  public static final int O_DIRECTORY = resolveHost(
      DARWIN_O_DIRECTORY, LINUX_O_DIRECTORY);
  /** Host-resolved {@code O_CLOEXEC}. */
  public static final int O_CLOEXEC = resolveHost(
      DARWIN_O_CLOEXEC, LINUX_O_CLOEXEC);
  /** Host-resolved {@code O_SYNC}. */
  public static final int O_SYNC = resolveHost(DARWIN_O_SYNC, LINUX_O_SYNC);
  /** Host-resolved {@code O_DSYNC}. */
  public static final int O_DSYNC = resolveHost(DARWIN_O_DSYNC, LINUX_O_DSYNC);
  /** Host-resolved {@code O_ASYNC}. */
  public static final int O_ASYNC = resolveHost(DARWIN_O_ASYNC, LINUX_O_ASYNC);
  /** Host-resolved {@code sizeof(struct stat)}. */
  public static final int SIZEOF_STAT = resolveStatSize();
  /** Host-resolved {@code sizeof(struct termios)}. */
  public static final int SIZEOF_TERMIOS = resolveHost(
      DARWIN_SIZEOF_TERMIOS, LINUX_SIZEOF_TERMIOS);
  /** Host-resolved {@code offsetof(struct dirent, d_name)}. */
  public static final int D_NAME = resolveHost(
      DARWIN_D_NAME, LINUX_D_NAME);

  /**
   * Reports whether an {@code os.name} string selects the Darwin table.
   *
   * @param osName value of the {@code os.name} system property, or any
   *     probe string; must be non-null.
   * @return {@code true} for Darwin/macOS names.
   */
  public static boolean isDarwin(String osName) {
    if (osName == null) {
      throw new IllegalArgumentException("osName must be non-null");
    }
    String lower = osName.toLowerCase(java.util.Locale.ROOT);
    return lower.contains("mac") || lower.contains("darwin");
  }

  /**
   * Reports whether an {@code os.name} string selects the Linux table.
   *
   * @param osName value of the {@code os.name} system property, or any
   *     probe string; must be non-null.
   * @return {@code true} for Linux names.
   */
  public static boolean isLinux(String osName) {
    if (osName == null) {
      throw new IllegalArgumentException("osName must be non-null");
    }
    return osName.toLowerCase(java.util.Locale.ROOT).contains("linux");
  }

  /**
   * Resolves a constant name against an explicit OS probe string without
   * touching the host. Accepts both the GHC {@code __hscore_*} spelling
   * and the short POSIX spelling (for example {@code O_NONBLOCK}).
   *
   * @param osName {@code os.name}-style probe string; must select Darwin
   *     or Linux.
   * @param name constant name; must be known.
   * @return the ABI integer for that OS.
   * @throws IllegalArgumentException for null inputs, unknown platforms,
   *     or unknown symbols (fail closed, never a silent zero).
   */
  public static int constantFor(String osName, String name) {
    if (osName == null || name == null) {
      throw new IllegalArgumentException("osName and name must be non-null");
    }
    boolean darwin = isDarwin(osName);
    boolean linux = isLinux(osName);
    if (!darwin && !linux) {
      throw new IllegalArgumentException("unsupported platform: " + osName);
    }
    String key = name.startsWith("__hscore_")
        ? name.substring("__hscore_".length()) : name;
    switch (key) {
      case "o_rdonly":
      case "O_RDONLY":
        return O_RDONLY;
      case "o_wronly":
      case "O_WRONLY":
        return O_WRONLY;
      case "o_rdwr":
      case "O_RDWR":
        return O_RDWR;
      case "o_binary":
      case "O_BINARY":
        return O_BINARY;
      case "f_ok":
      case "F_OK":
        return F_OK;
      case "r_ok":
      case "R_OK":
        return R_OK;
      case "w_ok":
      case "W_OK":
        return W_OK;
      case "x_ok":
      case "X_OK":
        return X_OK;
      case "o_append":
      case "O_APPEND":
        return darwin ? DARWIN_O_APPEND : LINUX_O_APPEND;
      case "o_creat":
      case "O_CREAT":
        return darwin ? DARWIN_O_CREAT : LINUX_O_CREAT;
      case "o_excl":
      case "O_EXCL":
        return darwin ? DARWIN_O_EXCL : LINUX_O_EXCL;
      case "o_trunc":
      case "O_TRUNC":
        return darwin ? DARWIN_O_TRUNC : LINUX_O_TRUNC;
      case "o_noctty":
      case "O_NOCTTY":
        return darwin ? DARWIN_O_NOCTTY : LINUX_O_NOCTTY;
      case "o_nonblock":
      case "O_NONBLOCK":
        return darwin ? DARWIN_O_NONBLOCK : LINUX_O_NONBLOCK;
      case "o_nofollow":
      case "O_NOFOLLOW":
        return darwin ? DARWIN_O_NOFOLLOW : LINUX_O_NOFOLLOW;
      case "o_directory":
      case "O_DIRECTORY":
        return darwin ? DARWIN_O_DIRECTORY : LINUX_O_DIRECTORY;
      case "o_cloexec":
      case "O_CLOEXEC":
        return darwin ? DARWIN_O_CLOEXEC : LINUX_O_CLOEXEC;
      case "o_accmode":
      case "O_ACCMODE":
        return O_ACCMODE;
      case "o_sync":
      case "O_SYNC":
        return darwin ? DARWIN_O_SYNC : LINUX_O_SYNC;
      case "o_dsync":
      case "O_DSYNC":
        return darwin ? DARWIN_O_DSYNC : LINUX_O_DSYNC;
      case "o_async":
      case "O_ASYNC":
        return darwin ? DARWIN_O_ASYNC : LINUX_O_ASYNC;
      case "o_rsync":
      case "O_RSYNC":
        return linuxOnly(darwin, LINUX_O_RSYNC, name);
      case "o_direct":
      case "O_DIRECT":
        return linuxOnly(darwin, LINUX_O_DIRECT, name);
      case "o_noatime":
      case "O_NOATIME":
        return linuxOnly(darwin, LINUX_O_NOATIME, name);
      case "o_largefile":
      case "O_LARGEFILE":
        return linuxOnly(darwin, LINUX_O_LARGEFILE, name);
      case "o_path":
      case "O_PATH":
        return linuxOnly(darwin, LINUX_O_PATH, name);
      case "o_tmpfile":
      case "O_TMPFILE":
        return linuxOnly(darwin, LINUX_O_TMPFILE, name);
      case "f_getfd":
      case "F_GETFD":
        return F_GETFD;
      case "f_setfd":
      case "F_SETFD":
        return F_SETFD;
      case "f_getfl":
      case "F_GETFL":
        return F_GETFL;
      case "f_setfl":
      case "F_SETFL":
        return F_SETFL;
      case "fd_cloexec":
      case "FD_CLOEXEC":
        return FD_CLOEXEC;
      case "s_isreg":
      case "S_ISREG":
      case "s_isdir":
      case "S_ISDIR":
      case "s_isfifo":
      case "S_ISFIFO":
      case "s_ischr":
      case "S_ISCHR":
      case "s_isblk":
      case "S_ISBLK":
      case "s_issock":
      case "S_ISSOCK":
      case "s_islnk":
      case "S_ISLNK":
        // Predicate selectors are not integers; callers use the
        // s_is*(mode) helpers. Refuse closed rather than invent a value.
        throw new IllegalArgumentException(
            "predicate selector has no integer value: " + name);
      case "d_name":
      case "D_NAME":
        return darwin ? DARWIN_D_NAME : LINUX_D_NAME;
      case "sizeof_stat":
      case "SIZEOF_STAT":
        return darwin ? DARWIN_SIZEOF_STAT : defaultLinuxStat(osName);
      case "sizeof_termios":
      case "SIZEOF_TERMIOS":
        return darwin ? DARWIN_SIZEOF_TERMIOS : LINUX_SIZEOF_TERMIOS;
      default:
        throw new IllegalArgumentException("unknown constant: " + name);
    }
  }

  /**
   * Resolves a constant name against the host platform.
   *
   * @param name {@code __hscore_*} or short POSIX spelling; must be known
   *     and non-null.
   * @return the host ABI integer.
   * @throws IllegalArgumentException for unknown symbols (fail closed).
   * @throws UnsupportedOperationException when the host is neither Darwin
   *     nor Linux.
   */
  public static int lookupConstant(String name) {
    if (name == null) {
      throw new IllegalArgumentException("name must be non-null");
    }
    // Qualify with os.arch so arch-sensitive rows (sizeof_stat) resolve
    // for the true host; constantFor stays hermetic in this string.
    String probe = System.getProperty("os.name", "") + " "
        + System.getProperty("os.arch", "");
    return constantFor(probe, name);
  }

  /** Decoded access mode of an open-flag word ({@code flags & O_ACCMODE}). */
  public static int accessMode(int flags) {
    return flags & O_ACCMODE;
  }

  /** {@code __hscore_o_excl}: the host-resolved {@code O_EXCL} bit. */
  public static int oExcl() {
    return O_EXCL;
  }

  /** {@code __hscore_o_trunc}: the host-resolved {@code O_TRUNC} bit. */
  public static int oTrunc() {
    return O_TRUNC;
  }

  /** {@code __hscore_o_binary}: {@code O_BINARY} (0 on every Unix profile). */
  public static int oBinary() {
    return O_BINARY;
  }

  private static int linuxOnly(boolean darwin, int linuxValue, String name) {
    if (darwin) {
      throw new IllegalArgumentException("constant absent on Darwin: " + name);
    }
    return linuxValue;
  }

  /** Regular-file predicate ({@code S_ISREG}). */
  public static boolean s_isreg(int mode) {
    return (mode & S_IFMT) == S_IFREG;
  }

  /** Directory predicate ({@code S_ISDIR}). */
  public static boolean s_isdir(int mode) {
    return (mode & S_IFMT) == S_IFDIR;
  }

  /** FIFO predicate ({@code S_ISFIFO}). */
  public static boolean s_isfifo(int mode) {
    return (mode & S_IFMT) == S_IFIFO;
  }

  /** Character-device predicate ({@code S_ISCHR}). */
  public static boolean s_ischr(int mode) {
    return (mode & S_IFMT) == S_IFCHR;
  }

  /** Block-device predicate ({@code S_ISBLK}). */
  public static boolean s_isblk(int mode) {
    return (mode & S_IFMT) == S_IFBLK;
  }

  /** Socket predicate ({@code S_ISSOCK}). */
  public static boolean s_issock(int mode) {
    return (mode & S_IFMT) == S_IFSOCK;
  }

  /** Symlink predicate ({@code S_ISLNK}). */
  public static boolean s_islnk(int mode) {
    return (mode & S_IFMT) == S_IFLNK;
  }

  private static int resolveStatSize() {
    String os = System.getProperty("os.name", "");
    if (isDarwin(os)) {
      return DARWIN_SIZEOF_STAT;
    }
    if (isLinux(os)) {
      String arch = System.getProperty("os.arch", "").toLowerCase(
          java.util.Locale.ROOT);
      if (arch.contains("aarch64") || arch.contains("arm64")) {
        return LINUX_SIZEOF_STAT_AARCH64;
      }
      return LINUX_SIZEOF_STAT_X86_64;
    }
    throw new ExceptionInInitializerError(
        new UnsupportedOperationException("unsupported platform: " + os));
  }

  private static int resolveHost(int darwin, int linux) {
    String os = System.getProperty("os.name", "");
    if (isDarwin(os)) {
      return darwin;
    }
    if (isLinux(os)) {
      return linux;
    }
    throw new ExceptionInInitializerError(
        new UnsupportedOperationException("unsupported platform: " + os));
  }

  private static int defaultLinuxStat(String osName) {
    // Hermetic in the probe string: only an explicit arch token selects
    // the aarch64 table; a bare "Linux" probe means the x86_64 default.
    // Host lookups qualify the probe with os.arch (see lookupConstant).
    String lower = osName.toLowerCase(java.util.Locale.ROOT);
    if (lower.contains("aarch64") || lower.contains("arm64")) {
      return LINUX_SIZEOF_STAT_AARCH64;
    }
    return LINUX_SIZEOF_STAT_X86_64;
  }
}
