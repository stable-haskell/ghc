// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.File;
import java.io.IOException;
import java.nio.file.DirectoryStream;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.ConcurrentMap;
import java.util.concurrent.atomic.AtomicLong;
import java.nio.charset.StandardCharsets;
import java.nio.file.LinkOption;
import java.nio.file.attribute.BasicFileAttributeView;
import java.nio.file.attribute.FileTime;
import java.nio.file.attribute.PosixFilePermission;
import java.util.EnumSet;
import java.util.HashMap;
import java.util.Set;

/**
 * Deterministic pure-Java RTS legs for the {@code System.Directory} and
 * {@code System.Process} closures that Pixel runs otherwise refuse to link.
 *
 * <p>Fail-closed contract (mirrors the {@code PosixFdOps} {@code -1} style):
 * every filesystem/process error (missing path, non-empty directory,
 * failed rename, failed spawn, unknown handle) is reported as a sentinel
 * ({@code -1} for {@code int}/{@code long} legs, {@code null} for
 * {@code String} legs) instead of throwing. Only a {@code null} argument
 * is a programmer error and refuses with {@link NullPointerException}.
 * Any path whose segments contain {@code ".."} is rejected closed as a
 * traversal attempt, before any filesystem access.
 *
 * <p>Directory iteration snapshots and sorts entry names at
 * {@link #opendir}, so {@link #readdir} order is deterministic.
 * {@link #fileStatus} reports POSIX stat fields for path legs.
 * Spawned processes never block the RTS on output: stdout/stderr are
 * discarded, and the stdin pipe is closed at spawn so a child
 * reading stdin observes EOF.
 */
public final class DirectoryAndProcessOps {
  private DirectoryAndProcessOps() {}

  /** Sentinel for a refused/failed handle-returning leg. */
  public static final long INVALID_HANDLE = -1L;

  /** Sentinel for a refused/failed status-returning leg. */
  public static final int OP_FAILED = -1;

  private static final AtomicLong NEXT_HANDLE = new AtomicLong(1L);
  private static final ConcurrentMap<Long, DirHandle> DIRS =
      new ConcurrentHashMap<>();
  private static final ConcurrentMap<Long, Child> PROCS =
      new ConcurrentHashMap<>();
  /** pid -> spawn handle for every live child (single-claim reap registry). */
  private static final ConcurrentMap<Long, Long> PID_INDEX =
      new ConcurrentHashMap<>();

  /**
   * One spawned child. Exactly one shape holds: a legacy Java
   * {@link Process} (pure-profile fallback, whose exit value merges
   * {@code exit(128+n)} with signal death) or a {@code posix_spawn}
   * pid reaped by our own {@code waitpid} (exact decoding; see
   * Note [Posix spawn path] below). {@code arena} owns the spawn
   * argv/env/attr segments and is closed once the child is reaped.
   */
  private static final class Child {
    final long pid;
    final Process legacy;
    final java.lang.foreign.Arena arena;

    Child(long pid, Process legacy, java.lang.foreign.Arena arena) {
      this.pid = pid;
      this.legacy = legacy;
      this.arena = arena;
    }

    boolean isLegacy() {
      return legacy != null;
    }
  }

  /** Exit status learned by a wait/poll, keyed by spawn handle. */
  private static final ConcurrentMap<Long, Integer> EXIT_CACHE =
      new ConcurrentHashMap<>();

  /**
   * Raw words orphaned by a cancelled in-flight kernel claim, keyed by
   * pid; consumed exactly once by a later raw wait attempt. Bounded so a
   * cancelled-and-never-retried reap cannot grow without limit.
   */
  // Note [Orphan generation guard]
  // Guarded by ORPHAN_LOCK (insertion-ordered for eldest eviction).
  // registerPid removes under the same lock, so a preserve racing a
  // pid reuse either lands before registration (and is removed) or
  // sees the live PID_INDEX entry (and is refused): a stale word can
  // never shadow a newer generation of the same pid.
  private static final Object ORPHAN_LOCK = new Object();
  private static final LinkedHashMap<Long, Integer> ORPHAN_RAW = new LinkedHashMap<>();
  private static final int ORPHAN_RAW_CAPACITY = 1024;

  /** {@link #getProcessExitCode} result while the child is still running. */
  public static final int PROCESS_RUNNING = -2;

  /** Snapshot of one open directory iteration. */
  private static final class DirHandle {
    final List<String> names;
    int next;

    DirHandle(List<String> names) {
      this.names = names;
      this.next = 0;
    }
  }

  private static boolean hasTraversal(String path) {
    for (String seg : path.replace('\\', '/').split("/", -1)) {
      if (seg.equals("..")) {
        return true;
      }
    }
    return false;
  }

  private static Path checkedPath(String path) {
    Objects.requireNonNull(path, "path");
    if (path.isEmpty() || hasTraversal(path)) {
      return null;
    }
    try {
      return Paths.get(path);
    } catch (RuntimeException e) {
      return null;
    }
  }

  /*
   * Note [Errno publication on the -1 legs]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Every int/long leg here answers -1 fail-closed and the Haskell
   * caller then reads the device errno cell (`throwErrnoIfMinus1`);
   * a leg that returns -1 without publishing leaves a STALE cell from
   * an unrelated earlier call, so the IOError type/message is wrong
   * (the w294 Pixel mkdirExists/process shape). The process legs
   * below already publish (see Note [Wait status decoding]); the
   * filesystem legs now publish identically: EINVAL for an empty/
   * traversal/out-of-range refusal, the mapped POSIX code for a real
   * filesystem failure. Success never touches the cell (C semantics).
   */
  private static final int ENOENT = 2;
  private static final int EACCES = 13;
  private static final int EEXIST = 17;
  private static final int ENOTDIR = 20;
  private static final int EISDIR = 21;
  private static final int ENOTEMPTY = enotempty();

  private static int enotempty() {
    return System.getProperty("os.name", "").startsWith("Mac") ? 66 : 39;
  }

  /** Publish {@code errno} and answer the fail-closed sentinel. */
  private static int fail(int errno) {
    DeviceErrno.set(errno);
    return OP_FAILED;
  }

  /** Map a failure to its POSIX errno, publish it, answer {@code -1}. */
  private static int failWith(Throwable failure) {
    return fail(errnoForIo(failure));
  }

  /** POSIX errno for a filesystem failure (mirrors WithFileIoOps). */
  static int errnoForIo(Throwable failure) {
    if (failure instanceof java.nio.file.FileAlreadyExistsException) {
      return EEXIST;
    }
    if (failure instanceof java.nio.file.NoSuchFileException) {
      return ENOENT;
    }
    if (failure instanceof java.nio.file.AccessDeniedException) {
      return EACCES;
    }
    if (failure instanceof java.nio.file.DirectoryNotEmptyException) {
      return ENOTEMPTY;
    }
    if (failure instanceof java.nio.file.NotDirectoryException) {
      return ENOTDIR;
    }
    if (failure instanceof IOException e) {
      String m = e.getMessage();
      if (m != null) {
        if (m.contains("Is a directory")) return EISDIR;
        if (m.contains("Directory not empty")) return ENOTEMPTY;
        if (m.contains("File exists")) return EEXIST;
        if (m.contains("No such file")) return ENOENT;
        if (m.contains("Permission denied")) return EACCES;
        if (m.contains("Not a directory")) return ENOTDIR;
        if (m.contains("error=2")) return ENOENT;
        if (m.contains("error=13")) return EACCES;
      }
    }
    if (failure instanceof SecurityException) {
      return EACCES;
    }
    return DeviceErrno.EIO;
  }

  /**
   * Create a single directory. Returns {@code 0} on success,
   * {@code -1} when the path is empty, traverses, already exists,
   * or cannot be created.
   */
  public static int mkdir(String path) {
    Path p = checkedPath(path);
    if (p == null) {
      return fail(DeviceErrno.EINVAL);
    }
    try {
      Files.createDirectory(p);
      return 0;
    } catch (IOException | RuntimeException e) {
      return failWith(e);
    }
  }

  /**
   * Remove an empty directory. Returns {@code 0} on success,
   * {@code -1} when the path is empty, traverses, missing,
   * non-empty, or not a directory.
   */
  public static int rmdir(String path) {
    Path p = checkedPath(path);
    if (p == null) {
      return fail(DeviceErrno.EINVAL);
    }
    try {
      if (!Files.exists(p, LinkOption.NOFOLLOW_LINKS)) {
        return fail(ENOENT);
      }
      if (!Files.isDirectory(p, LinkOption.NOFOLLOW_LINKS)) {
        return fail(ENOTDIR);
      }
      Files.delete(p);
      return 0;
    } catch (IOException | RuntimeException e) {
      return failWith(e);
    }
  }

  /**
   * Rename {@code from} to {@code to} without overwriting.
   * Returns {@code 0} on success, {@code -1} on any refusal
   * (null/traversal/empty leg, missing source, existing target,
   * or I/O failure).
   */
  public static int renamePath(String from, String to) {
    Path src = checkedPath(from);
    Path dst = checkedPath(to);
    if (src == null || dst == null) {
      return fail(DeviceErrno.EINVAL);
    }
    try {
      Files.move(src, dst);
      return 0;
    } catch (IOException | RuntimeException e) {
      return failWith(e);
    }
  }

  /**
   * Delete a non-directory. Returns {@code 0} on success, {@code -1}
   * when the path is empty, traverses, missing, is a true directory,
   * or cannot be deleted (use {@link #rmdir} for directories, which
   * mirrors POSIX {@code unlink} refusing directories). Every other
   * existing kind is deletable: regular files, FIFOs/sockets, and
   * symlinks (a dangling symlink is deletable; native {@code unlink}
   * removes the link itself, never its target).
   */
  public static int unlinkPath(String path) {
    Path p = checkedPath(path);
    if (p == null) {
      // w274: publish errno like C unlink on the -1 path (EINVAL for
      // empty/traversal), so throwErrnoIfMinus1 in base reads it.
      return fail(DeviceErrno.EINVAL);
    }
    try {
      if (Files.isDirectory(p, LinkOption.NOFOLLOW_LINKS)) {
        return fail(EISDIR);
      }
      if (!Files.exists(p, LinkOption.NOFOLLOW_LINKS)) {
        return fail(ENOENT);
      }
      Files.delete(p);
      return 0;
    } catch (IOException | RuntimeException e) {
      return failWith(e);
    }
  }

  /**
   * POSIX stat fields for {@code path} (the {@code System.Posix.Files
   * #fileStatus} leg Pixel directory tests need: device, inode, mode,
   * link count, owner, group, size, and access/modification times).
   * Follows symlinks like {@code stat(2)}. Returns {@code null} when
   * the path is empty, traverses, missing, or unreadable; only a
   * {@code null} argument refuses with {@link NullPointerException}.
   */
  public static final class FileStatus {
    private final long device;
    private final long inode;
    private final int mode;
    private final int linkCount;
    private final int uid;
    private final int gid;
    private final long size;
    private final long accessedMillis;
    private final long modifiedMillis;
    private final long statusChangedMillis;
    private final boolean directory;
    private final boolean regularFile;
    private final boolean symlink;

    FileStatus(
        long device,
        long inode,
        int mode,
        int linkCount,
        int uid,
        int gid,
        long size,
        long accessedMillis,
        long modifiedMillis,
        long statusChangedMillis,
        boolean directory,
        boolean regularFile,
        boolean symlink) {
      this.device = device;
      this.inode = inode;
      this.mode = mode;
      this.linkCount = linkCount;
      this.uid = uid;
      this.gid = gid;
      this.size = size;
      this.accessedMillis = accessedMillis;
      this.modifiedMillis = modifiedMillis;
      this.statusChangedMillis = statusChangedMillis;
      this.directory = directory;
      this.regularFile = regularFile;
      this.symlink = symlink;
    }

    /** Filesystem id ({@code st_dev}); {@code -1} when unavailable. */
    public long device() {
      return device;
    }

    /** Inode number ({@code st_ino}); {@code -1} when unavailable. */
    public long inode() {
      return inode;
    }

    /** Type + permission bits ({@code st_mode}); {@code 0} when unavailable. */
    public int mode() {
      return mode;
    }

    /** Hard link count ({@code st_nlink}). */
    public int linkCount() {
      return linkCount;
    }

    /** Owner id ({@code st_uid}); {@code -1} when unavailable. */
    public int uid() {
      return uid;
    }

    /** Group id ({@code st_gid}); {@code -1} when unavailable. */
    public int gid() {
      return gid;
    }

    /** Size in bytes ({@code st_size}). */
    public long size() {
      return size;
    }

    /** Last access, epoch millis ({@code st_atime}). */
    public long accessedMillis() {
      return accessedMillis;
    }

    /** Last modification, epoch millis ({@code st_mtime}). */
    public long modifiedMillis() {
      return modifiedMillis;
    }

    /** Last status change, epoch millis ({@code st_ctime}); {@code -1} when unavailable. */
    public long statusChangedMillis() {
      return statusChangedMillis;
    }

    /** True for directories. */
    public boolean isDirectory() {
      return directory;
    }

    /** True for regular files. */
    public boolean isRegularFile() {
      return regularFile;
    }

    /** True when the path itself is a symlink (target type in the rest). */
    public boolean isSymlink() {
      return symlink;
    }
  }

  /*
   * Note [fileStatus real-stat parity]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The NIO "unix" view is NOT used as the primary source even though
   * it matches on the probed fields: its per-platform native
   * dispatchers disagree with the pinned GHC wrappers exactly where
   * the layouts differ -- Darwin st_dev is a signed 32-bit word (the
   * PosixStatFieldsOps signed-32 contract Java sign-extends only by
   * accident of its C cast), st_mode is u16 and st_nlink u16 on
   * Darwin but u32/u64 on Linux x86_64 (u32/u32 swapped on Linux
   * aarch64), and the time fields sit at layout-specific offsets.
   * Reading the kernel struct stat ourselves (fstatat, AT_FDCWD,
   * follow links) with the pinned PosixTermOps layouts makes every
   * field bit-identical to the native GHC read on Darwin and Linux.
   * The NIO unix view remains the fallback where no fstatat binding
   * or pinned layout exists (pure profile, unknown platform).
   * Offsets (sec fields are i64, nsec the following i32):
   *   Darwin64: dev i32@0, mode u16@4, nlink u16@6, ino i64@8,
   *     uid u32@16, gid u32@20, atime@32, mtime@48, ctime@64, size i64@96.
   *   Linux x86_64: dev u64@0, ino u64@8, nlink u64@16, mode u32@24,
   *     uid u32@28, gid u32@32, size i64@48, atime@72, mtime@88, ctime@104.
   *   Linux aarch64: dev u64@0, ino u64@8, mode u32@16, nlink u32@20,
   *     uid u32@24, gid u32@28, size i64@48, atime@72, mtime@88, ctime@104.
   */
  private static final class StatLayout {
    final int size;
    final int devWidth;
    final int modeOff;
    final int modeWidth;
    final int nlinkOff;
    final int nlinkWidth;
    final int inoOff;
    final int uidOff;
    final int gidOff;
    final int sizeOff;
    final int atimeOff;
    final int mtimeOff;
    final int ctimeOff;

    StatLayout(int size, int devWidth, int modeOff, int modeWidth, int nlinkOff,
        int nlinkWidth, int inoOff, int uidOff, int gidOff, int sizeOff,
        int atimeOff, int mtimeOff, int ctimeOff) {
      this.size = size;
      this.devWidth = devWidth;
      this.modeOff = modeOff;
      this.modeWidth = modeWidth;
      this.nlinkOff = nlinkOff;
      this.nlinkWidth = nlinkWidth;
      this.inoOff = inoOff;
      this.uidOff = uidOff;
      this.gidOff = gidOff;
      this.sizeOff = sizeOff;
      this.atimeOff = atimeOff;
      this.mtimeOff = mtimeOff;
      this.ctimeOff = ctimeOff;
    }
  }

  private static StatLayout statLayoutOrNull() {
    String os = System.getProperty("os.name", "");
    String arch = System.getProperty("os.arch", "");
    if (os.startsWith("Mac")) {
      return (arch.equals("aarch64") || arch.equals("arm64")
              || arch.equals("x86_64") || arch.equals("amd64"))
          ? new StatLayout(144, 4, 4, 2, 6, 2, 8, 16, 20, 96, 32, 48, 64)
          : null;
    }
    if (os.startsWith("Linux") && (arch.equals("amd64") || arch.equals("x86_64"))) {
      return new StatLayout(144, 8, 24, 4, 16, 8, 8, 28, 32, 48, 72, 88, 104);
    }
    if (os.startsWith("Linux") && arch.equals("aarch64")) {
      return new StatLayout(128, 8, 16, 4, 20, 4, 8, 24, 28, 48, 72, 88, 104);
    }
    return null;
  }

  /** Lazily-resolved libc {@code fstatat} downcall (FFM, this class only). */
  @SuppressWarnings("restricted")
  private static java.lang.invoke.MethodHandle fstatatHandle() {
    try {
      String os = System.getProperty("os.name", "");
      String arch = System.getProperty("os.arch", "");
      String name =
          os.startsWith("Mac") && (arch.equals("x86_64") || arch.equals("amd64"))
              ? "fstatat$INODE64"
              : "fstatat";
      java.lang.foreign.MemorySegment sym =
          java.lang.foreign.Linker.nativeLinker().defaultLookup().find(name).orElse(null);
      if (sym == null && name.contains("$")) {
        sym = java.lang.foreign.Linker.nativeLinker().defaultLookup().find("fstatat").orElse(null);
      }
      if (sym == null) {
        return null;
      }
      return java.lang.foreign.Linker.nativeLinker().downcallHandle(
          sym,
          java.lang.foreign.FunctionDescriptor.of(
              java.lang.foreign.ValueLayout.JAVA_INT,
              java.lang.foreign.ValueLayout.JAVA_INT,
              java.lang.foreign.ValueLayout.ADDRESS,
              java.lang.foreign.ValueLayout.ADDRESS,
              java.lang.foreign.ValueLayout.JAVA_INT));
    } catch (RuntimeException | LinkageError e) {
      return null;
    }
  }

  private static final java.lang.invoke.MethodHandle FSTATAT = fstatatHandle();
  private static final StatLayout STAT_LAYOUT = statLayoutOrNull();

  private static long statMillis(
      java.lang.foreign.MemorySegment buf, int secOff) {
    long sec = buf.get(java.lang.foreign.ValueLayout.JAVA_LONG, secOff);
    int nsec = buf.get(java.lang.foreign.ValueLayout.JAVA_INT, secOff + 8L);
    return sec * 1000L + nsec / 1_000_000L;
  }

  /**
   * {@link FileStatus} from the kernel {@code struct stat} (following
   * links), or {@code null} when the binding/layout is absent or the
   * stat itself fails (missing path answers {@code null} exactly like
   * the NIO leg). Never throws on a bad path.
   */
  private static FileStatus statFileStatus(Path p, boolean symlink) {
    if (FSTATAT == null || STAT_LAYOUT == null) {
      return null;
    }
    StatLayout l = STAT_LAYOUT;
    try (var arena = java.lang.foreign.Arena.ofConfined()) {
      java.lang.foreign.MemorySegment buf = arena.allocate(l.size, 8L);
      java.lang.foreign.MemorySegment pathSeg =
          arena.allocateFrom(p.toString(), StandardCharsets.UTF_8);
      int rc = (int) FSTATAT.invokeExact(-100, pathSeg, buf, 0);
      if (rc != 0) {
        return null;
      }
      long dev =
          l.devWidth == 4
              ? buf.get(java.lang.foreign.ValueLayout.JAVA_INT, 0L)
              : buf.get(java.lang.foreign.ValueLayout.JAVA_LONG, 0L);
      int mode =
          l.modeWidth == 2
              ? buf.get(java.lang.foreign.ValueLayout.JAVA_SHORT, l.modeOff) & 0xffff
              : buf.get(java.lang.foreign.ValueLayout.JAVA_INT, l.modeOff);
      long nlink =
          l.nlinkWidth == 2
              ? buf.get(java.lang.foreign.ValueLayout.JAVA_SHORT, l.nlinkOff) & 0xffffL
              : l.nlinkWidth == 4
                  ? buf.get(java.lang.foreign.ValueLayout.JAVA_INT, l.nlinkOff) & 0xffff_ffffL
                  : buf.get(java.lang.foreign.ValueLayout.JAVA_LONG, l.nlinkOff);
      int type = mode & 0170000;
      return new FileStatus(
          dev,
          buf.get(java.lang.foreign.ValueLayout.JAVA_LONG, l.inoOff),
          mode,
          (int) nlink,
          buf.get(java.lang.foreign.ValueLayout.JAVA_INT, l.uidOff),
          buf.get(java.lang.foreign.ValueLayout.JAVA_INT, l.gidOff),
          buf.get(java.lang.foreign.ValueLayout.JAVA_LONG, l.sizeOff),
          statMillis(buf, l.atimeOff),
          statMillis(buf, l.mtimeOff),
          statMillis(buf, l.ctimeOff),
          type == 0040000,
          type == 0100000,
          symlink);
    } catch (Throwable e) {
      if (e instanceof InterruptedException) {
        Thread.currentThread().interrupt();
      }
      return null;
    }
  }

  /**
   * Read the {@link FileStatus} of {@code path}, following symlinks.
   * The kernel {@code struct stat} is the primary source (see
   * Note [fileStatus real-stat parity]); where no binding exists the
   * {@code unix} attribute view supplies the same fields, and
   * elsewhere the basic view supplies size/times/type with
   * {@code -1}/{@code 0} sentinels for the missing numeric fields.
   * Never throws on a bad path: every refusal answers {@code null}.
   */
  public static FileStatus fileStatus(String path) {
    Path p = checkedPath(path);
    if (p == null) {
      DeviceErrno.set(DeviceErrno.EINVAL);
      return null;
    }
    boolean symlinkPre = Files.isSymbolicLink(p);
    if (FSTATAT != null && STAT_LAYOUT != null) {
      FileStatus real = statFileStatus(p, symlinkPre);
      if (real != null) {
        return real;
      }
      // A failed real stat on an existing path (e.g. a socket the
      // platform refuses) still gets the NIO reading below; a truly
      // missing path answers null there too.
    }
    try {
      boolean symlink = Files.isSymbolicLink(p);
      try {
        java.util.Map<String, Object> unix = Files.readAttributes(p, "unix:*");
        return new FileStatus(
            longField(unix.get("dev"), -1L),
            longField(unix.get("ino"), -1L),
            (int) longField(unix.get("mode"), 0L),
            (int) longField(unix.get("nlink"), 1L),
            (int) longField(unix.get("uid"), -1L),
            (int) longField(unix.get("gid"), -1L),
            longField(unix.get("size"), -1L),
            timeField(unix.get("lastAccessTime")),
            timeField(unix.get("lastModifiedTime")),
            timeField(unix.get("ctime")),
            boolField(unix.get("isDirectory")),
            boolField(unix.get("isRegularFile")),
            symlink);
      } catch (UnsupportedOperationException | IllegalArgumentException e) {
        java.nio.file.attribute.BasicFileAttributes basic =
            Files.readAttributes(p, java.nio.file.attribute.BasicFileAttributes.class);
        return new FileStatus(
            -1L,
            -1L,
            0,
            1,
            -1,
            -1,
            basic.size(),
            basic.lastAccessTime().toMillis(),
            basic.lastModifiedTime().toMillis(),
            -1L,
            basic.isDirectory(),
            basic.isRegularFile(),
            symlink);
      }
    } catch (IOException | RuntimeException e) {
      DeviceErrno.set(errnoForIo(e));
      return null;
    }
  }

  private static long longField(Object value, long missing) {
    return value instanceof Number n ? n.longValue() : missing;
  }

  private static boolean boolField(Object value) {
    return Boolean.TRUE.equals(value);
  }

  private static long timeField(Object value) {
    if (value instanceof java.nio.file.attribute.FileTime t) {
      return t.toMillis();
    }
    return -1L;
  }

  /**
   * Canonical absolute path, or {@code null} when the path is null,
   * empty, traverses, or does not resolve.
   */
  public static String realpath(String path) {
    Path p = checkedPath(path);
    if (p == null) {
      DeviceErrno.set(DeviceErrno.EINVAL);
      return null;
    }
    try {
      return p.toRealPath().toString();
    } catch (IOException | RuntimeException e) {
      DeviceErrno.set(errnoForIo(e));
      return null;
    }
  }

  /** Lazily-resolved libc {@code getcwd} downcall (FFM, this class only). */
  @SuppressWarnings("restricted")
  private static java.lang.invoke.MethodHandle getcwdHandle() {
    try {
      java.lang.foreign.MemorySegment sym =
          java.lang.foreign.Linker.nativeLinker().defaultLookup().find("getcwd").orElse(null);
      if (sym == null) {
        return null;
      }
      return java.lang.foreign.Linker.nativeLinker().downcallHandle(
          sym,
          java.lang.foreign.FunctionDescriptor.of(
              java.lang.foreign.ValueLayout.ADDRESS,
              java.lang.foreign.ValueLayout.ADDRESS,
              java.lang.foreign.ValueLayout.JAVA_LONG));
    } catch (RuntimeException | LinkageError e) {
      return null;
    }
  }

  private static final java.lang.invoke.MethodHandle GETCWD = getcwdHandle();

  /**
   * Current working directory from the live OS state, or {@code null}
   * if unreadable. The JDK caches its startup directory (neither a
   * {@code user.dir} property rewrite nor a native {@code chdir} is
   * reflected by {@link Paths}), so a native {@code chdir} performed
   * through another RTS leg would leave the property stale; the
   * {@code getcwd(3)} downcall answers the directory the process is
   * actually in, falling back to the {@code user.dir} property only
   * where no native leg exists.
   */
  public static String getcwd() {
    if (GETCWD != null) {
      try (var arena = java.lang.foreign.Arena.ofConfined()) {
        @SuppressWarnings("restricted")
        java.lang.foreign.MemorySegment buf = arena.allocate(4096L);
        @SuppressWarnings("restricted")
        java.lang.foreign.MemorySegment out =
            (java.lang.foreign.MemorySegment) GETCWD.invokeExact(buf, 4096L);
        if (out != null
            && !out.equals(java.lang.foreign.MemorySegment.NULL)
            && !buf.equals(java.lang.foreign.MemorySegment.NULL)) {
          String live = buf.getString(0, StandardCharsets.UTF_8);
          if (!live.isEmpty()) {
            return live;
          }
        }
      } catch (Throwable e) {
        if (e instanceof InterruptedException) {
          Thread.currentThread().interrupt();
        }
      }
    }
    try {
      return System.getProperty("user.dir");
    } catch (RuntimeException e) {
      return null;
    }
  }

  /**
   * Open a deterministic (name-sorted) iteration over a directory.
   * Returns a handle {@code > 0}, or {@code -1} when the path is
   * null, empty, traverses, unreadable, or not a directory.
   */
  public static long opendir(String path) {
    Path p = checkedPath(path);
    if (p == null) {
      DeviceErrno.set(DeviceErrno.EINVAL);
      return INVALID_HANDLE;
    }
    try {
      if (!Files.exists(p, LinkOption.NOFOLLOW_LINKS)) {
        DeviceErrno.set(ENOENT);
        return INVALID_HANDLE;
      }
      if (!Files.isDirectory(p)) {
        DeviceErrno.set(ENOTDIR);
        return INVALID_HANDLE;
      }
      List<String> names = new ArrayList<>();
      try (DirectoryStream<Path> ds = Files.newDirectoryStream(p)) {
        for (Path e : ds) {
          Path leaf = e.getFileName();
          names.add(leaf == null ? e.toString() : leaf.toString());
        }
      }
      Collections.sort(names);
      long fd = NEXT_HANDLE.getAndIncrement();
      DIRS.put(fd, new DirHandle(names));
      return fd;
    } catch (IOException | RuntimeException e) {
      DeviceErrno.set(errnoForIo(e));
      return INVALID_HANDLE;
    }
  }

  /**
   * Next entry name, or {@code null} at end of iteration, after
   * {@link #closedir}, or for an unknown handle (including a
   * process handle).
   */
  public static String readdir(long fd) {
    DirHandle h = DIRS.get(fd);
    if (h == null) {
      return null;
    }
    synchronized (h) {
      if (h.next >= h.names.size()) {
        return null;
      }
      String name = h.names.get(h.next);
      h.next++;
      return name;
    }
  }

  /**
   * Close a directory iteration. Returns {@code 0} on success,
   * {@code -1} for an unknown handle (including a process handle).
   */
  public static int closedir(long fd) {
    if (DIRS.remove(fd) != null) {
      return 0;
    }
    return fail(DeviceErrno.EBADF);
  }

  /**
   * Spawn {@code argv[0]} as a child process with stdio discarded.
   * {@code cwd} is {@code null}/empty for inherit, otherwise it must
   * be a traversal-free existing directory. Returns a handle
   * {@code > 0}, or {@code -1} on refusal.
   *
   * @throws NullPointerException when {@code argv} or any element is null
   */
  private static ProcessBuilder builderOrNull(String[] argv, String cwd) {
    return builderOrNull(argv, cwd, null);
  }

  /*
   * Note [Posix spawn path]
   * ~~~~~~~~~~~~~~~~~~~~~~~~
   * When the libc posix_spawn family is bound, children are spawned
   * with posix_spawnp and reaped by our own waitpid, for three
   * reasons ProcessBuilder cannot satisfy:
   * (1) FD inheritance: ProcessBuilder happens to close parent fds
   *     >2 in the child, but posix_spawn children inherit EVERY
   *     non-CLOEXEC fd (event-manager pipes, open files, capture
   *     pipes) unless closed by file action -- a leaked pipe write
   *     end makes the reader wait forever for EOF (process003/005
   *     hang shape). We enumerate the parent's open fds >=3 at
   *     spawn time, under the fd lifecycle lock, and addclose each
   *     after the stdio dup2/open actions, matching the native
   *     fork+exec child -- except pinned {@code close_fds=False}
   *     spawns, which inherit only recorded non-CLOEXEC guest fds
   *     (see {@code spawnChildCloseFds}) and close everything else. On
   *     Darwin, when {@code addinherit_np} is bound, the spawn instead
   *     sets {@code POSIX_SPAWN_CLOEXEC_DEFAULT} and names only the
   *     eligible recorded guest fds (and inherited standard streams)
   *     with {@code addinherit_np} ({@code spawnChildInheritFds}): the
   *     kernel then excludes every other fd atomically, with no
   *     enumeration snapshot to race a host thread. The enumeration
   *     path above is retained only where that binding is unavailable.
   * (2) Signal dispositions: POSIX preserves SIG_IGN across exec and
   *     the JDK does not reset it in the child, so a SIGHUP ignored
   *     by the RTS leaks into the child (process009 "[bad stdout]"
   *     child must die of SIGHUP). POSIX_SPAWN_SETSIGDEF with every
   *     signal 1..64 plus an empty SETSIGMASK resets the child to
   *     the native-GHC default-disposition, empty-mask shape.
   * (3) Exit decoding: the JDK reaper thread reaps the child before
   *     any caller waitpid can run (ECHILD race, probed), and
   *     exitValue() merges exit(128+n) with death by signal n. Our
   *     own waitpid reads the raw status word and
   *     PosixPidOps.decodeWaitStatus separates exit 143 from
   *     SIGTERM death exactly.
   * Where the family is unbound (pure profile, no native access),
   * the legacy ProcessBuilder legs below remain the fallback with
   * the documented band-merge limitation of normalizeExitCode.
   */
  private static final class SpawnSpec {
    final String[] argv;
    final Path cwdDir;
    final Map<String, String> env;

    SpawnSpec(String[] argv, Path cwdDir, Map<String, String> env) {
      this.argv = argv;
      this.cwdDir = cwdDir;
      this.env = env;
    }
  }

  /*
   * Note [Process env and cwd edges]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A null env inherits the guest environment, including setenv and
   * unsetenv. Materialize it explicitly. Passing a null envp to
   * posix_spawnp on Linux can give the child an empty environment.
   * A non-null env REPLACES it (the System.Process CreateProcess
   * `env = Just [...]` shape), validated whole before any spawn so a
   * malformed entry (null/empty key, '=' or NUL in a key, null or NUL
   * in a value) refuses closed with no partial child. A relative cwd
   * resolves against the LIVE getcwd() (see getcwd), never the JDK's
   * cached startup directory, so a child validated here is the child
   * that runs there even after a native chdir.
   */
  private static SpawnSpec validateSpawn(
      String[] argv, String cwd, Map<String, String> env) {
    Objects.requireNonNull(argv, "argv");
    for (String a : argv) {
      Objects.requireNonNull(a, "argv element");
      if (a.indexOf('\0') >= 0) {
        DeviceErrno.set(DeviceErrno.EINVAL);
        return null;
      }
    }
    if (argv.length == 0 || argv[0].isEmpty()) {
      DeviceErrno.set(DeviceErrno.EINVAL);
      return null;
    }
    if (env != null) {
      for (Map.Entry<String, String> e : env.entrySet()) {
        String k = e.getKey();
        String v = e.getValue();
        if (k == null || k.isEmpty() || k.indexOf('=') >= 0 || k.indexOf('\0') >= 0
            || v == null || v.indexOf('\0') >= 0) {
          DeviceErrno.set(DeviceErrno.EINVAL);
          return null;
        }
      }
    }
    Path dir = null;
    if (cwd != null && !cwd.isEmpty()) {
      dir = checkedPath(cwd);
      if (dir == null) {
        DeviceErrno.set(DeviceErrno.EINVAL);
        return null;
      }
      if (!dir.isAbsolute()) {
        String live = getcwd();
        if (live != null) {
          dir = Paths.get(live).resolve(dir).normalize();
        }
      }
      if (!Files.isDirectory(dir)) {
        DeviceErrno.set(Files.exists(dir, LinkOption.NOFOLLOW_LINKS) ? ENOTDIR : ENOENT);
        return null;
      }
    }
    return new SpawnSpec(argv.clone(), dir, env == null ? EnvOps.snapshotForChild() : env);
  }

  private static ProcessBuilder builderOrNull(
      String[] argv, String cwd, Map<String, String> env) {
    SpawnSpec spec = validateSpawn(argv, cwd, env);
    if (spec == null) {
      return null;
    }
    ProcessBuilder pb = new ProcessBuilder(spec.argv);
    pb.environment().clear();
    pb.environment().putAll(spec.env);
    if (spec.cwdDir != null) {
      pb.directory(spec.cwdDir.toFile());
    }
    return pb;
  }

  private static long startHandle(ProcessBuilder pb) {
    // w277-s3c: drain coalesced stdout before fork/exec, so a child that
    // inherits fd 1 cannot overtake parent bytes still in the RTS buffer.
    DeviceWrite.flushStdout();
    try {
      Process proc = pb.start();
      long handle = NEXT_HANDLE.getAndIncrement();
      PROCS.put(handle, new Child(proc.pid(), proc, null));
      registerPid(proc.pid(), handle);
      return handle;
    } catch (IOException | RuntimeException e) {
      DeviceErrno.set(errnoForIo(e));
      return INVALID_HANDLE;
    }
  }

  // ---- posix_spawn path (see Note [Posix spawn path]) ----

  /** stdio fd sentinel: open {@code /dev/null} onto the target stream. */
  private static final int STDIO_DEVNULL = -2;

  /** stdio fd sentinel: close the target stream in the child. */
  static final int STDIO_CLOSE = -3;

  /*
   * POSIX_SPAWN_* flag bits: SETSIGDEF/SETSIGMASK/SETPGROUP agree on
   * Darwin (sys/spawn.h) and glibc (posix/spawn.h): 0x04/0x08/0x02
   * (an earlier 1/2 Linux pin was wrong: on glibc 1/2 are
   * RESETIDS/SETPGROUP, silently leaving ignored dispositions in
   * the child and unexpectedly grouping it). SETSID differs:
   * Darwin 0x0400, glibc/musl 0x80.
   */
  private static final boolean SPAWN_IS_DARWIN =
      System.getProperty("os.name", "").startsWith("Mac");
  private static final int SPAWN_SETSIGDEF = 4;
  private static final int SPAWN_SETSIGMASK = 8;
  private static final int SPAWN_SETPGROUP = 2;
  private static final int SPAWN_SETSID = SPAWN_IS_DARWIN ? 0x0400 : 0x80;
  // Darwin-only (sys/spawn.h): with this bit set only fds named by
  // file actions survive into the child; addinherit_np names a
  // pre-existing fd to keep. No glibc equivalent exists, so the bit
  // is never set off Darwin (the enumeration path below stays there).
  private static final int SPAWN_CLOEXEC_DEFAULT = SPAWN_IS_DARWIN ? 0x4000 : 0;

  private static final class PosixSpawn {
    java.lang.invoke.MethodHandle spawnp;
    java.lang.invoke.MethodHandle attrInit;
    java.lang.invoke.MethodHandle attrDestroy;
    java.lang.invoke.MethodHandle attrSetflags;
    java.lang.invoke.MethodHandle attrSetSigdefault;
    java.lang.invoke.MethodHandle attrSetSigmask;
    java.lang.invoke.MethodHandle attrSetPgroup;
    java.lang.invoke.MethodHandle actionsInit;
    java.lang.invoke.MethodHandle actionsDestroy;
    java.lang.invoke.MethodHandle addDup2;
    java.lang.invoke.MethodHandle addClose;
    java.lang.invoke.MethodHandle addInherit;
    java.lang.invoke.MethodHandle addOpen;
    java.lang.invoke.MethodHandle addChdir;
    java.lang.invoke.MethodHandle sigemptyset;
    java.lang.invoke.MethodHandle sigaddset;
    java.lang.invoke.MethodHandle fcntlGetfd;
    java.lang.invoke.MethodHandle sysconf;
  }

  @SuppressWarnings("restricted")
  private static java.lang.invoke.MethodHandle spawnHandle(
      String name, java.lang.foreign.FunctionDescriptor desc) {
    try {
      var sym = java.lang.foreign.Linker.nativeLinker().defaultLookup().find(name).orElse(null);
      if (sym == null) {
        return null;
      }
      return java.lang.foreign.Linker.nativeLinker().downcallHandle(sym, desc);
    } catch (RuntimeException | LinkageError e) {
      return null;
    }
  }

  private static PosixSpawn posixSpawnOrNull() {
    var fdAddr = java.lang.foreign.FunctionDescriptor.of(
        java.lang.foreign.ValueLayout.JAVA_INT, java.lang.foreign.ValueLayout.ADDRESS);
    var fdAddrAddr = java.lang.foreign.FunctionDescriptor.of(
        java.lang.foreign.ValueLayout.JAVA_INT,
        java.lang.foreign.ValueLayout.ADDRESS, java.lang.foreign.ValueLayout.ADDRESS);
    PosixSpawn p = new PosixSpawn();
    p.spawnp = spawnHandle("posix_spawnp", java.lang.foreign.FunctionDescriptor.of(
        java.lang.foreign.ValueLayout.JAVA_INT,
        java.lang.foreign.ValueLayout.ADDRESS, java.lang.foreign.ValueLayout.ADDRESS,
        java.lang.foreign.ValueLayout.ADDRESS, java.lang.foreign.ValueLayout.ADDRESS,
        java.lang.foreign.ValueLayout.ADDRESS, java.lang.foreign.ValueLayout.ADDRESS));
    p.attrInit = spawnHandle("posix_spawnattr_init", fdAddr);
    p.attrDestroy = spawnHandle("posix_spawnattr_destroy", fdAddr);
    p.attrSetflags = spawnHandle("posix_spawnattr_setflags",
        java.lang.foreign.FunctionDescriptor.of(
            java.lang.foreign.ValueLayout.JAVA_INT, java.lang.foreign.ValueLayout.ADDRESS,
            java.lang.foreign.ValueLayout.JAVA_SHORT));
    p.attrSetSigdefault = spawnHandle("posix_spawnattr_setsigdefault", fdAddrAddr);
    p.attrSetSigmask = spawnHandle("posix_spawnattr_setsigmask", fdAddrAddr);
    p.attrSetPgroup = spawnHandle("posix_spawnattr_setpgroup",
        java.lang.foreign.FunctionDescriptor.of(
            java.lang.foreign.ValueLayout.JAVA_INT, java.lang.foreign.ValueLayout.ADDRESS,
            java.lang.foreign.ValueLayout.JAVA_INT));
    p.actionsInit = spawnHandle("posix_spawn_file_actions_init", fdAddr);
    p.actionsDestroy = spawnHandle("posix_spawn_file_actions_destroy", fdAddr);
    p.addDup2 = spawnHandle("posix_spawn_file_actions_adddup2",
        java.lang.foreign.FunctionDescriptor.of(
            java.lang.foreign.ValueLayout.JAVA_INT, java.lang.foreign.ValueLayout.ADDRESS,
            java.lang.foreign.ValueLayout.JAVA_INT, java.lang.foreign.ValueLayout.JAVA_INT));
    p.addClose = spawnHandle("posix_spawn_file_actions_addclose",
        java.lang.foreign.FunctionDescriptor.of(
            java.lang.foreign.ValueLayout.JAVA_INT, java.lang.foreign.ValueLayout.ADDRESS,
            java.lang.foreign.ValueLayout.JAVA_INT));
    // Darwin np extension (spawn.h, macOS 10.7+); null where absent.
    p.addInherit = spawnHandle("posix_spawn_file_actions_addinherit_np",
        java.lang.foreign.FunctionDescriptor.of(
            java.lang.foreign.ValueLayout.JAVA_INT, java.lang.foreign.ValueLayout.ADDRESS,
            java.lang.foreign.ValueLayout.JAVA_INT));
    p.addOpen = spawnHandle("posix_spawn_file_actions_addopen",
        java.lang.foreign.FunctionDescriptor.of(
            java.lang.foreign.ValueLayout.JAVA_INT, java.lang.foreign.ValueLayout.ADDRESS,
            java.lang.foreign.ValueLayout.JAVA_INT, java.lang.foreign.ValueLayout.ADDRESS,
            java.lang.foreign.ValueLayout.JAVA_INT, java.lang.foreign.ValueLayout.JAVA_INT));
    p.addChdir = spawnHandle("posix_spawn_file_actions_addchdir_np", fdAddrAddr);
    p.sigemptyset = spawnHandle("sigemptyset", fdAddr);
    p.sigaddset = spawnHandle("sigaddset",
        java.lang.foreign.FunctionDescriptor.of(
            java.lang.foreign.ValueLayout.JAVA_INT, java.lang.foreign.ValueLayout.ADDRESS,
            java.lang.foreign.ValueLayout.JAVA_INT));
    p.fcntlGetfd = spawnHandle("fcntl",
        java.lang.foreign.FunctionDescriptor.of(
            java.lang.foreign.ValueLayout.JAVA_INT, java.lang.foreign.ValueLayout.JAVA_INT,
            java.lang.foreign.ValueLayout.JAVA_INT, java.lang.foreign.ValueLayout.JAVA_INT));
    p.sysconf = spawnHandle("sysconf",
        java.lang.foreign.FunctionDescriptor.of(
            java.lang.foreign.ValueLayout.JAVA_LONG, java.lang.foreign.ValueLayout.JAVA_INT));
    boolean core =
        p.spawnp != null && p.attrInit != null && p.attrDestroy != null && p.attrSetflags != null
            && p.attrSetSigdefault != null && p.attrSetSigmask != null && p.actionsInit != null
            && p.actionsDestroy != null && p.addDup2 != null && p.addClose != null
            && p.addOpen != null && p.sigemptyset != null && p.sigaddset != null
            && p.fcntlGetfd != null;
    return core ? p : null;
  }

  private static final PosixSpawn POSIX_SPAWN = posixSpawnOrNull();

  /**
   * F_GETFD flags word for {@code fd}; -1 only when fcntl itself
   * answers -1 (EBADF: genuinely closed). A linkage/interrupt
   * failure of the downcall throws instead: mapping it to -1
   * ("closed") would silently empty the child close set and
   * inherit every fd, whereas the spawn caller fails closed.
   */
  private static int fdFlags(PosixSpawn p, int fd) {
    try {
      return (int) p.fcntlGetfd.invokeExact(fd, 1, 0);
    } catch (Throwable e) {
      if (e instanceof InterruptedException) {
        Thread.currentThread().interrupt();
      }
      throw new IllegalStateException("F_GETFD downcall failed for fd " + fd, e);
    }
  }

  private static boolean fdOpen(PosixSpawn p, int fd) {
    return fdFlags(p, fd) >= 0;
  }

  /**
   * Whether {@code e} is, or wraps as its cause, an
   * {@link InterruptedException} from an FFI downcall. {@link #fdFlags}
   * rethrows its downcall failure as {@link IllegalStateException}
   * (fail closed: never as {@code -1} "closed"), so the spawn caller
   * must unwrap the cause to publish {@code EINTR} rather than the
   * generic {@code EIO} it publishes for other setup failures.
   * Direct (unwrapped) interrupts from other downcalls in the same
   * try block keep their existing {@code EINTR} mapping.
   */
  static boolean spawnInterrupted(Throwable e) {
    // fdFlags adds precisely one wrapper. Arbitrary cause graphs can
    // contain cycles and do not describe this operation's interrupt.
    return e instanceof InterruptedException
        || (e instanceof IllegalStateException && e.getCause() instanceof InterruptedException);
  }

  /**
   * Open fds {@code >= 3} in this process, for child close actions.
   * Enumerates the kernel fd directory ({@code /proc/self/fd} on
   * Linux, {@code /dev/fd} on Darwin) when available: entry names are
   * collected and the listing stream is closed FIRST, then each
   * candidate is re-verified with F_GETFD. Verifying while the stream
   * was open recorded the stream's own transient directory fd, which
   * was closed again by spawn time; its addclose then failed the whole
   * posix_spawn with EBADF (the universal process001/007/010 failure).
   * Only when no fd directory exists does this fall back to a scan
   * bounded by {@code sysconf(_SC_OPEN_MAX)} capped at 65536 (fds
   * above the cap are the caller's CLOEXEC responsibility, as with
   * any fork-based spawn under a huge RLIMIT_NOFILE).
   * Caller holds {@code PosixFdTable.lifecycleLock}, so guest fds
   * cannot close/reuse between verification and posix_spawn.
   */
  private static List<Integer> openFdsAtLeast3(PosixSpawn p) {
    List<Integer> out = new ArrayList<>();
    for (String dir : new String[] {"/proc/self/fd", "/dev/fd"}) {
      Path fdDir = Path.of(dir);
      if (!Files.isDirectory(fdDir)) {
        continue;
      }
      List<Integer> candidates = new ArrayList<>();
      try (java.util.stream.Stream<Path> s = Files.list(fdDir)) {
        for (Path e : (Iterable<Path>) s::iterator) {
          try {
            int fd = Integer.parseInt(e.getFileName().toString());
            if (fd >= 3) {
              candidates.add(fd);
            }
          } catch (NumberFormatException ignored) {
            // Non-numeric fd-directory entry; not an fd.
          }
        }
      } catch (IOException | RuntimeException e) {
        candidates.clear();
      }
      // Listing stream is closed here; its transient fd now fails
      // F_GETFD unless the number was genuinely reused, in which case
      // closing the reused host fd in the child is correct anyway.
      for (int fd : candidates) {
        if (fdOpen(p, fd)) {
          out.add(fd);
        }
      }
      if (!out.isEmpty()) {
        return out;
      }
    }
    long cap = 1024L;
    int scOpenMax = PosixLibcLookup.scOpenMaxFor(System.getProperty("os.name", ""));
    if (p.sysconf != null && scOpenMax >= 0) {
      try {
        long v = (long) p.sysconf.invokeExact(scOpenMax);
        if (v > 0) {
          cap = Math.min(v, 65536L);
        }
      } catch (Throwable e) {
        if (e instanceof InterruptedException) {
          Thread.currentThread().interrupt();
        }
      }
    }
    for (int fd = 3; fd < cap; fd++) {
      if (fdOpen(p, fd)) {
        out.add(fd);
      }
    }
    return out;
  }

  /**
   * The child addclose set for one spawn, computed under
   * {@code PosixFdTable.lifecycleLock} from candidates already
   * F_GETFD-verified under the same lock. {@code closeFds} (pinned
   * {@code RUN_PROCESS_IN_CLOSE_FDS} 0x1) closes every enumerated fd
   * {@code >= 3}. Otherwise (pinned default {@code close_fds=False})
   * an fd is inherited at its own number only when it is eligible:
   * a recorded guest fd ({@code recordedOpen}, from
   * {@code PosixFdTable} under the lock) with {@code FD_CLOEXEC}
   * clear in its F_GETFD word and not an internal spawn-mechanics
   * fd ({@code internalFds}: BOTH ends of every pipe the spawn leg
   * itself created for this spawn, plus its private /dev/null fd).
   * Every other enumerated fd is closed in the child: host-only JDK
   * descriptors, unrecorded {@code kqueue} cells, CLOEXEC guest
   * fds, and internal pipes -- including a parent end that
   * {@code PosixFdTable} mirrors as recorded-open (the legacy
   * {@code MallocOps} leg creates its pipes with plain {@code pipe}
   * flags 0, so both ends are recorded non-CLOEXEC; inheriting the
   * stdin parent write end would make the child hang on itself,
   * never seeing EOF).
   *
   * <p>Stdio dup sources get NO unconditional exemption: a source
   * is retained at its own number only when eligible by the same
   * rule (stock dup2-only fork semantics for a genuine guest fd).
   * An ineligible source (host-only, internal pipe, CLOEXEC) is
   * addclosed here; the caller adds every addclose action after
   * the adddup2 actions, so the dup2 copy onto the standard stream
   * has already landed and only the raw {@code >= 3} alias is
   * dropped -- a retained raw pipe end is exactly the leaked
   * write-end shape that blocks EOF for the reader. An fd whose verify
   * word is negative (closed at verification) is never addclosed
   * in either mode: addclose on a closed fd is the EBADF spawn
   * failure this computation exists to avoid. An enumerated fd with
   * NO verify entry is unverifiable rather than closed, so it is
   * addclosed (fail closed: never inherit on missing evidence).
   */
  static List<Integer> spawnChildCloseFds(List<Integer> enumerated,
                                          Set<Integer> recordedOpen,
                                          Map<Integer, Integer> fdFlags,
                                          Set<Integer> internalFds,
                                          boolean closeFds) {
    List<Integer> out = new ArrayList<>();
    java.util.Set<Integer> seen = new java.util.LinkedHashSet<>();
    int cloexec = (int) PosixFdOps.fdCloexec();
    for (int fd : enumerated) {
      if (fd < 3 || !seen.add(fd)) {
        continue;
      }
      Integer flagsBoxed = fdFlags.get(fd);
      if (flagsBoxed == null) {
        // No F_GETFD evidence for an enumerated fd: unverifiable,
        // not closed at verification, so fail closed and addclose.
        out.add(fd);
        continue;
      }
      int flags = flagsBoxed;
      if (flags < 0) {
        continue;
      }
      if (closeFds) {
        out.add(fd);
        continue;
      }
      boolean eligible = recordedOpen.contains(fd)
          && (flags & cloexec) == 0
          && !internalFds.contains(fd);
      if (!eligible) {
        out.add(fd);
      }
    }
    return out;
  }

  /**
   * The {@code addinherit_np} set for the Darwin
   * {@code POSIX_SPAWN_CLOEXEC_DEFAULT} path, computed under
   * {@code PosixFdTable.lifecycleLock} from recorded guest fds
   * already F_GETFD-verified under the same lock. With
   * CLOEXEC_DEFAULT set the kernel closes every pre-existing fd
   * except those named by a file action, atomically at spawn: no
   * kernel-fd enumeration, so a host-only JDK fd can neither leak
   * (opened after a snapshot) nor EBADF the spawn (closed after
   * verification). An fd is inherited only when eligible by the
   * exact {@link #spawnChildCloseFds} rule -- recorded-open,
   * {@code FD_CLOEXEC} clear, not an effective internal fd -- and
   * only under {@code close_fds=False}. Stdio streams to be
   * inherited ({@code stdio[t] == -1}) are named explicitly too:
   * CLOEXEC_DEFAULT would otherwise close even 0/1/2. Explicit
   * stdio dup2/open actions are added by the caller before these;
   * an ineligible source is simply not named here, so its dup2
   * copy lands and its raw {@code >=3} alias default-closes. A
   * recorded fd with no F_GETFD entry, or a negative word, is not
   * inherited (unverifiable/closed: fail closed by omission).
   * The same rule governs an inherited stdio target: it is named
   * only with a verified-open F_GETFD word for that target in
   * {@code fdFlags}. Naming a closed stdio fd in addinherit_np
   * fails the whole spawn, whereas omitting it lets
   * CLOEXEC_DEFAULT close it in the child -- exactly the outcome
   * the pre-CLOEXEC_DEFAULT path produced by inheriting a closed
   * parent stream unchanged (Linux adds no action for {@code -1}
   * streams). Unverifiable (no entry) likewise omits: never name
   * an fd on missing evidence.
   */
  static List<Integer> spawnChildInheritFds(Set<Integer> recordedOpen,
                                            Map<Integer, Integer> fdFlags,
                                            Set<Integer> internalFds,
                                            boolean closeFds,
                                            int[] stdio) {
    java.util.Set<Integer> out = new java.util.LinkedHashSet<>();
    if (stdio != null) {
      for (int target = 0; target < 3 && target < stdio.length; target++) {
        if (stdio[target] == -1) {
          Integer stdioFlags = fdFlags == null
              ? null : fdFlags.get(Integer.valueOf(target));
          if (stdioFlags != null && stdioFlags.intValue() >= 0) {
            out.add(Integer.valueOf(target));
          }
        }
      }
    }
    if (!closeFds) {
      int cloexec = (int) PosixFdOps.fdCloexec();
      List<Integer> recorded = new ArrayList<>(recordedOpen);
      java.util.Collections.sort(recorded);
      for (int fd : recorded) {
        if (fd < 3 || internalFds.contains(Integer.valueOf(fd))) {
          continue;
        }
        Integer flagsBoxed = fdFlags.get(Integer.valueOf(fd));
        if (flagsBoxed == null || flagsBoxed.intValue() < 0
            || (flagsBoxed.intValue() & cloexec) != 0) {
          continue;
        }
        out.add(Integer.valueOf(fd));
      }
    }
    return new ArrayList<>(out);
  }

  /**
   * Whether a stdio dup source already sits at its target number on
   * the Darwin {@code POSIX_SPAWN_CLOEXEC_DEFAULT} path. A self-dup2
   * ({@code dup2(fd, fd)}) is a no-op that does not clear
   * {@code FD_CLOEXEC}, so an {@code O_CLOEXEC} source -- the stdin
   * pipe read end reusing fd 0 after the parent closed its stdin, the
   * process003 shape -- would still be closed at exec and the child
   * would start with a bad standard stream. Naming that fd with
   * {@code addinherit_np} instead retains it in the child (the same
   * lever inherited stdio targets use), so the stream survives.
   * Every other shape keeps the plain dup2 action: a distinct source
   * dup2 clears CLOEXEC on its target, and off the CLOEXEC_DEFAULT
   * path the previous self-dup2 behavior is preserved unchanged.
   */
  static boolean spawnStdioSelfInherit(int src, int target, boolean cloexecDefault) {
    return cloexecDefault && src == target;
  }

  /**
   * Internal spawn-mechanics fds whose captured incarnation still
   * matches the live registry. A bare fd number captured before
   * the lifecycle lock can be closed and reused in the gap; the
   * replacement description is then a guest/host fd governed by
   * the ordinary eligibility rules, not by the stale internal
   * claim. Dropping (never adding) a stale claim fails closed:
   * on the CLOEXEC_DEFAULT path a reused host fd default-closes
   * and a reused guest fd is inherited only if itself eligible.
   */
  static Set<Integer> effectiveInternalFds(Map<Integer, Long> captured,
                                           Map<Integer, Long> live) {
    java.util.Set<Integer> out = new java.util.HashSet<>();
    for (Map.Entry<Integer, Long> e : captured.entrySet()) {
      Long now = live.get(e.getKey());
      if (now != null && now.equals(e.getValue())) {
        out.add(e.getKey());
      }
    }
    return out;
  }

  /** Live incarnations for {@code fds}; caller holds the lifecycle lock. */
  private static Map<Integer, Long> liveIncarnationsOf(Set<Integer> fds) {
    Map<Integer, Long> live = new HashMap<>();
    for (Integer fd : fds) {
      live.put(fd, Long.valueOf(PosixFdTable.incarnationOf(fd.intValue())));
    }
    return live;
  }

  /** Snapshot incarnations for a bare internal-fd set (legacy overloads). */
  private static Map<Integer, Long> capturedIncarnations(Set<Integer> fds) {
    return liveIncarnationsOf(fds);
  }

  private static java.lang.foreign.MemorySegment stringArray(
      java.lang.foreign.Arena arena, String[] items) {
    java.lang.foreign.MemorySegment arr =
        arena.allocate((long) (items.length + 1) * 8L, 8L);
    for (int i = 0; i < items.length; i++) {
      java.lang.foreign.MemorySegment s =
          arena.allocateFrom(items[i], StandardCharsets.UTF_8);
      arr.set(java.lang.foreign.ValueLayout.ADDRESS, (long) i * 8L, s);
    }
    arr.set(java.lang.foreign.ValueLayout.ADDRESS, (long) items.length * 8L,
        java.lang.foreign.MemorySegment.NULL);
    return arr;
  }

  /**
   * Spawn via posix_spawnp. {@code stdio} holds one entry per stream
   * (0,1,2): {@code >=0} dup2 source, {@code -1} inherit,
   * {@link #STDIO_DEVNULL} open /dev/null, {@link #STDIO_CLOSE} close
   * the stream (added after every dup2/open action, so a dup2 whose
   * source is a stream being closed still lands first). {@code newGroup}
   * sets POSIX_SPAWN_SETPGROUP with pgroup 0 (the child's own pid);
   * {@code newSession} sets POSIX_SPAWN_SETSID. Returns a handle or
   * {@link #INVALID_HANDLE} fail-closed (bad redirect fd, spawn
   * error, unavailable chdir action); never throws except the null
   * argv contract already enforced by {@link #validateSpawn}.
   */
  private static long spawnPosix(SpawnSpec spec, int[] stdio) {
    return spawnPosix(spec, stdio, false, false, true, Set.of());
  }

  private static long spawnPosix(SpawnSpec spec, int[] stdio,
                                 boolean newGroup, boolean newSession) {
    return spawnPosix(spec, stdio, newGroup, newSession, true, Set.of());
  }

  private static long spawnPosix(SpawnSpec spec, int[] stdio,
                                 boolean newGroup, boolean newSession,
                                 boolean closeFds) {
    return spawnPosix(spec, stdio, newGroup, newSession, closeFds, Set.of());
  }

  /**
   * As above with the spawn leg's internal fd set (both ends of its
   * own pipes and its private /dev/null fd; see
   * {@code spawnChildCloseFds}): never inherited by the child under
   * {@code close_fds=False}, even when {@code PosixFdTable} mirrors
   * them as recorded-open guest fds.
   */
  private static long spawnPosix(SpawnSpec spec, int[] stdio,
                                 boolean newGroup, boolean newSession,
                                 boolean closeFds, Set<Integer> internalFds) {
    return spawnPosix(spec, stdio, newGroup, newSession, closeFds,
        capturedIncarnations(internalFds));
  }

  private static long spawnPosix(SpawnSpec spec, int[] stdio,
                                 boolean newGroup, boolean newSession,
                                 boolean closeFds,
                                 Map<Integer, Long> internalIncarnations) {
    DeviceWrite.flushStdout();
    // Hold the fd lifecycle lock across enumeration, eligibility,
    // addclose construction, and posix_spawnp itself: PosixFdOps
    // close/dup/open/pipe hold the same lock across syscall+commit,
    // so a recorded guest fd cannot close or be reused under the
    // snapshot, and a just-closed number cannot be addclosed stale.
    // Host-only fds opened by plain JDK threads do not take this
    // lock; enumeration therefore runs as late as the action list
    // allows (immediately before spawnp in spawnPosixLocked) to
    // shrink -- not eliminate -- the window in which such an fd
    // could open after the snapshot. See the residual-limit note
    // there.
    synchronized (PosixFdTable.lifecycleLock()) {
      return spawnPosixLocked(
          spec, stdio, newGroup, newSession, closeFds, internalIncarnations);
    }
  }

  private static long spawnPosixLocked(SpawnSpec spec, int[] stdio,
                                 boolean newGroup, boolean newSession,
                                 boolean closeFds,
                                 Map<Integer, Long> internalIncarnations) {
    PosixSpawn p = POSIX_SPAWN;
    // Darwin CLOEXEC_DEFAULT path bound only when addinherit_np
    // resolved; elsewhere the enumeration fallback below is retained.
    boolean cloexecDefault = SPAWN_IS_DARWIN && p.addInherit != null;
    java.lang.foreign.Arena arena = java.lang.foreign.Arena.ofShared();
    java.lang.foreign.MemorySegment attr = null;
    java.lang.foreign.MemorySegment actions = null;
    boolean attrLive = false;
    boolean actionsLive = false;
    try {
      attr = arena.allocate(1024L, 8L);
      actions = arena.allocate(1024L, 8L);
      java.lang.foreign.MemorySegment pidSlot = arena.allocate(4L, 8L);
      java.lang.foreign.MemorySegment defSet = arena.allocate(128L, 8L);
      java.lang.foreign.MemorySegment maskSet = arena.allocate(128L, 8L);
      if ((int) p.attrInit.invokeExact(attr) != 0) {
        throw new IllegalStateException("posix_spawnattr_init");
      }
      attrLive = true;
      if ((int) p.actionsInit.invokeExact(actions) != 0) {
        throw new IllegalStateException("posix_spawn_file_actions_init");
      }
      actionsLive = true;
      if (spec.cwdDir != null) {
        java.lang.foreign.MemorySegment cwdSeg =
            arena.allocateFrom(spec.cwdDir.toString(), StandardCharsets.UTF_8);
        if ((int) p.addChdir.invokeExact(actions, cwdSeg) != 0) {
          throw new IllegalStateException("addchdir_np");
        }
      }
      java.lang.foreign.MemorySegment devNull =
          arena.allocateFrom("/dev/null", StandardCharsets.UTF_8);
      for (int target = 0; target < 3; target++) {
        int src = stdio[target];
        if (src >= 0) {
          if (spawnStdioSelfInherit(src, target, cloexecDefault)) {
            // Self-dup2 would not clear FD_CLOEXEC (see
            // spawnStdioSelfInherit); retain the fd at its own
            // number with addinherit_np so it survives exec.
            if ((int) p.addInherit.invokeExact(actions, src) != 0) {
              throw new IllegalStateException("addinherit_np self-dup2");
            }
          } else if ((int) p.addDup2.invokeExact(actions, src, target) != 0) {
            throw new IllegalStateException("adddup2");
          }
        } else if (src == STDIO_DEVNULL) {
          int oflag = target == 0 ? 0 : 1;
          if ((int) p.addOpen.invokeExact(actions, target, devNull, oflag, 0) != 0) {
            throw new IllegalStateException("addopen /dev/null");
          }
        }
      }
      for (int target = 0; target < 3; target++) {
        if (stdio[target] == STDIO_CLOSE
            && (int) p.addClose.invokeExact(actions, target) != 0) {
          throw new IllegalStateException("addclose stdio");
        }
      }
      int setRc = (int) p.sigemptyset.invokeExact(defSet);
      int addFails = 0;
      if (setRc == 0) {
        for (int signo = 1; signo <= 64; signo++) {
          if ((int) p.sigaddset.invokeExact(defSet, signo) != 0) {
            addFails++;
          }
        }
      }
      int maskRc = (int) p.sigemptyset.invokeExact(maskSet);
      int defRc = (int) p.attrSetSigdefault.invokeExact(attr, defSet);
      int maskSetRc = (int) p.attrSetSigmask.invokeExact(attr, maskSet);
      int spawnFlags = SPAWN_SETSIGDEF | SPAWN_SETSIGMASK
          | (cloexecDefault ? SPAWN_CLOEXEC_DEFAULT : 0);
      int pgroupRc = 0;
      if (newGroup) {
        pgroupRc = (int) p.attrSetPgroup.invokeExact(attr, 0);
        spawnFlags |= SPAWN_SETPGROUP;
      }
      if (newSession) {
        spawnFlags |= SPAWN_SETSID;
      }
      int flagsRc = (int) p.attrSetflags.invokeExact(attr, (short) spawnFlags);
      if (System.getProperty("ghcjvm.rts.spawnDebug") != null) {
        System.err.println("sigsetup setRc=" + setRc + " addFails=" + addFails
            + " maskRc=" + maskRc + " defRc=" + defRc + " maskSetRc=" + maskSetRc
            + " flagsRc=" + flagsRc + " defSetWord="
            + defSet.get(java.lang.foreign.ValueLayout.JAVA_INT, 0L));
      }
      if (setRc != 0 || maskRc != 0 || defRc != 0 || maskSetRc != 0 || flagsRc != 0
          || pgroupRc != 0) {
        throw new IllegalStateException("spawnattr sig setup");
      }
      java.lang.foreign.MemorySegment argvSeg = stringArray(arena, spec.argv);
      String[] pairs = new String[spec.env.size()];
      int i = 0;
      for (Map.Entry<String, String> e : spec.env.entrySet()) {
        pairs[i++] = e.getKey() + "=" + e.getValue();
      }
      java.lang.foreign.MemorySegment envSeg = stringArray(arena, pairs);
      // posix_spawnp searches PATH for this file argument (argv[0] is
      // what the new program sees); a slash-less "/dev/null" here
      // would try to exec /dev/null and fail EACCES.
      java.lang.foreign.MemorySegment fileSeg =
          arena.allocateFrom(spec.argv[0], StandardCharsets.UTF_8);
      // Internal claims revalidated against the live registry
      // under the lock held since spawnPosix entry: a stale bare
      // number (closed+reused in the gap since capture) drops out
      // of the effective internal set (see effectiveInternalFds).
      Set<Integer> effectiveInternal = effectiveInternalFds(
          internalIncarnations,
          liveIncarnationsOf(internalIncarnations.keySet()));
      if (cloexecDefault) {
        // Darwin deterministic exclusion: CLOEXEC_DEFAULT (set
        // above) makes the kernel close every pre-existing fd
        // except those named by file actions, atomically inside
        // spawnp -- no kernel enumeration/snapshot at all, so a
        // host JDK fd opened after (or closed before) any check
        // can neither leak into the child nor EBADF the spawn.
        // Only recorded guest fds are candidates: verify each
        // with F_GETFD under the lifecycle lock (guest fds cannot
        // close/reuse until spawnp returns), then addinherit_np
        // the eligible ones -- after every adddup2/addopen and
        // stdio addclose above, preserving action order. Explicit
        // stdio actions already landed; an ineligible source is
        // not named, so only its raw >=3 alias default-closes.
        // Inherited standard streams (stdio[t] == -1) that verify
        // open below are named too, or CLOEXEC_DEFAULT would close
        // 0/1/2 in the child; a closed one stays omitted (closed).
        Set<Integer> recorded = closeFds
            ? Set.of() : PosixFdTable.openRecordedFdsAtLeast3();
        Map<Integer, Integer> recordedFlags = new HashMap<>();
        for (Integer fd : recorded) {
          recordedFlags.put(fd, Integer.valueOf(fdFlags(p, fd.intValue())));
        }
        // Verify inherited stdio targets under the same lock:
        // a closed parent 0/1/2 must be omitted from addinherit_np
        // (see spawnChildInheritFds), not named and EBADF the spawn.
        if (stdio != null) {
          for (int target = 0; target < 3 && target < stdio.length; target++) {
            if (stdio[target] == -1) {
              recordedFlags.put(Integer.valueOf(target),
                  Integer.valueOf(fdFlags(p, target)));
            }
          }
        }
        List<Integer> childInherit = spawnChildInheritFds(
            recorded, recordedFlags, effectiveInternal, closeFds, stdio);
        for (Integer fd : childInherit) {
          if ((int) p.addInherit.invokeExact(actions, fd.intValue()) != 0) {
            throw new IllegalStateException("addinherit_np");
          }
        }
      } else {
        // Enumeration fallback (non-Darwin, or Darwin without a
        // bound addinherit_np): every other setup step is done,
        // so snapshot the open fds, verify each with F_GETFD, and
        // append the addclose actions -- still after every
        // adddup2/addopen above, preserving action order --
        // immediately before spawnp. Guest fds cannot move under
        // the lifecycle lock held since spawnPosix entry. A
        // host-only fd in the snapshot is always addclosed (never
        // leaked); the residual host-thread window (open after
        // snapshot, or close between verify and spawnp EBADF) is
        // retained only on this fallback and reported, not hidden.
        List<Integer> enumerated = openFdsAtLeast3(p);
        Map<Integer, Integer> flagsByFd = new HashMap<>();
        for (int fd : enumerated) {
          flagsByFd.put(fd, fdFlags(p, fd));
        }
        List<Integer> childClose = spawnChildCloseFds(
            enumerated,
            closeFds ? Set.of() : PosixFdTable.openRecordedFdsAtLeast3(),
            flagsByFd, effectiveInternal, closeFds);
        for (int fd : childClose) {
          if ((int) p.addClose.invokeExact(actions, fd) != 0) {
            throw new IllegalStateException("addclose");
          }
        }
      }
      int rc = (int) p.spawnp.invokeExact(pidSlot, fileSeg, actions, attr, argvSeg, envSeg);
      int pid = pidSlot.get(java.lang.foreign.ValueLayout.JAVA_INT, 0L);
      if (System.getProperty("ghcjvm.rts.spawnDebug") != null) {
        System.err.println("spawnPosix rc=" + rc + " pid=" + pid + " argv=" + spec.argv[0]);
      }
      if (attrLive) {
        int ignoredDestroy = (int) p.attrDestroy.invokeExact(attr);
      }
      if (actionsLive) {
        int ignoredDestroy2 = (int) p.actionsDestroy.invokeExact(actions);
      }
      if (rc != 0 || pid <= 0) {
        // posix_spawnp reports the child-side errno as its return
        // value (ENOENT for a missing program); publish it so the
        // Haskell spawn failure reads a fresh cell, not a stale one.
        DeviceErrno.set(rc != 0 ? rc : DeviceErrno.EIO);
        arena.close();
        return INVALID_HANDLE;
      }
      long handle = NEXT_HANDLE.getAndIncrement();
      PROCS.put(handle, new Child(pid, null, arena));
      registerPid(pid, handle);
      return handle;
    } catch (Throwable e) {
      if (System.getProperty("ghcjvm.rts.spawnDebug") != null) {
        System.err.println("spawnPosix FAILED argv=" + spec.argv[0] + ": " + e);
      }
      if (spawnInterrupted(e)) {
        Thread.currentThread().interrupt();
        DeviceErrno.set(DeviceErrno.EINTR);
      } else {
        DeviceErrno.set(DeviceErrno.EIO);
      }
      try {
        if (attrLive && attr != null) {
          int ignored = (int) p.attrDestroy.invokeExact(attr);
        }
      } catch (Throwable ignored2) {
        // Cleanup only; the spawn already refused closed.
      }
      try {
        if (actionsLive && actions != null) {
          int ignored = (int) p.actionsDestroy.invokeExact(actions);
        }
      } catch (Throwable ignored2) {
        // Cleanup only.
      }
      arena.close();
      return INVALID_HANDLE;
    }
  }

  private static boolean posixUsable(SpawnSpec spec) {
    return posixUsable(spec, false, false);
  }

  private static boolean posixUsable(SpawnSpec spec, boolean newGroup, boolean newSession) {
    // The signal profile is required too: terminate/reap-fallback
    // delivery goes through PosixPidOps.kill -> SignalTerminal,
    // which refuses loudly without its frozen binding. Partial-
    // profile embedders (pure tests) keep the legacy spawn shape.
    // A new group additionally needs the setpgroup attr lever; the
    // legacy ProcessBuilder shape has neither lever and fails closed
    // for group/session requests in spawnProcessFdFlags.
    return POSIX_SPAWN != null && PosixPidOps.waitpidAvailable()
        && SignalTerminal.isNativeProfile()
        && (spec.cwdDir == null || POSIX_SPAWN.addChdir != null)
        && (!newGroup || POSIX_SPAWN.attrSetPgroup != null)
        && (!newSession || POSIX_SPAWN.attrSetflags != null);
  }

  public static long spawnProcess(String[] argv, String cwd) {
    return spawnProcess(argv, cwd, null);
  }

  /**
   * As {@link #spawnProcess(String[], String)} with an explicit child
   * environment: {@code null} inherits, non-null replaces (see
   * Note [Process env and cwd edges]).
   */
  public static long spawnProcess(String[] argv, String cwd, Map<String, String> env) {
    return spawnProcess(argv, cwd, env, true);
  }

  /** As {@link #spawnProcess(String[], String, Map)} with the pinned
   *  {@code close_fds} bit: {@code false} inherits recorded
   *  non-CLOEXEC guest fds (see {@code spawnChildCloseFds}); the
   *  ProcessBuilder fallback cannot inherit fds {@code > 2} and
   *  fails closed {@code EINVAL} rather than silently dropping one. */
  static long spawnProcess(String[] argv, String cwd, Map<String, String> env,
                           boolean closeFds) {
    SpawnSpec spec = validateSpawn(argv, cwd, env);
    if (spec == null) {
      return INVALID_HANDLE;
    }
    if (posixUsable(spec)) {
      return spawnPosix(
          spec, new int[] {STDIO_DEVNULL, STDIO_DEVNULL, STDIO_DEVNULL},
          false, false, closeFds);
    }
    if (!closeFds && hasInheritableGuestFd(Set.of())) {
      DeviceErrno.set(DeviceErrno.EINVAL);
      return INVALID_HANDLE;
    }
    ProcessBuilder pb = builderOrNull(argv, cwd, env);
    if (pb == null) {
      return INVALID_HANDLE;
    }
    pb.redirectOutput(ProcessBuilder.Redirect.DISCARD);
    pb.redirectError(ProcessBuilder.Redirect.DISCARD);
    DeviceWrite.flushStdout();
    try {
      Process proc = pb.start();
      try {
        proc.getOutputStream().close();
      } catch (IOException e) {
        // Child already exited or closed stdin; its stdin reads EOF.
      }
      long handle = NEXT_HANDLE.getAndIncrement();
      PROCS.put(handle, new Child(proc.pid(), proc, null));
      registerPid(proc.pid(), handle);
      return handle;
    } catch (IOException | RuntimeException e) {
      DeviceErrno.set(errnoForIo(e));
      return INVALID_HANDLE;
    }
  }

  /**
   * Spawn {@code argv[0]} with all three standard streams inherited
   * from this process (the {@code System.Process} {@code Inherit}
   * shape: {@code rawSystem "sh" ["-c", "echo testing"]} must print
   * on the parent's stdout, not be discarded). {@code cwd} and the
   * refusal contract match {@link #spawnProcess}.
   *
   * @throws NullPointerException when {@code argv} or any element is null
   */
  public static long spawnProcessInherit(String[] argv, String cwd) {
    return spawnProcessInherit(argv, cwd, null);
  }

  /** As {@link #spawnProcessInherit(String[], String)} with explicit env. */
  public static long spawnProcessInherit(
      String[] argv, String cwd, Map<String, String> env) {
    return spawnProcessInherit(argv, cwd, env, true);
  }

  /** As {@link #spawnProcessInherit(String[], String, Map)} with the
   *  pinned {@code close_fds} bit (see the {@code spawnProcess}
   *  overload); the ProcessBuilder fallback fails closed rather
   *  than dropping a recorded guest fd it cannot inherit. */
  static long spawnProcessInherit(
      String[] argv, String cwd, Map<String, String> env, boolean closeFds) {
    SpawnSpec spec = validateSpawn(argv, cwd, env);
    if (spec == null) {
      return INVALID_HANDLE;
    }
    if (posixUsable(spec)) {
      return spawnPosix(spec, new int[] {-1, -1, -1}, false, false, closeFds);
    }
    if (!closeFds && hasInheritableGuestFd(Set.of())) {
      DeviceErrno.set(DeviceErrno.EINVAL);
      return INVALID_HANDLE;
    }
    ProcessBuilder pb = builderOrNull(argv, cwd, env);
    if (pb == null) {
      return INVALID_HANDLE;
    }
    pb.inheritIO();
    return startHandle(pb);
  }

  /**
   * Spawn {@code argv[0]} redirecting any standard stream whose fd
   * is {@code >= 0} from/to that already-open OS descriptor (the
   * {@code UseHandle}/pipe shapes: a redirected file handle for
   * stdout+stderr, pipe read/write ends for a {@code cat} chain);
   * fd {@code -1} inherits that stream. The posix path duplicates
   * the descriptor with a dup2 file action (see
   * Note [Posix spawn path]); the legacy fallback goes through
   * {@code /dev/fd/<fd>}. An fd that is not open fails the spawn
   * closed with
   * {@link #INVALID_HANDLE}, as does any fd {@code < -1}. The caller
   * keeps ownership of every fd and closes its own copies.
   *
   * @throws NullPointerException when {@code argv} or any element is null
   */
  public static long spawnProcessFd(String[] argv, String cwd,
                                    int stdinFd, int stdoutFd, int stderrFd) {
    return spawnProcessFd(argv, cwd, stdinFd, stdoutFd, stderrFd, null);
  }

  /**
   * As {@link #spawnProcessFd(String[], String, int, int, int)} with an
   * explicit child environment: {@code null} inherits the guest
   * environment (materialized by {@code validateSpawn}), while a
   * non-null map REPLACES it exactly -- an empty map spawns with an
   * empty environment and inherits nothing from the host or guest.
   * The map is validated whole by {@code validateSpawn} before any
   * spawn (see Note [Process env and cwd edges]); the posix path
   * passes it as the {@code envp} array to {@code posix_spawnp} and
   * the legacy fallback clears the builder environment first, so no
   * host variable can leak into an explicit-env child on either path.
   */
  public static long spawnProcessFd(String[] argv, String cwd,
                                    int stdinFd, int stdoutFd, int stderrFd,
                                    Map<String, String> env) {
    if (stdinFd < -1 || stdoutFd < -1 || stderrFd < -1) {
      DeviceErrno.set(DeviceErrno.EINVAL);
      return INVALID_HANDLE;
    }
    return spawnProcessFdFlags(argv, cwd, stdinFd, stdoutFd, stderrFd, env, false, false);
  }

  /**
   * True when an eligible guest fd {@code >= 3} exists for the
   * ProcessBuilder fallback gate: recorded-open, kernel-open with
   * {@code FD_CLOEXEC} clear, and not an internal spawn-mechanics
   * fd. Eligibility mirrors {@code spawnChildCloseFds} exactly --
   * stdio dup sources are NOT exempt here either: the fallback
   * delivers only the dup'd standard streams, so an eligible guest
   * source fd >= 3 promised at its own number cannot be delivered
   * there and must fail closed {@code EINVAL} instead of being
   * silently dropped. Internal pipe ends (both ends, even when
   * recorded) are excluded: they are owed closure in the child,
   * which the fallback's no-inheritance shape already gives them.
   * Fallback-path gate only.
   */
  private static boolean hasInheritableGuestFd(Set<Integer> internalFds) {
    return hasInheritableGuestFd(capturedIncarnations(internalFds));
  }

  /**
   * As above with incarnation-captured internal fds. The recorded
   * snapshot, the internal-incarnation revalidation, and every
   * F_GETFD read run under {@code lifecycleLock} as one hold, so a
   * concurrent guest close/reuse cannot split snapshot from check
   * (spurious EINVAL or a missed inheritable fd).
   */
  private static boolean hasInheritableGuestFd(
      Map<Integer, Long> internalIncarnations) {
    synchronized (PosixFdTable.lifecycleLock()) {
      Set<Integer> effectiveInternal = effectiveInternalFds(
          internalIncarnations,
          liveIncarnationsOf(internalIncarnations.keySet()));
      Set<Integer> recorded = PosixFdTable.openRecordedFdsAtLeast3();
      int cloexec = (int) PosixFdOps.fdCloexec();
      for (int fd : recorded) {
        if (effectiveInternal.contains(Integer.valueOf(fd))) {
          continue;
        }
        int flags;
        try {
          flags = PosixFdOps.fcntlRead(fd, PosixFdOps.fcntlGetfd());
        } catch (RuntimeException e) {
          // Kernel state unverifiable (pure-profile fcntl refusal):
          // a recorded fd might be inheritable, so fail closed.
          return true;
        }
        if (flags >= 0 && (flags & cloexec) == 0) {
          return true;
        }
      }
      return false;
    }
  }

  /**
   * As {@link #spawnProcessFd(String[], String, int, int, int, Map)} plus
   * the pinned {@code runInteractiveProcess} stream/group shapes the
   * direct leg needs: stdio {@link #STDIO_CLOSE} closes that stream in
   * the child (the C {@code -2} NoStream shape), {@code newGroup} puts
   * the child in its own process group, and {@code newSession} starts
   * a new session. Group/session requests fail closed with
   * {@link #INVALID_HANDLE} when the posix_spawn path is unavailable
   * (the legacy ProcessBuilder shape has no such lever). Package-private:
   * the spawn legs in {@code PosixSpawnOps} and the legacy
   * {@code MallocOps} C helper are the callers.
   */
  static long spawnProcessFdFlags(String[] argv, String cwd,
                                    int stdinFd, int stdoutFd, int stderrFd,
                                    Map<String, String> env,
                                    boolean newGroup, boolean newSession) {
    return spawnProcessFdFlags(argv, cwd, stdinFd, stdoutFd, stderrFd, env,
        newGroup, newSession, true);
  }

  static long spawnProcessFdFlags(String[] argv, String cwd,
                                    int stdinFd, int stdoutFd, int stderrFd,
                                    Map<String, String> env,
                                    boolean newGroup, boolean newSession,
                                    boolean closeFds) {
    return spawnProcessFdFlags(argv, cwd, stdinFd, stdoutFd, stderrFd, env,
        newGroup, newSession, closeFds, Set.of());
  }

  /**
   * As above with the caller's internal spawn-mechanics fds (both
   * ends of pipes it created for this spawn, its private /dev/null
   * fd): excluded from close_fds=False inheritance even when
   * recorded-open, on both the posix and the fallback gate. Guest
   * fds the caller merely passes as stdio sources are NOT internal
   * and keep stock eligibility.
   */
  static long spawnProcessFdFlags(String[] argv, String cwd,
                                    int stdinFd, int stdoutFd, int stderrFd,
                                    Map<String, String> env,
                                    boolean newGroup, boolean newSession,
                                    boolean closeFds, Set<Integer> internalFds) {
    return spawnProcessFdFlags(argv, cwd, stdinFd, stdoutFd, stderrFd, env,
        newGroup, newSession, closeFds, capturedIncarnations(internalFds));
  }

  /**
   * As above with incarnation-captured internal fds (captured by
   * the pipe-creating caller at creation time, revalidated under
   * the lifecycle lock at spawn): a bare number closed and reused
   * in the gap is governed by live eligibility, never by the
   * stale internal claim.
   */
  static long spawnProcessFdFlags(String[] argv, String cwd,
                                    int stdinFd, int stdoutFd, int stderrFd,
                                    Map<String, String> env,
                                    boolean newGroup, boolean newSession,
                                    boolean closeFds,
                                    Map<Integer, Long> internalIncarnations) {
    if (stdinFd < STDIO_CLOSE || stdoutFd < STDIO_CLOSE || stderrFd < STDIO_CLOSE) {
      DeviceErrno.set(DeviceErrno.EINVAL);
      return INVALID_HANDLE;
    }
    SpawnSpec spec = validateSpawn(argv, cwd, env);
    if (spec == null) {
      return INVALID_HANDLE;
    }
    if (posixUsable(spec, newGroup, newSession)) {
      // dup2 file actions: a closed source fd makes posix_spawn fail
      // closed in the child pre-exec and report EBADF here.
      return spawnPosix(spec, new int[] {stdinFd, stdoutFd, stderrFd},
          newGroup, newSession, closeFds, internalIncarnations);
    }
    if (!closeFds && hasInheritableGuestFd(internalIncarnations)) {
      // ProcessBuilder cannot inherit fds > 2; fail closed instead
      // of silently dropping a guest fd the child was promised.
      DeviceErrno.set(DeviceErrno.EINVAL);
      return INVALID_HANDLE;
    }
    if (newGroup || newSession) {
      DeviceErrno.set(DeviceErrno.EINVAL);
      return INVALID_HANDLE;
    }
    ProcessBuilder pb = builderOrNull(argv, cwd, env);
    if (pb == null) {
      return INVALID_HANDLE;
    }
    // w277-s3c: refuse a closed redirect fd before any spawn attempt
    // (F_GETFD fails only on a genuinely closed descriptor); the caller
    // keeps ownership of valid fds, which are never closed here.
    // w284: the pure-profile fcntl leg throws instead of answering -1;
    // the fail-closed contract maps that refusal to INVALID_HANDLE.
    try {
      if ((stdinFd >= 0 && PosixFdOps.fcntlRead(stdinFd, PosixFdOps.fcntlGetfd()) < 0)
          || (stdoutFd >= 0 && PosixFdOps.fcntlRead(stdoutFd, PosixFdOps.fcntlGetfd()) < 0)
          || (stderrFd >= 0 && PosixFdOps.fcntlRead(stderrFd, PosixFdOps.fcntlGetfd()) < 0)) {
        DeviceErrno.set(DeviceErrno.EBADF);
        return INVALID_HANDLE;
      }
    } catch (RuntimeException e) {
      DeviceErrno.set(DeviceErrno.EBADF);
      return INVALID_HANDLE;
    }
    if (stdinFd >= 0) {
      pb.redirectInput(new File("/dev/fd/" + stdinFd));
    } else if (stdinFd == STDIO_CLOSE || stdinFd == STDIO_DEVNULL) {
      // Legacy fallback cannot close a std stream; /dev/null is the
      // closest lever (the posix path closes exactly, see above).
      pb.redirectInput(new File("/dev/null"));
    }
    if (stdoutFd >= 0) {
      pb.redirectOutput(new File("/dev/fd/" + stdoutFd));
    } else if (stdoutFd == STDIO_CLOSE || stdoutFd == STDIO_DEVNULL) {
      pb.redirectOutput(ProcessBuilder.Redirect.DISCARD);
    }
    if (stderrFd >= 0) {
      pb.redirectError(new File("/dev/fd/" + stderrFd));
    } else if (stderrFd == STDIO_CLOSE || stderrFd == STDIO_DEVNULL) {
      pb.redirectError(ProcessBuilder.Redirect.DISCARD);
    }
    return startHandle(pb);
  }

  // ---- wait-status word decoding (w287-p03) ----
  //
  // Note [Wait status decoding]
  // ~~~~~~~~~~~~~~~~~~~~~~~~~~~
  // Total `WIF*` primitives over the kernel wait-status word (identical
  // layout on Darwin and Linux LP64): low 7 bits 0 = exited (code in
  // bits 8..15); low 7 bits 1..0x7e = killed by that signal (bit 7 =
  // core dumped); low 7 bits 0x7f = stopped (signal in bits 8..15),
  // except the continued word 0xffff. Every leg here is total over
  // all `int` values: no throw, no narrowing. `decodeWaitStatus`
  // maps exited to the code (0..255) and signal death to `-signo`
  // (the native GHC `ExitFailure` convention, see Note [Posix spawn
  // path]); stopped/continued have no ExitFailure decoding (this RTS
  // never waits with WUNTRACED/WCONTINUED) and answer `OP_FAILED`
  // fail-closed instead of the throwing shape in
  // `PosixPidOps.decodeWaitStatus`. Encoders are the exact inverses
  // and answer `OP_FAILED` outside their ranges (exit 0..255,
  // signal 1..126 where 0x7f is the stopped marker). A SIGINT death
  // decodes to -2, numerically equal to `PROCESS_RUNNING`; callers
  // that poll must use the nullable reap result (tryReapPosix),
  // never this int alone, to tell death from still-running.
  // Errno: a refused/failed process leg (unknown handle, interrupted
  // wait, child already reaped elsewhere) publishes EBADF/EINTR/
  // ECHILD here so `throwErrnoIfMinus1` in base reads a fresh value
  // instead of a stale cell; every successful leg (including a
  // still-running poll) preserves errno exactly, like C.

  /** {@code ECHILD} (10 on Linux and Darwin): no unwaited-for child. */
  private static final int ECHILD = 10;

  /** {@code ESRCH} (3 on Linux and Darwin): no such process. */
  private static final int ESRCH = 3;

  /** True when the wait word reports a normal exit. */
  public static boolean wifExited(int status) {
    return (status & 0x7f) == 0;
  }

  /** True when the wait word reports death by signal (core bit aside). */
  public static boolean wifSignaled(int status) {
    int low = status & 0x7f;
    return low != 0 && low != 0x7f;
  }

  /** True when the wait word reports a stopped child (not continued). */
  public static boolean wifStopped(int status) {
    return (status & 0x7f) == 0x7f && status != 0xffff;
  }

  /** True when the wait word reports a continued child (0xffff). */
  public static boolean wifContinued(int status) {
    return status == 0xffff;
  }

  /** Exit code carried by an exited wait word, 0..255. */
  public static int wexitStatus(int status) {
    return (status >>> 8) & 0xff;
  }

  /** Signal that killed the child (core-dumped bit excluded). */
  public static int wtermsig(int status) {
    return status & 0x7f;
  }

  /** Signal that stopped the child. */
  public static int wstopsig(int status) {
    return (status >>> 8) & 0xff;
  }

  /**
   * Decode a wait word to the native-GHC exit convention: exited
   * code 0..255, signal death `-signo`, stopped/continued refused
   * closed with {@link #OP_FAILED}. Total; errno untouched.
   */
  public static int decodeWaitStatus(int status) {
    if (wifExited(status)) {
      return wexitStatus(status);
    }
    if (wifSignaled(status)) {
      return -wtermsig(status);
    }
    return OP_FAILED;
  }

  /** Encode an exited wait word; {@link #OP_FAILED} outside 0..255. */
  public static int encodeWaitStatusExited(int code) {
    if (code < 0 || code > 255) {
      return OP_FAILED;
    }
    return (code & 0xff) << 8;
  }

  /** Encode a signal-death wait word; {@link #OP_FAILED} outside 1..126. */
  public static int encodeWaitStatusSignaled(int signo, boolean coreDump) {
    if (signo <= 0 || signo >= 0x7f) {
      return OP_FAILED;
    }
    return signo | (coreDump ? 0x80 : 0);
  }

  /**
   * Legacy-fallback only: normalize a Java {@link Process} exit value
   * to the native-GHC {@code ExitFailure} convention (w282; the posix
   * path decodes the raw waitpid word exactly instead): Java encodes
   * death by signal
   * {@code n} as {@code 128 + n} (same value `sh` reports), while native
   * GHC process reports {@code ExitFailure (-n)}. The {@code 129..192}
   * band (signal numbers {@code 1..64}) therefore maps back to {@code
   * -n}; ordinary exit codes {@code 0..128} and {@code 193..255} pass
   * through byte-identical. Java's encoding merges a genuine {@code exit
   * 143} with SIGTERM death — unresolvable from {@code exitValue()} alone
   * — so the band resolves to the signal reading, the shape a terminated
   * child (notably {@link #terminateProcess}) actually takes.
   */
  static int normalizeExitCode(int raw) {
    return raw >= 129 && raw <= 192 ? -(raw - 128) : raw;
  }

  private static int cacheExit(long handle, int code) {
    int normalized = normalizeExitCode(code);
    Integer seen = EXIT_CACHE.putIfAbsent(handle, normalized);
    if (seen == null) {
      untrackPid(handle, PROCS.get(handle));
    }
    return seen != null ? seen : normalized;
  }

  /** Cache an already-decoded code; first writer wins, arena freed once. */
  private static int cacheDecoded(long handle, Child child, int decoded) {
    Integer seen = EXIT_CACHE.putIfAbsent(handle, decoded);
    if (seen == null) {
      untrackPid(handle, child);
      if (child.arena != null) {
        child.arena.close();
      }
      return decoded;
    }
    return seen;
  }

  /** Cache decoded code plus its exact raw word; first writer wins the cache. */
  // Store only a cancelled raw wait's own word. Decoded handle waits
  // have a separate cache and must never resurrect a consumed raw wait.
  static void preserveRawOnCancel(long pid, int rawStatus) {
    // Terminal-only (same guard as claimRawReaped): a stopped/continued
    // word is not a reap and must never be replayed as one.
    if (pid <= 0 || (!wifExited(rawStatus) && !wifSignaled(rawStatus))) {
      return;
    }
    synchronized (ORPHAN_LOCK) {
      // Re-registered live generation: this word belongs to a dead one.
      if (PID_INDEX.get(pid) != null) {
        return;
      }
      ORPHAN_RAW.remove(pid);
      while (ORPHAN_RAW.size() >= ORPHAN_RAW_CAPACITY) {
        ORPHAN_RAW.remove(ORPHAN_RAW.keySet().iterator().next());
      }
      ORPHAN_RAW.put(pid, rawStatus);
    }
  }

  private static void registerPid(long pid, long handle) {
    synchronized (ORPHAN_LOCK) {
      ORPHAN_RAW.remove(pid);
      PID_INDEX.put(pid, handle);
    }
  }

  /** Take (once) a raw word orphaned by a cancelled claim, or null. */
  static Integer consumeOrphanRaw(long pid) {
    synchronized (ORPHAN_LOCK) {
      return ORPHAN_RAW.remove(pid);
    }
  }

  /** Drop any orphan for {@code pid} (stale generation after a fresh reap). */
  static void clearOrphanRaw(long pid) {
    synchronized (ORPHAN_LOCK) {
      ORPHAN_RAW.remove(pid);
    }
  }

  /** Drop the pid-index entry at the terminal claim (exactly once). */
  private static void untrackPid(long handle, Child child) {
    if (child != null) {
      PID_INDEX.remove(child.pid, handle);
    }
  }

  /** {@link #tryReapPosix} failure marker (outside every decoded range). */
  private static final int REAP_FAILED = Integer.MIN_VALUE;

  /**
   * One WNOHANG reap attempt for a posix child: the decoded exit
   * code (cached, arena freed) once reaped, {@code null} while
   * alive, {@link #REAP_FAILED} when waitpid refuses and the pid is
   * gone (reaped elsewhere -- only this leg reaps posix children,
   * so this is a defensive shape). The result must NOT reuse
   * {@link #PROCESS_RUNNING} as the running marker: a SIGINT death
   * decodes to -2, identical to that sentinel (w284 probe: the
   * wait loop re-polled a reaped child and answered OP_FAILED).
   */
  private static Integer tryReapPosix(long handle, Child child) {
    int status;
    try {
      status = PosixPidOps.waitpidStatus(child.pid, 1);
    } catch (RuntimeException e) {
      Integer seen = EXIT_CACHE.get(handle);
      return seen != null ? seen : REAP_FAILED;
    }
    if (status == -2) {
      return null;
    }
    if (status < 0) {
      // Claim loser (a sibling reaped first) or a genuine failure: serve
      // the winner's cached code when present. Never probe with signal 0:
      // a decayed/reused pid would read as still-running forever.
      // Bounded recheck: a blocking winner may not have claimed yet.
      for (int i = 0; i < 20; i++) {
        Integer seen = EXIT_CACHE.get(handle);
        if (seen != null) {
          return seen;
        }
        java.util.concurrent.locks.LockSupport.parkNanos(50_000L);
      }
      // EINTR is retryable, never a fresh ECHILD (tryClaimHandle parity).
      if (DeviceErrno.get() == DeviceErrno.EINTR) {
        return null;
      }
      Integer seen = EXIT_CACHE.get(handle);
      return seen != null ? seen : REAP_FAILED;
    }
    if (System.getProperty("ghcjvm.rts.spawnDebug") != null) {
      System.err.println("tryReapPosix pid=" + child.pid + " status=" + status);
    }
    // See Note [Wait status decoding]: stopped/continued words have
    // no ExitFailure decoding and must never be cached as an exit.
    if (!wifExited(status) && !wifSignaled(status)) {
      Integer seen = EXIT_CACHE.get(handle);
      return seen != null ? seen : REAP_FAILED;
    }
    int decoded = cacheDecoded(handle, child, decodeWaitStatus(status));
    return decoded;
  }

  // ---- single-claim registry for the interruptible process-wait lane ----

  /** Spawn handle registered for {@code pid}, or null when unregistered. */
  static Long handleForPid(long pid) {
    return PID_INDEX.get(pid);
  }

  /** Kernel pid for a spawn handle, or -1 when unknown. */
  static long pidForHandle(long handle) {
    Child child = PROCS.get(handle);
    return child == null ? -1L : child.pid;
  }

  /** True when {@code handle} is a legacy Java-Process child. */
  static boolean isLegacyHandle(long handle) {
    Child child = PROCS.get(handle);
    return child != null && child.isLegacy();
  }

  /** Decoded exit code cached for {@code handle}, or null. */
  static Integer cachedExit(long handle) {
    return EXIT_CACHE.get(handle);
  }

  /**
   * One WNOHANG claim attempt for a posix-spawn handle: 1 reaped
   * (decoded code cached, pid untracked, arena closed), 0 still
   * running (including kernel EINTR, retryable), -1 failed with a
   * fresh ECHILD cell, -2 legacy child (kernel waitpid must never
   * touch it; poll via {@link #pollLegacy}), -3 unknown handle
   * (EBADF cell). The kernel reap happens at most once across all
   * callers: losers re-read the winner's cached code and return 1,
   * settling -1/ECHILD only when no winner cached a code.
   */
  static int tryClaimHandle(long handle) {
    if (EXIT_CACHE.get(handle) != null) {
      return 1;
    }
    Child child = PROCS.get(handle);
    if (child == null) {
      DeviceErrno.set(DeviceErrno.EBADF);
      return -3;
    }
    if (child.isLegacy()) {
      return -2;
    }
    int status;
    try {
      status = PosixPidOps.waitpidStatus(child.pid, 1);
    } catch (RuntimeException e) {
      if (EXIT_CACHE.get(handle) != null) {
        return 1;
      }
      DeviceErrno.set(ECHILD);
      return -1;
    }
    if (status == -2) {
      return 0;
    }
    if (status < 0) {
      if (DeviceErrno.get() == DeviceErrno.EINTR) {
        return 0;
      }
      // Claim loser: a sibling (inline, worker, or sync poll) may have
      // cached the winner's code after our kernel attempt failed.
      // Recheck before settling ECHILD; never probe with signal 0.
      if (EXIT_CACHE.get(handle) != null) {
        return 1;
      }
      DeviceErrno.set(ECHILD);
      return -1;
    }
    if (!wifExited(status) && !wifSignaled(status)) {
      if (EXIT_CACHE.get(handle) != null) {
        return 1;
      }
      DeviceErrno.set(ECHILD);
      return -1;
    }
    cacheDecoded(handle, child, decodeWaitStatus(status));
    return 1;
  }

  /**
   * Claim an already-reaped raw status word for {@code pid}: caches
   * the decoded code under the registered handle, untracks the pid
   * and closes the spawn arena (once). Returns the handle, -1 when
   * no live posix registration owns the pid, or -2 for a
   * stopped/continued word (never a terminal reap).
   */
  static long claimRawReaped(long pid, int rawStatus) {
    // Terminal-only: stopped and continued words are not reaps and must
    // never cache a decoded code, untrack the pid, or close the arena.
    if (!wifExited(rawStatus) && !wifSignaled(rawStatus)) {
      return -2L;
    }
    // Every successful kernel reap stale-clears the prior generation's
    // orphan for this pid. Only cancellation can publish a new one.
    clearOrphanRaw(pid);
    Long handle = PID_INDEX.get(pid);
    if (handle == null) {
      return -1L;
    }
    Child child = PROCS.get(handle);
    if (child == null || child.isLegacy() || child.pid != pid) {
      return -1L;
    }
    cacheDecoded(handle, child, decodeWaitStatus(rawStatus));
    return handle;
  }

  /**
   * Poll a legacy Java-Process child without any kernel wait:
   * 1 exited ({@code decodedOut[0]} set, cached), 0 still running,
   * -1 failed (fresh ECHILD cell).
   */
  static int pollLegacy(long handle, int[] decodedOut) {
    Integer code = pollExit(handle);
    if (code == null) {
      return 0;
    }
    if (code == REAP_FAILED) {
      DeviceErrno.set(ECHILD);
      return -1;
    }
    decodedOut[0] = code;
    return 1;
  }

  /**
   * Non-blocking poll ({@code System.Process.getProcessExitCode}):
   * the exit code once the child has exited (served from the exit
   * cache when a blocking wait already learned it),
   * {@link #PROCESS_RUNNING} while it is still alive, or {@code -1}
   * for a negative/unknown handle (including a directory handle).
   * Never blocks and never reaps twice.
   */
  public static int getProcessExitCode(long handle) {
    Integer code = pollExit(handle);
    if (code == null) {
      return PROCESS_RUNNING;
    }
    return code == REAP_FAILED ? OP_FAILED : code;
  }

  /**
   * Note [Process exit status and poll result]
   *
   * The process library (cbits/posix/runProcess.c) returns 1 on exit
   * and writes the signed status separately. SIGINT and SIGHUP decode
   * to -2 and -1. Neither can be a sentinel inside this interface.
   * Keep the legacy one-argument API's sentinel conversion at its edge.
   */
  public static int getProcessExitCode(long handle, Addr out) {
    Integer code = pollExit(handle);
    if (code == null) {
      return 0;
    }
    if (code == REAP_FAILED) {
      return OP_FAILED;
    }
    out.writeInt32OffAt(0L, code.longValue());
    return 1;
  }

  private static Integer pollExit(long handle) {
    if (handle <= 0) {
      DeviceErrno.set(DeviceErrno.EBADF);
      return REAP_FAILED;
    }
    Integer cached = EXIT_CACHE.get(handle);
    if (cached != null) {
      return cached;
    }
    Child child = PROCS.get(handle);
    if (child == null) {
      DeviceErrno.set(DeviceErrno.EBADF);
      return REAP_FAILED;
    }
    if (!child.isLegacy()) {
      Integer r = tryReapPosix(handle, child);
      if (r == null) {
        return null;
      }
      if (r == REAP_FAILED) {
        Integer seen = EXIT_CACHE.get(handle);
        if (seen != null) {
          return seen;
        }
        DeviceErrno.set(ECHILD);
        return REAP_FAILED;
      }
      return r;
    }
    Process proc = child.legacy;
    if (proc.isAlive()) {
      return null;
    }
    try {
      return cacheExit(handle, proc.exitValue());
    } catch (IllegalThreadStateException e) {
      return null;
    } catch (RuntimeException e) {
      return REAP_FAILED;
    }
  }

  /**
   * Block until the process exits and report its exit code
   * ({@code System.Process.waitForProcess}), caching it for later
   * polls; {@code -1} for a negative/unknown handle (including a
   * directory handle) or an interrupted wait (not cached, the
   * interrupt flag is restored so a retry can still reap it).
   */
  public static int waitForProcess(long handle) {
    if (handle <= 0) {
      DeviceErrno.set(DeviceErrno.EBADF);
      return OP_FAILED;
    }
    Integer cached = EXIT_CACHE.get(handle);
    if (cached != null) {
      return cached;
    }
    Child child = PROCS.get(handle);
    if (child == null) {
      DeviceErrno.set(DeviceErrno.EBADF);
      return OP_FAILED;
    }
    if (!child.isLegacy()) {
      // Blocking wait as a WNOHANG poll: interruptible like the
      // legacy leg (flag restored, nothing cached), EINTR-proof,
      // and the only reaper of posix children.
      while (true) {
        Integer r = tryReapPosix(handle, child);
        if (r != null) {
          if (r == REAP_FAILED) {
            Integer seen = EXIT_CACHE.get(handle);
            if (seen != null) {
              return seen;
            }
            DeviceErrno.set(ECHILD);
            return OP_FAILED;
          }
          return r;
        }
        try {
          Thread.sleep(1L);
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
          DeviceErrno.set(DeviceErrno.EINTR);
          return OP_FAILED;
        }
      }
    }
    Process proc = child.legacy;
    try {
      return cacheExit(handle, proc.waitFor());
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return OP_FAILED;
    }
  }

  /**
   * Block until the process exits and report its exit code,
   * or {@code -1} for an unknown handle (including a directory
   * handle) or an interrupted wait. Alias of {@link #waitForProcess}
   * kept for the existing Pixel bridges.
   */
  public static int waitForProcessExitCode(long handle) {
    return waitForProcess(handle);
  }

  /**
   * Ask the process to terminate. Returns {@code 0} when the
   * signal was delivered, {@code -1} for a negative/unknown handle
   * (including a directory handle).
   */
  public static int terminateProcess(long handle) {
    if (handle <= 0) {
      DeviceErrno.set(DeviceErrno.EBADF);
      return OP_FAILED;
    }
    Child child = PROCS.get(handle);
    if (child == null) {
      DeviceErrno.set(DeviceErrno.EBADF);
      return OP_FAILED;
    }
    try {
      if (!child.isLegacy()) {
        // SIGTERM (15 on Darwin and Linux): the native terminate shape.
        return PosixPidOps.kill(child.pid, 15L) == 0 ? 0 : OP_FAILED;
      }
      child.legacy.destroy();
      return 0;
    } catch (RuntimeException e) {
      return OP_FAILED;
    }
  }

  /** OS pid of a spawned handle, or {@code -1} for negative/unknown. */
  public static long getProcessPid(long handle) {
    if (handle <= 0) {
      DeviceErrno.set(DeviceErrno.EBADF);
      return INVALID_HANDLE;
    }
    Child child = PROCS.get(handle);
    if (child == null) {
      DeviceErrno.set(DeviceErrno.EBADF);
      return INVALID_HANDLE;
    }
    return child.pid > 0 ? child.pid : INVALID_HANDLE;
  }

  /** Lazily-resolved libc {@code getpgid} downcall (FFM, this class only). */
  @SuppressWarnings("restricted")
  private static java.lang.invoke.MethodHandle getpgidHandle() {
    try {
      java.lang.foreign.MemorySegment sym =
          java.lang.foreign.Linker.nativeLinker().defaultLookup().find("getpgid").orElse(null);
      if (sym == null) {
        return null;
      }
      return java.lang.foreign.Linker.nativeLinker().downcallHandle(
          sym,
          java.lang.foreign.FunctionDescriptor.of(
              java.lang.foreign.ValueLayout.JAVA_INT,
              java.lang.foreign.ValueLayout.JAVA_INT));
    } catch (RuntimeException | LinkageError e) {
      return null;
    }
  }

  private static final java.lang.invoke.MethodHandle GETPGID = getpgidHandle();

  /**
   * Process-group id for an OS pid ({@code getpgid(2)}), or {@code -1}
   * fail-closed for a non-positive/out-of-range pid, an unknown pid
   * ({@code getpgid} refuses), or a platform with no {@code getpgid}
   * leg. Never guesses the parent group.
   */
  public static long getProcessGroupIDOfPid(long pid) {
    if (pid <= 0 || pid > Integer.MAX_VALUE) {
      DeviceErrno.set(DeviceErrno.EINVAL);
      return INVALID_HANDLE;
    }
    if (GETPGID == null) {
      DeviceErrno.set(DeviceErrno.EINVAL);
      return INVALID_HANDLE;
    }
    try {
      int pgid = (int) GETPGID.invokeExact((int) pid);
      if (pgid <= 0) {
        DeviceErrno.set(ESRCH);
        return INVALID_HANDLE;
      }
      return pgid;
    } catch (Throwable e) {
      if (e instanceof InterruptedException) {
        Thread.currentThread().interrupt();
        DeviceErrno.set(DeviceErrno.EINTR);
      } else {
        DeviceErrno.set(ESRCH);
      }
      return INVALID_HANDLE;
    }
  }

  /**
   * Process-group id of the child behind a spawn handle
   * ({@code System.Posix.Process.getProcessGroupIDOf} shape), or
   * {@code -1} for a negative/unknown handle or a child whose pid
   * cannot be resolved or queried.
   */
  public static long getProcessGroupIDOf(long handle) {
    long pid = getProcessPid(handle);
    return pid < 0 ? INVALID_HANDLE : getProcessGroupIDOfPid(pid);
  }

  /** Hard-link {@code from} to {@code to}; {@code 0}/{@code -1} fail-closed. */
  public static int linkPath(String from, String to) {
    Path src = checkedPath(from);
    Path dst = checkedPath(to);
    if (src == null || dst == null) {
      return fail(DeviceErrno.EINVAL);
    }
    try {
      Files.createLink(dst, src);
      return 0;
    } catch (IOException | RuntimeException e) {
      return failWith(e);
    }
  }

  /**
   * Symbolic-link {@code target} at {@code link}; {@code 0}/{@code -1}.
   * The target is stored verbatim and is never accessed by this leg,
   * so relative targets naming parents ({@code ../foo}) or absolute
   * targets are legitimate link contents, not traversals: the
   * fail-closed {@code ..} refusal applies only to the {@code link}
   * path this leg actually creates.
   */
  public static int symlinkPath(String target, String link) {
    Path dst = checkedPath(link);
    if (target == null || dst == null || target.isEmpty()) {
      return fail(DeviceErrno.EINVAL);
    }
    try {
      Files.createSymbolicLink(dst, Paths.get(target));
      return 0;
    } catch (IOException | RuntimeException e) {
      return failWith(e);
    }
  }

  /** Read a symlink target, or {@code null} on missing/non-link/refusal. */
  public static String readlinkPath(String path) {
    Path p = checkedPath(path);
    if (p == null || !Files.isSymbolicLink(p)) {
      return null;
    }
    try {
      return Files.readSymbolicLink(p).toString();
    } catch (IOException | RuntimeException e) {
      return null;
    }
  }

  /**
   * Set POSIX permission bits ({@code mode} {@code 0..0777}; setid
   * bits refuse); {@code -1} on out-of-range mode/missing/non-POSIX.
   */
  public static int chmodPath(String path, int mode) {
    Path p = checkedPath(path);
    if (p == null || mode < 0 || (mode & ~0777) != 0) {
      return fail(DeviceErrno.EINVAL);
    }
    try {
      Set<PosixFilePermission> perms = EnumSet.noneOf(PosixFilePermission.class);
      if ((mode & 0400) != 0) perms.add(PosixFilePermission.OWNER_READ);
      if ((mode & 0200) != 0) perms.add(PosixFilePermission.OWNER_WRITE);
      if ((mode & 0100) != 0) perms.add(PosixFilePermission.OWNER_EXECUTE);
      if ((mode & 0040) != 0) perms.add(PosixFilePermission.GROUP_READ);
      if ((mode & 0020) != 0) perms.add(PosixFilePermission.GROUP_WRITE);
      if ((mode & 0010) != 0) perms.add(PosixFilePermission.GROUP_EXECUTE);
      if ((mode & 0004) != 0) perms.add(PosixFilePermission.OTHERS_READ);
      if ((mode & 0002) != 0) perms.add(PosixFilePermission.OTHERS_WRITE);
      if ((mode & 0001) != 0) perms.add(PosixFilePermission.OTHERS_EXECUTE);
      Files.setPosixFilePermissions(p, perms);
      return 0;
    } catch (IOException | RuntimeException e) {
      return failWith(e);
    }
  }

  /**
   * {@code access(2)} probe: {@code mode} bits {@code F_OK=0, R_OK=4,
   * W_OK=2, X_OK=1}; {@code 0} when every requested bit holds on an
   * existing path, else {@code -1} (unknown bits refuse).
   */
  public static int accessPath(String path, int mode) {
    Path p = checkedPath(path);
    if (p == null || (mode & ~7) != 0) {
      return fail(DeviceErrno.EINVAL);
    }
    if (!Files.exists(p, LinkOption.NOFOLLOW_LINKS)) {
      return fail(ENOENT);
    }
    if ((mode & 4) != 0 && !Files.isReadable(p)) {
      return fail(EACCES);
    }
    if ((mode & 2) != 0 && !Files.isWritable(p)) {
      return fail(EACCES);
    }
    if ((mode & 1) != 0 && !Files.isExecutable(p)) {
      return fail(EACCES);
    }
    return 0;
  }

  /**
   * Set access/modification times (epoch millis; either may be
   * {@code -1} to leave unchanged); {@code 0}/{@code -1} fail-closed.
   */
  public static int utimePath(String path, long atimeMillis, long mtimeMillis) {
    Path p = checkedPath(path);
    if (p == null) {
      return fail(DeviceErrno.EINVAL);
    }
    if (!Files.exists(p, LinkOption.NOFOLLOW_LINKS)) {
      return fail(ENOENT);
    }
    try {
      BasicFileAttributeView view =
          Files.getFileAttributeView(p, BasicFileAttributeView.class, LinkOption.NOFOLLOW_LINKS);
      if (view == null) {
        return fail(DeviceErrno.EIO);
      }
      FileTime atime = atimeMillis < 0 ? null : FileTime.fromMillis(atimeMillis);
      FileTime mtime = mtimeMillis < 0 ? null : FileTime.fromMillis(mtimeMillis);
      view.setTimes(mtime, atime, null);
      return 0;
    } catch (IOException | RuntimeException e) {
      return failWith(e);
    }
  }

  /** Lazily-resolved libc {@code mkfifo} downcall (FFM, this class only). */
  @SuppressWarnings("restricted")
  private static java.lang.invoke.MethodHandle mkfifoHandle() {
    try {
      java.lang.foreign.MemorySegment sym =
          java.lang.foreign.Linker.nativeLinker().defaultLookup().find("mkfifo").orElse(null);
      if (sym == null) {
        return null;
      }
      return java.lang.foreign.Linker.nativeLinker().downcallHandle(
          sym,
          java.lang.foreign.FunctionDescriptor.of(
              java.lang.foreign.ValueLayout.JAVA_INT,
              java.lang.foreign.ValueLayout.ADDRESS,
              java.lang.foreign.ValueLayout.JAVA_INT));
    } catch (RuntimeException | LinkageError e) {
      return null;
    }
  }

  private static final java.lang.invoke.MethodHandle MKFIFO = mkfifoHandle();

  /** {@code mkfifo(path, mode)}; {@code 0}/{@code -1} fail-closed. */
  public static int mkfifoPath(String path, int mode) {
    Path p = checkedPath(path);
    if (p == null || mode < 0 || (mode & ~07777) != 0) {
      return fail(DeviceErrno.EINVAL);
    }
    if (MKFIFO == null) {
      return fail(DeviceErrno.EIO);
    }
    if (Files.exists(p, LinkOption.NOFOLLOW_LINKS)) {
      return fail(EEXIST);
    }
    Path parent = p.getParent();
    if (parent != null && !Files.isDirectory(parent)) {
      return fail(Files.exists(parent, LinkOption.NOFOLLOW_LINKS) ? ENOTDIR : ENOENT);
    }
    try (var arena = java.lang.foreign.Arena.ofConfined()) {
      java.lang.foreign.MemorySegment seg = arena.allocateFrom(path, StandardCharsets.UTF_8);
      int r = (int) MKFIFO.invokeExact(seg, mode);
      if (r != 0) {
        // The downcall carries no errno capture; refuse closed with
        // the generic code rather than publishing a stale cell.
        return fail(DeviceErrno.EIO);
      }
      return r;
    } catch (Throwable e) {
      if (e instanceof InterruptedException) {
        Thread.currentThread().interrupt();
        return fail(DeviceErrno.EINTR);
      }
      return fail(DeviceErrno.EIO);
    }
  }

  /** {@code 1} alive, {@code 0} exited, {@code -1} unknown handle. */
  public static int processAlive(long handle) {
    if (handle <= 0) {
      DeviceErrno.set(DeviceErrno.EBADF);
      return OP_FAILED;
    }
    if (EXIT_CACHE.get(handle) != null) {
      return 0;
    }
    Child child = PROCS.get(handle);
    if (child == null) {
      DeviceErrno.set(DeviceErrno.EBADF);
      return OP_FAILED;
    }
    if (!child.isLegacy()) {
      Integer r = tryReapPosix(handle, child);
      // null = still running; reaped (decoded above) or pid gone: 0.
      return r == null ? 1 : 0;
    }
    return child.legacy.isAlive() ? 1 : 0;
  }

  /**
   * Copy a resolved UTF-8 realpath plus NUL terminator into a caller NATIVE
   * buffer, returning {@code buf} or {@link Addr#nullAddr()} on null or when
   * the remaining buffer capacity is smaller than {@code bytes.length + 1}.
   */
  public static Addr writeRealpathBuffer(Addr buf, String resolved) {
    if (resolved == null) {
      return Addr.nullAddr();
    }
    if (buf == null || !(buf.owner instanceof NativeSegment ns)) {
      throw new IllegalArgumentException("realpath buffer must be a live NATIVE NativeSegment");
    }
    byte[] bytes = resolved.getBytes(java.nio.charset.StandardCharsets.UTF_8);
    java.lang.foreign.MemorySegment seg = ns.segment();
    long remaining = seg.byteSize() - buf.token;
    if (remaining < (long) bytes.length + 1L) {
      return Addr.nullAddr();
    }
    seg.setString(buf.token, resolved, java.nio.charset.StandardCharsets.UTF_8);
    return buf;
  }

  /*
   * Note [Guest executable path]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The Darwin Haskell lane answers {@code getExecutablePath} as
   * {@code _NSGetExecutablePath >>= realpath} and the Linux lane as
   * {@code readlink("/proc/self/exe")}. Inside this JVM both kernel
   * answers name the {@code java} launcher binary, never the guest
   * program (the w301 {@code executablePath} {@code bad exit code (1)}
   * defect: the launcher stub {@code execv}s java in place, so the
   * kernel main executable is java while the guest's executable is
   * the packaged program JAR the launcher ran). The guest-truthful
   * answer is the same program JAR {@code JarMain} resolves for argv0,
   * in the {@code JarMain.resolveAppJar} precedence WITHOUT its
   * missing-file load refusal: explicit {@code -Dghcjvm.app.jar}, then
   * {@code GHC_JVM_APP_JAR}, then the {@code JarMain} code source.
   * {@link #guestExecutablePath} realpaths that candidate, so a
   * deleted executable answers {@code null} with {@code ENOENT}
   * published -- exactly the {@code executablePath} Haskell lane's
   * {@code isDoesNotExistError -> Nothing} catch, and the upstream
   * test's query-after-delete leg. {@link #writeExecutablePath} carries
   * the {@code _NSGetExecutablePath} C contract (needed size always
   * stored through the size cell; {@code -1} when the buffer is too
   * small or the path is gone) over the same resolution, for the
   * {@code PosixFdOps.executablePath} caller to delegate to: that
   * downcall leg stays the kernel answer until its owner wires this
   * guest resolution in, so no shipped lane changes meaning here.
   */
  /** Candidate guest executable JAR path, or {@code null} when unresolvable. */
  private static Path guestExecutableCandidate() {
    String named = System.getProperty(JarMain.APP_JAR_PROPERTY);
    if (named == null || named.isBlank()) {
      named = System.getenv(JarMain.APP_JAR_ENV);
    }
    if (named != null && !named.isBlank()) {
      try {
        return Path.of(named.trim());
      } catch (RuntimeException e) {
        return null;
      }
    }
    try {
      var source = JarMain.class.getProtectionDomain().getCodeSource();
      if (source == null || source.getLocation() == null) {
        return null;
      }
      return Path.of(source.getLocation().toURI());
    } catch (RuntimeException | java.net.URISyntaxException e) {
      return null;
    }
  }

  /**
   * The guest program's own executable path (see Note [Guest executable
   * path]): the realpath of the packaged program JAR, or {@code null}
   * with {@code ENOENT} published when that file is gone (deleted
   * while running), {@code EINVAL} when no candidate resolves.
   */
  public static String guestExecutablePath() {
    Path candidate = guestExecutableCandidate();
    if (candidate == null) {
      DeviceErrno.set(DeviceErrno.EINVAL);
      return null;
    }
    if (!candidate.isAbsolute()) {
      String live = getcwd();
      candidate = (live == null ? candidate : Path.of(live).resolve(candidate)).normalize();
    }
    return realpath(candidate.normalize().toString());
  }

  /**
   * {@code _NSGetExecutablePath}-contract writer over
   * {@link #guestExecutablePath}: {@code *sizePtr} receives the needed
   * capacity (path bytes + NUL) on every leg; {@code 0} copies the
   * NUL-terminated path into {@code buf}, {@code -1} when the buffer
   * is too small or the guest executable is gone. A capacity claiming
   * more than the buffer span refuses loudly, like the kernel leg.
   */
  public static int writeExecutablePath(Addr buf, Addr sizePtr) {
    if (buf == null || !(buf.owner instanceof NativeSegment bufSeg) || bufSeg.isClosed()) {
      throw new IllegalArgumentException("executablePath buffer must be a live NATIVE NativeSegment");
    }
    if (sizePtr == null || !(sizePtr.owner instanceof NativeSegment sizeSeg) || sizeSeg.isClosed()) {
      throw new IllegalArgumentException("executablePath size cell must be a live NATIVE NativeSegment");
    }
    java.lang.foreign.MemorySegment sizeMem = sizeSeg.segment();
    long capacity = sizeMem.get(java.lang.foreign.ValueLayout.JAVA_INT_UNALIGNED, sizePtr.token)
        & 0xffffffffL;
    long remaining = bufSeg.byteSize() - buf.token;
    if (remaining < 0 || capacity > remaining) {
      throw new IllegalStateException(
          "REFUSED: executablePath capacity " + capacity + " exceeds buffer span " + remaining);
    }
    String resolved = guestExecutablePath();
    if (resolved == null) {
      sizeMem.set(java.lang.foreign.ValueLayout.JAVA_INT_UNALIGNED, sizePtr.token, 0);
      return -1;
    }
    byte[] bytes = resolved.getBytes(StandardCharsets.UTF_8);
    long needed = (long) bytes.length + 1L;
    if (needed > Integer.MAX_VALUE) {
      sizeMem.set(java.lang.foreign.ValueLayout.JAVA_INT_UNALIGNED, sizePtr.token, 0);
      DeviceErrno.set(DeviceErrno.EINVAL);
      return -1;
    }
    sizeMem.set(java.lang.foreign.ValueLayout.JAVA_INT_UNALIGNED, sizePtr.token, (int) needed);
    if (capacity < needed) {
      return -1;
    }
    java.lang.foreign.MemorySegment bufMem = bufSeg.segment();
    for (int i = 0; i < bytes.length; i++) {
      bufMem.set(java.lang.foreign.ValueLayout.JAVA_BYTE, buf.token + i, bytes[i]);
    }
    bufMem.set(java.lang.foreign.ValueLayout.JAVA_BYTE, buf.token + bytes.length, (byte) 0);
    return 0;
  }

  /*
   * Note [W296 DName Environ Timestamp Paths]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Three refusal-census rows land here as pure-JDK/String legs (the
   * Addr-shaped twins live in PosixFdOps, the FFM identity legs in
   * PosixPidOps):
   *
   * <ul>
   * <li>{@code __hscore_d_name}: the Haskell dirent reader peeks the
   * entry name at {@code offsetof(struct dirent, d_name)} of the raw
   * readdir bytes. The offset is per-OS (21 Darwin, 19 Linux; see
   * {@link PosixLibcLookup#dNameOffsetFor} and the identical
   * {@code PosixOpenFlags} goldens) and this leg refuses loudly on an
   * unknown OS instead of answering a guessed offset.</li>
   * <li>{@code _NSGetEnviron} (Darwin) / {@code environ} (Linux): the
   * guest asks for the address of its environment table. The real
   * host table would expose the JVM's own environment and bypass the
   * guest overlay ({@code EnvOps} setenv/unsetenv writes), so the leg
   * answers the guest-visible snapshot table {@link EnvOps#environ()}
   * builds — the same {@code char**} shape both native spellings
   * return (NULL-terminated {@code "name=value"} entries the guest
   * walks until NULL). {@link PosixLibcLookup#environSymbolFor}
   * records which native spelling the host profile carries; the
   * answer is the overlay table on both, by design, exactly like the
   * existing {@code __hscore_environ} leg.</li>
   * <li>{@link #utimensatPath}/{@link #lutimesPath}: the
   * String-path, nanosecond-precision twins of {@link #utimePath}
   * (which stays millis + NOFOLLOW for its frozen callers). A
   * negative nanos argument omits that timestamp (the
   * {@code UTIME_OMIT} shape at this lane's granularity);
   * {@code followLinks=false} stamps the link itself (lutimes
   * semantics), true follows to the target (utimensat flag 0).</li>
   * </ul>
   */

  /**
   * {@code __hscore_d_name}: {@code offsetof(struct dirent, d_name)}
   * for this JVM's OS (21 Darwin, 19 Linux).
   *
   * @throws IllegalStateException on an unknown OS (no guessed offset)
   */
  public static int hscoreDName() {
    int offset = PosixLibcLookup.dNameOffsetFor(System.getProperty("os.name", ""));
    if (offset < 0) {
      throw new IllegalStateException(
          "REFUSED: DirectoryAndProcessOps.hscoreDName has no d_name offset for os.name="
              + System.getProperty("os.name", ""));
    }
    return offset;
  }

  /**
   * {@code _NSGetEnviron}/{@code environ}: the guest-visible
   * {@code char**} environment table (host snapshot merged with the
   * guest overlay, NULL-terminated). Delegates to
   * {@link EnvOps#environ()}; see Note [W296 DName Environ Timestamp
   * Paths] for why the overlay table answers on both profiles.
   *
   * @return the NATIVE {@code char**} table address
   */
  public static Addr nsGetEnviron() {
    return EnvOps.environ();
  }

  /**
   * Set access/modification times at nanosecond precision (epoch
   * nanos; either argument negative omits that timestamp).
   * {@code followLinks=false} stamps the path itself (lutimes
   * semantics, symlinks included); {@code true} stamps the target.
   * {@code 0} on success, {@code -1} with errno published fail-closed.
   */
  public static int utimensatPath(
      String path, long atimeNanos, long mtimeNanos, boolean followLinks) {
    Path p = checkedPath(path);
    if (p == null) {
      return fail(DeviceErrno.EINVAL);
    }
    boolean exists = followLinks
        ? Files.exists(p)
        : Files.exists(p, LinkOption.NOFOLLOW_LINKS);
    if (!exists) {
      return fail(ENOENT);
    }
    try {
      LinkOption[] opts =
          followLinks ? new LinkOption[0] : new LinkOption[] {LinkOption.NOFOLLOW_LINKS};
      BasicFileAttributeView view = Files.getFileAttributeView(p, BasicFileAttributeView.class, opts);
      if (view == null) {
        return fail(DeviceErrno.EIO);
      }
      FileTime atime =
          atimeNanos < 0L ? null : FileTime.from(atimeNanos, java.util.concurrent.TimeUnit.NANOSECONDS);
      FileTime mtime =
          mtimeNanos < 0L ? null : FileTime.from(mtimeNanos, java.util.concurrent.TimeUnit.NANOSECONDS);
      view.setTimes(mtime, atime, null);
      return 0;
    } catch (IOException | RuntimeException e) {
      return failWith(e);
    }
  }

  /**
   * {@code lutimes} String-path twin: stamps the link itself, never
   * its target. Delegates to {@link #utimensatPath} with
   * {@code followLinks=false}.
   */
  public static int lutimesPath(String path, long atimeNanos, long mtimeNanos) {
    return utimensatPath(path, atimeNanos, mtimeNanos, false);
  }
}
