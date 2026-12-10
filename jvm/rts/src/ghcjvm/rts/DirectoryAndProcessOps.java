// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.IOException;
import java.nio.file.DirectoryStream;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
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
  private static final ConcurrentMap<Long, Process> PROCS =
      new ConcurrentHashMap<>();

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

  /**
   * Create a single directory. Returns {@code 0} on success,
   * {@code -1} when the path is empty, traverses, already exists,
   * or cannot be created.
   */
  public static int mkdir(String path) {
    Path p = checkedPath(path);
    if (p == null) {
      return OP_FAILED;
    }
    try {
      Files.createDirectory(p);
      return 0;
    } catch (IOException | RuntimeException e) {
      return OP_FAILED;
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
      return OP_FAILED;
    }
    try {
      if (!Files.isDirectory(p)) {
        return OP_FAILED;
      }
      Files.delete(p);
      return 0;
    } catch (IOException | RuntimeException e) {
      return OP_FAILED;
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
      return OP_FAILED;
    }
    try {
      Files.move(src, dst);
      return 0;
    } catch (IOException | RuntimeException e) {
      return OP_FAILED;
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
      DeviceErrno.set(DeviceErrno.EINVAL);
      return OP_FAILED;
    }
    try {
      if (Files.isDirectory(p, LinkOption.NOFOLLOW_LINKS)) {
        DeviceErrno.set(21); // EISDIR
        return OP_FAILED;
      }
      if (!Files.exists(p, LinkOption.NOFOLLOW_LINKS)) {
        DeviceErrno.set(2); // ENOENT
        return OP_FAILED;
      }
      Files.delete(p);
      return 0;
    } catch (java.nio.file.NoSuchFileException e) {
      DeviceErrno.set(2);
      return OP_FAILED;
    } catch (java.nio.file.AccessDeniedException e) {
      DeviceErrno.set(13); // EACCES
      return OP_FAILED;
    } catch (java.nio.file.DirectoryNotEmptyException e) {
      DeviceErrno.set(39); // ENOTEMPTY
      return OP_FAILED;
    } catch (IOException | RuntimeException e) {
      DeviceErrno.set(DeviceErrno.EIO);
      return OP_FAILED;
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

  /**
   * Read the {@link FileStatus} of {@code path}, following symlinks.
   * The {@code unix} attribute view supplies device/inode/mode/link
   * count/owner/group/times where the platform supports it; elsewhere
   * the basic view supplies size/times/type with {@code -1}/{@code 0}
   * sentinels for the missing numeric fields. Never throws on a bad
   * path: every refusal answers {@code null}.
   */
  public static FileStatus fileStatus(String path) {
    Path p = checkedPath(path);
    if (p == null) {
      return null;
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
      return null;
    }
    try {
      return p.toRealPath().toString();
    } catch (IOException | RuntimeException e) {
      return null;
    }
  }

  /** Current working directory, or {@code null} if unreadable. */
  public static String getcwd() {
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
      return INVALID_HANDLE;
    }
    try {
      if (!Files.isDirectory(p)) {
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
    return DIRS.remove(fd) != null ? 0 : OP_FAILED;
  }

  /**
   * Spawn {@code argv[0]} as a child process with stdio discarded.
   * {@code cwd} is {@code null}/empty for inherit, otherwise it must
   * be a traversal-free existing directory. Returns a handle
   * {@code > 0}, or {@code -1} on refusal.
   *
   * @throws NullPointerException when {@code argv} or any element is null
   */
  public static long spawnProcess(String[] argv, String cwd) {
    Objects.requireNonNull(argv, "argv");
    for (String a : argv) {
      Objects.requireNonNull(a, "argv element");
    }
    if (argv.length == 0) {
      return INVALID_HANDLE;
    }
    try {
      ProcessBuilder pb = new ProcessBuilder(argv.clone());
      pb.redirectOutput(ProcessBuilder.Redirect.DISCARD);
      pb.redirectError(ProcessBuilder.Redirect.DISCARD);
      if (cwd != null && !cwd.isEmpty()) {
        Path dir = checkedPath(cwd);
        if (dir == null || !Files.isDirectory(dir)) {
          return INVALID_HANDLE;
        }
        pb.directory(dir.toFile());
      }
      Process proc = pb.start();
      try {
        proc.getOutputStream().close();
      } catch (IOException e) {
        // Child already exited or closed stdin; its stdin reads EOF.
      }
      long handle = NEXT_HANDLE.getAndIncrement();
      PROCS.put(handle, proc);
      return handle;
    } catch (IOException | RuntimeException e) {
      return INVALID_HANDLE;
    }
  }

  /**
   * Block until the process exits and report its exit code,
   * or {@code -1} for an unknown handle (including a directory
   * handle) or an interrupted wait.
   */
  public static int waitForProcessExitCode(long handle) {
    Process proc = PROCS.get(handle);
    if (proc == null) {
      return OP_FAILED;
    }
    try {
      return proc.waitFor();
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      return OP_FAILED;
    }
  }

  /**
   * Ask the process to terminate. Returns {@code 0} when the
   * signal was delivered, {@code -1} for an unknown handle
   * (including a directory handle).
   */
  public static int terminateProcess(long handle) {
    Process proc = PROCS.get(handle);
    if (proc == null) {
      return OP_FAILED;
    }
    try {
      proc.destroy();
      return 0;
    } catch (RuntimeException e) {
      return OP_FAILED;
    }
  }

  /** Hard-link {@code from} to {@code to}; {@code 0}/{@code -1} fail-closed. */
  public static int linkPath(String from, String to) {
    Path src = checkedPath(from);
    Path dst = checkedPath(to);
    if (src == null || dst == null) {
      return OP_FAILED;
    }
    try {
      Files.createLink(dst, src);
      return 0;
    } catch (IOException | RuntimeException e) {
      return OP_FAILED;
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
      return OP_FAILED;
    }
    try {
      Files.createSymbolicLink(dst, Paths.get(target));
      return 0;
    } catch (IOException | RuntimeException e) {
      return OP_FAILED;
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
      return OP_FAILED;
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
      return OP_FAILED;
    }
  }

  /**
   * {@code access(2)} probe: {@code mode} bits {@code F_OK=0, R_OK=4,
   * W_OK=2, X_OK=1}; {@code 0} when every requested bit holds on an
   * existing path, else {@code -1} (unknown bits refuse).
   */
  public static int accessPath(String path, int mode) {
    Path p = checkedPath(path);
    if (p == null || (mode & ~7) != 0 || !Files.exists(p, LinkOption.NOFOLLOW_LINKS)) {
      return OP_FAILED;
    }
    if ((mode & 4) != 0 && !Files.isReadable(p)) {
      return OP_FAILED;
    }
    if ((mode & 2) != 0 && !Files.isWritable(p)) {
      return OP_FAILED;
    }
    if ((mode & 1) != 0 && !Files.isExecutable(p)) {
      return OP_FAILED;
    }
    return 0;
  }

  /**
   * Set access/modification times (epoch millis; either may be
   * {@code -1} to leave unchanged); {@code 0}/{@code -1} fail-closed.
   */
  public static int utimePath(String path, long atimeMillis, long mtimeMillis) {
    Path p = checkedPath(path);
    if (p == null || (!Files.exists(p, LinkOption.NOFOLLOW_LINKS))) {
      return OP_FAILED;
    }
    try {
      BasicFileAttributeView view =
          Files.getFileAttributeView(p, BasicFileAttributeView.class, LinkOption.NOFOLLOW_LINKS);
      if (view == null) {
        return OP_FAILED;
      }
      FileTime atime = atimeMillis < 0 ? null : FileTime.fromMillis(atimeMillis);
      FileTime mtime = mtimeMillis < 0 ? null : FileTime.fromMillis(mtimeMillis);
      view.setTimes(mtime, atime, null);
      return 0;
    } catch (IOException | RuntimeException e) {
      return OP_FAILED;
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
    if (p == null || MKFIFO == null || mode < 0 || (mode & ~07777) != 0) {
      return OP_FAILED;
    }
    try (var arena = java.lang.foreign.Arena.ofConfined()) {
      java.lang.foreign.MemorySegment seg = arena.allocateFrom(path, StandardCharsets.UTF_8);
      int r = (int) MKFIFO.invokeExact(seg, mode);
      return r;
    } catch (Throwable e) {
      if (e instanceof InterruptedException) {
        Thread.currentThread().interrupt();
      }
      return OP_FAILED;
    }
  }

  /** {@code 1} alive, {@code 0} exited, {@code -1} unknown handle. */
  public static int processAlive(long handle) {
    Process proc = PROCS.get(handle);
    if (proc == null) {
      return OP_FAILED;
    }
    return proc.isAlive() ? 1 : 0;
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
}
