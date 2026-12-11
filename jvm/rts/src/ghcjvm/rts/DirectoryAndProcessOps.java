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

  /** Exit status learned by a wait/poll, keyed by spawn handle. */
  private static final ConcurrentMap<Long, Integer> EXIT_CACHE =
      new ConcurrentHashMap<>();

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
  private static ProcessBuilder builderOrNull(String[] argv, String cwd) {
    return builderOrNull(argv, cwd, null);
  }

  /*
   * Note [Process env and cwd edges]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A null env inherits the parent environment (the historic legs);
   * a non-null env REPLACES it (the System.Process CreateProcess
   * `env = Just [...]` shape), validated whole before any spawn so a
   * malformed entry (null/empty key, '=' or NUL in a key, null or NUL
   * in a value) refuses closed with no partial child. A relative cwd
   * resolves against the LIVE getcwd() (see getcwd), never the JDK's
   * cached startup directory, so a child validated here is the child
   * that runs there even after a native chdir.
   */
  private static ProcessBuilder builderOrNull(
      String[] argv, String cwd, Map<String, String> env) {
    Objects.requireNonNull(argv, "argv");
    for (String a : argv) {
      Objects.requireNonNull(a, "argv element");
      if (a.indexOf('\0') >= 0) {
        return null;
      }
    }
    if (argv.length == 0 || argv[0].isEmpty()) {
      return null;
    }
    if (env != null) {
      for (Map.Entry<String, String> e : env.entrySet()) {
        String k = e.getKey();
        String v = e.getValue();
        if (k == null || k.isEmpty() || k.indexOf('=') >= 0 || k.indexOf('\0') >= 0
            || v == null || v.indexOf('\0') >= 0) {
          return null;
        }
      }
    }
    ProcessBuilder pb = new ProcessBuilder(argv.clone());
    if (env != null) {
      pb.environment().clear();
      pb.environment().putAll(env);
    }
    if (cwd != null && !cwd.isEmpty()) {
      Path dir = checkedPath(cwd);
      if (dir == null) {
        return null;
      }
      if (!dir.isAbsolute()) {
        String live = getcwd();
        if (live != null) {
          dir = Paths.get(live).resolve(dir).normalize();
        }
      }
      if (!Files.isDirectory(dir)) {
        return null;
      }
      pb.directory(dir.toFile());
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
      PROCS.put(handle, proc);
      return handle;
    } catch (IOException | RuntimeException e) {
      return INVALID_HANDLE;
    }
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
      PROCS.put(handle, proc);
      return handle;
    } catch (IOException | RuntimeException e) {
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
   * fd {@code -1} inherits that stream. Redirection goes through
   * {@code /dev/fd/<fd>}, which duplicates the descriptor into the
   * child; an fd that is not open fails the spawn closed with
   * {@link #INVALID_HANDLE}, as does any fd {@code < -1}. The caller
   * keeps ownership of every fd and closes its own copies.
   *
   * @throws NullPointerException when {@code argv} or any element is null
   */
  public static long spawnProcessFd(String[] argv, String cwd,
                                    int stdinFd, int stdoutFd, int stderrFd) {
    ProcessBuilder pb = builderOrNull(argv, cwd);
    if (pb == null || stdinFd < -1 || stdoutFd < -1 || stderrFd < -1) {
      return INVALID_HANDLE;
    }
    // w277-s3c: refuse a closed redirect fd before any spawn attempt
    // (F_GETFD fails only on a genuinely closed descriptor); the caller
    // keeps ownership of valid fds, which are never closed here.
    if ((stdinFd >= 0 && PosixFdOps.fcntlRead(stdinFd, PosixFdOps.fcntlGetfd()) < 0)
        || (stdoutFd >= 0 && PosixFdOps.fcntlRead(stdoutFd, PosixFdOps.fcntlGetfd()) < 0)
        || (stderrFd >= 0 && PosixFdOps.fcntlRead(stderrFd, PosixFdOps.fcntlGetfd()) < 0)) {
      return INVALID_HANDLE;
    }
    if (stdinFd >= 0) {
      pb.redirectInput(new File("/dev/fd/" + stdinFd));
    }
    if (stdoutFd >= 0) {
      pb.redirectOutput(new File("/dev/fd/" + stdoutFd));
    }
    if (stderrFd >= 0) {
      pb.redirectError(new File("/dev/fd/" + stderrFd));
    }
    return startHandle(pb);
  }

  /**
   * Normalize a Java {@link Process} exit value to the native-GHC
   * {@code ExitFailure} convention (w282): Java encodes death by signal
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
    return seen != null ? seen : normalized;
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
    if (handle <= 0) {
      return OP_FAILED;
    }
    Integer cached = EXIT_CACHE.get(handle);
    if (cached != null) {
      return cached;
    }
    Process proc = PROCS.get(handle);
    if (proc == null) {
      return OP_FAILED;
    }
    if (proc.isAlive()) {
      return PROCESS_RUNNING;
    }
    try {
      return cacheExit(handle, proc.exitValue());
    } catch (IllegalThreadStateException e) {
      return PROCESS_RUNNING;
    } catch (RuntimeException e) {
      return OP_FAILED;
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
      return OP_FAILED;
    }
    Integer cached = EXIT_CACHE.get(handle);
    if (cached != null) {
      return cached;
    }
    Process proc = PROCS.get(handle);
    if (proc == null) {
      return OP_FAILED;
    }
    try {
      return cacheExit(handle, proc.waitFor());
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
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
      return OP_FAILED;
    }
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

  /** OS pid of a spawned handle, or {@code -1} for negative/unknown. */
  public static long getProcessPid(long handle) {
    if (handle <= 0) {
      return INVALID_HANDLE;
    }
    Process proc = PROCS.get(handle);
    if (proc == null) {
      return INVALID_HANDLE;
    }
    try {
      long pid = proc.pid();
      return pid > 0 ? pid : INVALID_HANDLE;
    } catch (RuntimeException e) {
      return INVALID_HANDLE;
    }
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
    if (pid <= 0 || pid > Integer.MAX_VALUE || GETPGID == null) {
      return INVALID_HANDLE;
    }
    try {
      int pgid = (int) GETPGID.invokeExact((int) pid);
      return pgid > 0 ? pgid : INVALID_HANDLE;
    } catch (Throwable e) {
      if (e instanceof InterruptedException) {
        Thread.currentThread().interrupt();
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
