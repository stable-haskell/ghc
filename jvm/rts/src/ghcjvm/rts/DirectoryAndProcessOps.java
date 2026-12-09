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
   * Delete a file. Returns {@code 0} on success, {@code -1} when
   * the path is empty, traverses, missing, or cannot be deleted
   * (directories refuse here; use {@link #rmdir}).
   */
  public static int unlinkPath(String path) {
    Path p = checkedPath(path);
    if (p == null) {
      return OP_FAILED;
    }
    try {
      if (!Files.isRegularFile(p)) {
        return OP_FAILED;
      }
      Files.delete(p);
      return 0;
    } catch (IOException | RuntimeException e) {
      return OP_FAILED;
    }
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
}
