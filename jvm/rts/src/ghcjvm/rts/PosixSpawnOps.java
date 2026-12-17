// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Exact {@code process-1.6.29.0} {@code runInteractiveProcess} leg
 * ({@code ccall unsafe static}, slot process59) over the real
 * {@link DirectoryAndProcessOps#spawnProcessFd(String[], String, int, int, int)}.
 *
 * <p>Pinned C contract ({@code cbits/posix/runProcess.c}, {@code include/runProcess.h}):
 * {@code ProcHandle runInteractiveProcess(char *const args[], char *cwd,
 * char **environment, int fdStdIn, int fdStdOut, int fdStdErr, int *pfdStdInput,
 * int *pfdStdOutput, int *pfdStdError, gid_t *childGroup, uid_t *childUser,
 * int flags, char **failed_doing)}. {@code *failed_doing} is cleared first;
 * stream fds are resolved stdin, stdout, stderr in that order ({@code -1} =
 * create a pipe and publish the parent end through the out slot on success,
 * {@code -2} = close the handle, otherwise dup that fd); on failure the
 * answer is {@code -1} with {@code *failed_doing} naming the failed step and
 * {@code errno} published for the Haskell {@code throwErrno} readback.
 *
 * <p>Supported exactly over {@code spawnProcessFdFlags}: a null-terminated
 * argv array of checked C-string spans, a nullable cwd C string, the
 * pinned flag bits {@code RUN_PROCESS_IN_CLOSE_FDS} (0x1),
 * {@code RUN_PROCESS_IN_NEW_GROUP} (0x2), {@code RUN_PROCESS_DETACHED}
 * (0x4, a no-op on POSIX), {@code RUN_PROCESS_NEW_SESSION} (0x8),
 * {@code RUN_PROCESS_NEW_CONSOLE} (0x10, a no-op on POSIX) and
 * {@code RESET_INT_QUIT_HANDLERS} (0x20; the spawn leg resets every
 * caught disposition, a superset of the pinned INT/QUIT reset, so
 * {@code system}/{@code rawSystem} delegate-ctlc spawns land here),
 * null child group/user pointers, {@code -1} pipe streams (created here
 * with {@code O_CLOEXEC} ends, the child end dup2'd by the spawn leg
 * and closed in the parent afterwards), {@code -2} close streams
 * (the child stream is closed after every dup2 action), and
 * {@code >= 0} dup streams passed through untouched (caller keeps
 * ownership). The close-fds bit (0x1, pinned default clear) is
 * threaded to the spawn leg: set, every enumerated fd {@code >= 3}
 * is closed in the child after the stdio actions; clear, only
 * recorded non-CLOEXEC guest fds are inherited and every other
 * enumerated fd (host-only, internal pipes, CLOEXEC) is closed.
 *
 * <p>Environment transfer follows the pinned C contract exactly:
 * a null {@code environment} pointer inherits the guest environment (the
 * {@code spawnProcessFd} null-env leg), while a non-null array -- including
 * one that is empty on entry -- REPLACES it. The array is read here as
 * checked C-string spans and split at the first {@code '='} into the
 * explicit map handed to
 * {@code DirectoryAndProcessOps.spawnProcessFdFlags(argv, cwd, in, out, err, env, group, session)};
 * its posix path passes that map as the {@code envp} array to
 * {@code posix_spawnp} and its fallback clears the builder environment
 * first, so an explicit env (empty or custom) never inherits a host or
 * guest variable. The whole array is validated before any pipe is created
 * or child spawned: an entry with no {@code '='} or an empty name, or a
 * repeated name (which a map cannot represent without silently dropping
 * an entry the C caller supplied), refuses loudly with {@code REFUSED}.
 *
 * <p>Refused fail-closed with a C-style {@code -1}, never silently dropped:
 * flag bits outside the pinned six, and non-null child group/user
 * pointers (no setgid/setuid lever in the spawn leg). Malformed spans
 * (non-native or unterminated argv/environment
 * array, unterminated or oversized C strings, unwritable out/failed-doing
 * cells, out-of-int32 lanes) refuse loudly with {@code REFUSED} before any
 * spawn, like the sibling {@code Posix*Ops} legs; the retired
 * {@code MallocOps} intercept mapped {@code -2} to {@code /dev/null} and
 * ignored flags, both rejected here as observable miscompilations.
 *
 * <p>Bounds mirror the retired intercept: at most {@value #MAX_ARGV}
 * argv entries and {@value #MAX_ENV_ENTRIES} environment entries; each
 * C string is bounded by {@link CStringOps}.
 */
public final class PosixSpawnOps {
  private PosixSpawnOps() {}

  private static final int MAX_ARGV = 4096;
  private static final int MAX_ENV_ENTRIES = 4096;

  private static final NativeSegment MSG_FLAGS = message("runInteractiveProcess: unsupported flags");
  private static final NativeSegment MSG_GROUP = message("runInteractiveProcess: child group/user unsupported");
  private static final NativeSegment MSG_FD = message("runInteractiveProcess: bad fd");
  private static final NativeSegment MSG_EMPTY = message("runInteractiveProcess: empty argv");
  // Bare failed-step name for the shared-spawn failure only, per the C
  // contract above: the Haskell caller composes its IOException
  // location as "<fun>: <failed_doing>", so this cell carries the
  // operation name only (as MSG_PIPE does), never a prefixed sentence,
  // and a failed spawn of a missing program must read "exec" here so
  // the composed location is "rawSystem: exec: ...". Every non-exec
  // failure keeps its own exact cell above (MSG_EMPTY, MSG_PIPE, ...);
  // no shared "spawn failed" sentence is published from this leg.
  // Limitation: the shared spawn leg answers only handle+errno, so an
  // invalid cwd (validateSpawn ENOENT/ENOTDIR, or a child addchdir
  // failure reported as the posix_spawnp rc) is indistinguishable here
  // from a missing program and also publishes "exec"; the pinned C
  // contract labels those "chdir" (fork leg) / "posix_spawnp"
  // (posix_spawn leg). errno is preserved exactly either way;
  // separating the label needs a step discriminator from
  // DirectoryAndProcessOps, outside this cell split.
  private static final NativeSegment MSG_EXEC = message("exec");
  private static final NativeSegment MSG_PIPE = message("pipe");

  private static NativeSegment message(String text) {
    byte[] bytes = (text + "\0").getBytes(StandardCharsets.UTF_8);
    NativeSegment seg = new NativeSegment(bytes.length);
    for (int i = 0; i < bytes.length; i++) {
      seg.setByte(i, bytes[i]);
    }
    return seg;
  }

  private static boolean isCNull(Addr a) {
    return a == null || (a.profile() == Addr.Profile.PURE && a.token == 0L);
  }

  private static IllegalStateException refused(String detail) {
    return new IllegalStateException("REFUSED: " + detail);
  }

  /**
   * {@code runInteractiveProcess} with the pinned 13-operand shape (the
   * trailing {@code RealWorld#} state token is consumed by the lowering,
   * never reaching this leg). The three stream fds and {@code flags} ride
   * the {@code int32} long lanes.
   *
   * @return the spawn handle as {@code int32} (the {@code DirectoryAndProcessOps}
   *     handle, which the {@code terminateProcess} / {@code getProcessExitCode}
   *     legs already consume on the same lane), or {@code -1} with
   *     {@code *failedDoing} and the errno cell published
   */
  public static int runInteractiveProcess(
      Addr argv, Addr cwd, Addr environment,
      long fdStdIn, long fdStdOut, long fdStdErr,
      Addr pfdStdInput, Addr pfdStdOutput, Addr pfdStdError,
      Addr childGroup, Addr childUser,
      long flags, Addr failedDoing) {
    writableSpan(failedDoing, 8L, "runInteractiveProcess failedDoing");
    NativePointerStoreOps.writeAddrOff(failedDoing, 0L, Addr.nullAddr());
    if (!isCNull(childGroup) || !isCNull(childUser)) {
      return fail(failedDoing, MSG_GROUP, DeviceErrno.EINVAL);
    }
    int iflags = checkedInt32(flags, "runInteractiveProcess flags");
    // Pinned processFlags.h bits: CLOSE_FDS 0x1, NEW_GROUP 0x2,
    // DETACHED 0x4 (no-op on POSIX), NEW_SESSION 0x8, NEW_CONSOLE 0x10
    // (no-op on POSIX), RESET_INT_QUIT 0x20. delegate_ctlc (system /
    // rawSystem / callCommand) always sets 0x20, so refusing every
    // nonzero word broke all spellings beyond plain proc/shell.
    if ((iflags & ~0x3f) != 0) {
      return fail(failedDoing, MSG_FLAGS, DeviceErrno.EINVAL);
    }
    boolean closeFds = (iflags & 0x01) != 0;
    boolean newGroup = (iflags & 0x02) != 0;
    boolean newSession = (iflags & 0x08) != 0;
    int[] in = {
        checkedInt32(fdStdIn, "runInteractiveProcess fdStdIn"),
        checkedInt32(fdStdOut, "runInteractiveProcess fdStdOut"),
        checkedInt32(fdStdErr, "runInteractiveProcess fdStdErr")};
    if (in[0] < -2 || in[1] < -2 || in[2] < -2) {
      return fail(failedDoing, MSG_FD, DeviceErrno.EBADF);
    }
    List<String> argvList = readArgv(argv);
    if (argvList.isEmpty()) {
      return fail(failedDoing, MSG_EMPTY, DeviceErrno.EINVAL);
    }
    // Explicit-environment transfer: null pointer inherits (null map),
    // a non-null array -- empty included -- replaces exactly. Validated
    // whole here, before any pipe or spawn below.
    Map<String, String> envMap = isCNull(environment) ? null : readEnv(environment);
    String cwdText = isCNull(cwd) ? null : CStringOps.decodeCString(cwd);
    Addr[] outs = {pfdStdInput, pfdStdOutput, pfdStdError};
    NativeSegment[] outSegs = new NativeSegment[3];
    for (int s = 0; s < 3; s++) {
      if (in[s] == -1) {
        outSegs[s] = writableSpan(outs[s], 4L, "runInteractiveProcess pfdStd slot " + s);
      }
    }
    // Pipe creation is native-only: refuse before any syscall in a pure
    // run (the pipe2 binder enforces the same gate). A stream shape with
    // no -1 fd needs no pipe and keeps the pure spawn leg untouched.
    if ((in[0] == -1 || in[1] == -1 || in[2] == -1) && !PosixFdOps.isNativeProfile()) {
      throw refused("runInteractiveProcess pipe creation requires the native profile");
    }
    int[] child = in.clone();
    for (int s = 0; s < 3; s++) {
      if (child[s] == -2) {
        child[s] = DirectoryAndProcessOps.STDIO_CLOSE;
      }
    }
    int[] parent = {-1, -1, -1};
    List<NativeSegment> pairs = new ArrayList<>();
    List<Integer> childEnds = new ArrayList<>();
    // Both ends of every pipe created below are internal spawn
    // mechanics, never guest inheritance: threaded to the spawn leg
    // so close_fds=False closes the raw >=3 aliases (child end after
    // its dup2, parent end outright) instead of inheriting them.
    // Incarnation-captured at pipe creation: the spawn leg
    // revalidates under the lifecycle lock, so a number closed
    // and reused in the gap is not misclassified as internal.
    java.util.Map<Integer, Long> internalFds = new java.util.HashMap<>();
    long handle = DirectoryAndProcessOps.INVALID_HANDLE;
    int spawnErrno = DeviceErrno.EIO;
    // W311: parent ends are owned by this call until they are published
    // into the caller's out slots below. The finally closes every
    // unpublished parent end, so every exit path -- pipe failure, spawn
    // failure, and refusal throws out of the spawn/publish steps alike --
    // releases them exactly once (previously the throw paths leaked them;
    // only child ends were closed in the finally).
    boolean published = false;
    try {
      for (int s = 0; s < 3; s++) {
        if (in[s] != -1) {
          continue;
        }
        NativeSegment pair = new NativeSegment(8L);
        pairs.add(pair);
        if (PosixFdOps.pipe2(pair.addr(0L), PosixFdOps.oCloexec()) != 0) {
          int e = DeviceErrno.get();
          return fail(failedDoing, MSG_PIPE, e != 0 ? e : DeviceErrno.EIO);
        }
        int readEnd = pair.getInt(0L);
        int writeEnd = pair.getInt(4L);
        child[s] = s == 0 ? readEnd : writeEnd;
        parent[s] = s == 0 ? writeEnd : readEnd;
        childEnds.add(child[s]);
        internalFds.put(Integer.valueOf(readEnd),
            Long.valueOf(PosixFdTable.incarnationOf(readEnd)));
        internalFds.put(Integer.valueOf(writeEnd),
            Long.valueOf(PosixFdTable.incarnationOf(writeEnd)));
      }
      handle = DirectoryAndProcessOps.spawnProcessFdFlags(
          argvList.toArray(new String[0]), cwdText, child[0], child[1], child[2], envMap,
          newGroup, newSession, closeFds, internalFds);
      spawnErrno = DeviceErrno.get();
      if (handle == DirectoryAndProcessOps.INVALID_HANDLE) {
        DeviceErrno.set(spawnErrno != 0 ? spawnErrno : DeviceErrno.EIO);
        return fail(failedDoing, MSG_EXEC, DeviceErrno.get());
      }
      if (handle <= 0L || handle > Integer.MAX_VALUE) {
        throw refused("runInteractiveProcess spawn handle out of int32 lane: " + handle);
      }
      for (int s = 0; s < 3; s++) {
        if (parent[s] >= 0) {
          outSegs[s].setInt(outs[s].token, parent[s]);
        }
      }
      published = true;
      return (int) handle;
    } finally {
      int keepErrno = DeviceErrno.get();
      if (!published) {
        for (int s = 0; s < 3; s++) {
          if (parent[s] >= 0) {
            PosixFdOps.close(parent[s]);
          }
        }
      }
      for (int fd : childEnds) {
        PosixFdOps.close(fd);
      }
      for (NativeSegment pair : pairs) {
        pair.close();
      }
      DeviceErrno.set(keepErrno);
    }
  }

  private static int fail(Addr failedDoing, NativeSegment msg, int errno) {
    NativePointerStoreOps.writeAddrOff(failedDoing, 0L, msg.addr(0));
    DeviceErrno.set(errno);
    return -1;
  }

  private static int checkedInt32(long lane, String what) {
    if (lane != (int) lane) {
      throw refused(what + " out of int32 lane: " + lane);
    }
    return (int) lane;
  }

  /** Writable native span of {@code bytes} at {@code a}, refusing loudly before any access. */
  private static NativeSegment writableSpan(Addr a, long bytes, String what) {
    if (a == null) {
      throw refused(what + " with null Addr");
    }
    if (a.profile() != Addr.Profile.NATIVE) {
      throw refused(what + " needs a native Addr, have " + a.profile());
    }
    if (!(a.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw refused(what + " owner closed or missing");
    }
    long base = a.token;
    long extent = seg.byteSize();
    if (base < 0 || base > extent - bytes) {
      throw refused(what + " span [" + base + ",+" + bytes + ") outside 0.." + extent);
    }
    if (seg.segment().isReadOnly()) {
      throw refused(what + " target is read-only");
    }
    a.refuseIfLiftedIntersect(what, base, bytes);
    return seg;
  }

  /** Null-terminated C-string array at {@code argv}, each element span-checked via {@link Addr#readAddrOff}. */
  private static List<String> readArgv(Addr argv) {
    if (argv == null) {
      throw refused("runInteractiveProcess argv with null Addr");
    }
    if (argv.profile() != Addr.Profile.NATIVE) {
      throw refused("runInteractiveProcess argv needs a native Addr array, have " + argv.profile());
    }
    if (!(argv.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw refused("runInteractiveProcess argv owner closed or missing");
    }
    List<String> out = new ArrayList<>();
    // Only complete, registered pointer cells may be read. Refuse a missing
    // terminator here, before readAddrOff would step past the array.
    if (argv.token < 0 || argv.token > seg.byteSize()) {
      throw refused("runInteractiveProcess argv offset outside span");
    }
    long cells = (seg.byteSize() - argv.token) / Long.BYTES;
    for (int i = 0; i < cells && i < MAX_ARGV; i++) {
      Addr elem = argv.readAddrOff(i);
      if (isCNull(elem)) {
        return out;
      }
      out.add(CStringOps.decodeCString(elem));
    }
    throw refused("runInteractiveProcess argv has no in-span terminator within " + MAX_ARGV + " entries");
  }

  /**
   * Explicit environment array at {@code environment}: null-terminated
   * checked C strings, each split at the first {@code '='} (the value may
   * be empty or contain further {@code '='}). Pointer verification mirrors
   * {@link #readArgv}: native profile, open owner segment, complete
   * registered cells via {@link Addr#readAddrOff}. An entry with no
   * {@code '='} or an empty name, or a repeated name, refuses loudly
   * before any spawn. An array whose first cell is null answers the
   * empty map, which the spawn leg passes on as a non-null explicit
   * environment -- never as inheritance.
   */
  private static Map<String, String> readEnv(Addr environment) {
    if (environment == null) {
      throw refused("runInteractiveProcess environment with null Addr");
    }
    if (environment.profile() != Addr.Profile.NATIVE) {
      throw refused("runInteractiveProcess environment needs a native Addr array, have "
          + environment.profile());
    }
    if (!(environment.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw refused("runInteractiveProcess environment owner closed or missing");
    }
    if (environment.token < 0 || environment.token > seg.byteSize()) {
      throw refused("runInteractiveProcess environment offset outside span");
    }
    Map<String, String> out = new LinkedHashMap<>();
    long cells = (seg.byteSize() - environment.token) / Long.BYTES;
    for (int i = 0; i < cells && i < MAX_ENV_ENTRIES; i++) {
      Addr elem = environment.readAddrOff(i);
      if (isCNull(elem)) {
        return out;
      }
      String entry = CStringOps.decodeCString(elem);
      int eq = entry.indexOf('=');
      if (eq <= 0) {
        throw refused("runInteractiveProcess environment entry " + i
            + " has no '=' or has an empty name");
      }
      String name = entry.substring(0, eq);
      if (out.putIfAbsent(name, entry.substring(eq + 1)) != null) {
        throw refused("runInteractiveProcess environment entry " + i
            + " repeats name '" + name + "'");
      }
    }
    throw refused("runInteractiveProcess environment has no in-span terminator within "
        + MAX_ENV_ENTRIES + " entries");
  }
}
