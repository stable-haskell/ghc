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
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

/**
 * Exact pinned {@code __hsunix_execvpe} leg (slot execjava64, Goal 0037):
 * {@code ccall unsafe static __hsunix_execvpe :: CString -> Ptr CString ->
 * Ptr CString -> IO CInt} (unix-2.8.8.0 {@code System.Posix.Process.Internals},
 * JSTG {@code [addr,addr,addr] -> [int32]}, state token filtered by the
 * lowering). The C contract (unix-2.8.8.0 {@code cbits/execvpe.c}) is
 * {@code execvpe(name, argv, envp)} semantics: search {@code PATH} when
 * {@code name} contains no slash, otherwise {@code execve} it directly,
 * always with the caller's {@code envp} as the complete environment;
 * success never returns (the process image is replaced), failure returns
 * {@code -1} with {@code errno} published for the pinned
 * {@code throwErrnoPathIfMinus1_} readback. No spawn approximation exists
 * here: {@code ProcessBuilder} / {@code posix_spawn} would keep this PID
 * and merge signal death into an exit status, violating the
 * never-returns-on-success contract; likewise {@link Reexec} is a
 * launcher-only self-image restart, not a guest {@code execvpe}.
 *
 * <p>Binding is real C FFM over {@link PosixLibcLookup#candidates()} with
 * errno capture (the {@link PosixPendingOps} discipline; no
 * {@code defaultLookup}, no JNI, no {@code Unsafe}). On both profiles,
 * whenever the provider exports {@code execve}, the leg is libc
 * {@code execve} driven through the pinned {@code cbits/execvpe.c}
 * fallback algorithm itself ({@code HAVE_EXECVPE} absent branch; on
 * Darwin that branch is the live one, as libSystem exports no
 * {@code execvpe}): slash names go straight to {@code execve}; bare
 * names iterate the {@code PATH} elements (empty element means
 * {@code "."}), remembering {@code EACCES}, continuing on
 * {@code ENOTDIR}/{@code ENOENT}, retrying {@code ETXTBSY} up to three
 * times with a one-second sleep each, falling back to {@code /bin/sh}
 * on {@code ENOEXEC}, and stopping at any other errno; after the loop
 * {@code errno} is {@code EACCES} if seen, else the last captured
 * errno, else {@code ENOENT}. The search {@code PATH} is the
 * guest-visible inherited {@code PATH} -- {@link EnvOps#snapshotForChild()}
 * semantics (guest overlay over the host snapshot, guest tombstones
 * removed), the RTS translation of the pinned fallback's
 * {@code getenv("PATH")}, because guest {@code setenv}/{@code unsetenv}
 * never mutate libc {@code environ}. The explicit replacement
 * {@code envp} is the new image's complete environment only; it never
 * supplies the search {@code PATH}. That is why the libc
 * {@code execvpe} leg is not used for bare names on Linux either: it
 * would consult libc {@code environ} (or {@code envp}), never the
 * guest-visible environment; a provider exporting {@code execvpe}
 * without {@code execve} keeps that direct leg as its only leg. When
 * the guest-visible {@code PATH} is unset, the pinned
 * {@code HAVE_CONFSTR} default applies: {@code ":"} (current
 * directory) prepended to the platform {@code confstr(_CS_PATH)}
 * default ({@code /usr/bin:/bin} on Darwin,
 * {@code /bin:/usr/bin} on Linux).
 *
 * <p>Guest data handling is copy-first: the path, every argv/envp string,
 * and both pointer arrays are validated and copied into confined-arena
 * segments before any downcall, so no guest pointer reaches libc, guest
 * mutation during the call cannot smuggle unvalidated bytes, and only
 * validated guest bytes (never host environ) become the new image's
 * environment. Malformed spans (null Addr, C-null path/array, pure
 * nonzero pointer, closed owner, unterminated/oversized string, array
 * with no in-span terminator within the bounds) refuse loudly with
 * {@code REFUSED} before any syscall and leave the errno cell untouched;
 * an empty argv or empty path answers the C-style {@code -1} with
 * {@code EINVAL}/{@code ENOENT} published. On failure the captured errno
 * is published exactly; on success the call never returns (the new image
 * runs in place, under the same OS sandbox/fd table this process
 * already holds). Before the downcall, C stdio and the Java launcher
 * streams are flushed ({@link Main#flushLauncherOutput()}) so buffered
 * output is not lost across the replacement -- the {@code Reexec.exec}
 * precedent. The default pure profile refuses loudly; only the native
 * profile (explicit operator/program selection via
 * {@link #selectNativeProfile()}) can reach a downcall, and the downcall
 * only fires on an explicit guest {@code execvpe} invocation.
 *
 * <p>Slot execmore66 adds the remaining pinned {@code executeFile} legs
 * over the same providers (unix-2.8.8.0 {@code System.Posix.Process}):
 * {@link #execve(Addr, Addr, Addr)} {@code int execve(const char *,
 * char *const [], char *const [])} (explicit {@code envp}, never a
 * {@code PATH} search, no {@code /bin/sh} {@code ENOEXEC} leg -- the
 * kernel answer is returned verbatim); {@link #execv(Addr, Addr)}
 * {@code int execv(const char *, char *const [])} and
 * {@link #execvp(Addr, Addr)} {@code int execvp(const char *,
 * char *const [])}, which inherit the guest {@link EnvOps} snapshot
 * ({@link EnvOps#snapshotForChild()}: host snapshot filtered by guest
 * tombstones plus the guest overlay) as the complete environment --
 * never a raw host environ bypass -- and, for {@code execvp}, search
 * only that snapshot's {@code PATH} (absent there -- guest-unset --
 * means the platform {@code confstr(_CS_PATH)} default path alone,
 * the native {@code execvp} unset form, with no host {@code getenv}
 * fallback beyond the snapshot itself) through the same pinned
 * {@code execve} search used above. Guest argv is
 * copied, never mutated, on every leg; success replaces the image in
 * place exactly as for {@code execvpe}, and failure publishes the
 * captured errno. All legs refuse loudly in the pure profile.
 */
public final class PosixExecOps {
  private PosixExecOps() {}

  /** Frozen logical symbol names, in preference order. */
  private static final List<String> TABLE = List.of("execvpe", "execve");

  private static final String SYM_EXECVPE = "execvpe";
  private static final String SYM_EXECVE = "execve";

  static final int MAX_ARGV = 4096;
  static final int MAX_ENV_ENTRIES = 4096;
  static final int MAX_PATH_ELEMENTS = 4096;

  /** Hard bound on copied C-string bytes, mirroring {@link CStringOps}. */
  static final long MAX_STRING_BYTES = 65536L;

  private static final int ENOENT = 2;
  private static final int EACCES = 13;
  private static final int ENOTDIR = 20;
  private static final int ENOEXEC = 8;
  private static final int ETXTBSY = 26;

  private static final StructLayout CAPTURE_LAYOUT = Linker.Option.captureStateLayout();

  private static final ThreadLocal<MemorySegment> ERRNO_STATE =
      ThreadLocal.withInitial(() -> Arena.ofAuto().allocate(CAPTURE_LAYOUT));

  private static final long ERRNO_OFF =
      CAPTURE_LAYOUT.byteOffset(MemoryLayout.PathElement.groupElement("errno"));

  // Note [Exec signal reset (W303)]
  // A successful execve replaces this image, so the reset performed here
  // is never undone on that path (it never returns). A failed exec must
  // leave the calling guest's signal state bit-identical, so close()
  // restores the exact prior mask and every RTS-recorded SIG_IGN
  // disposition it reset. Only dispositions recorded in
  // SignalHandlerStore as STG_SIG_IGN are reset: a guest SIG_IGN set
  // behind the store's back keeps plain POSIX exec semantics (SIG_IGN
  // survives execve), and caught handlers are reset by the kernel
  // itself. The blocked mask reset matters because the executing Java
  // thread's pthread mask is JVM-owned state, not the guest mask the
  // new image should inherit (exec_signals: the child must observe an
  // empty mask and no RTS-ignored signals). When either native signal
  // profile is unselected the reset is inert (isActive() == false) and
  // the exec legs keep their prior behaviour exactly.
  static final class ExecSignalReset implements AutoCloseable {
    private final List<int[]> ignoredReset = new ArrayList<>();
    private NativeSegment emptySet;
    private NativeSegment oldSet;
    private boolean active;
    private boolean closed;

    boolean isActive() {
      return active;
    }

    @Override
    public void close() {
      if (closed || !active) {
        closed = true;
        return;
      }
      closed = true;
      active = false;
      try {
        PosixTermOps.sigprocmask(PosixTermOps.sigSetmask(), oldSet.addr(0), null);
      } catch (RuntimeException ignoredRestoreMask) {
        // Best-effort restore on the failure path: a refused restore
        // must not mask the exec errno the caller is about to publish.
      }
      for (int[] entry : ignoredReset) {
        try {
          PosixSignalOps.restoreDisposition(
              entry[0], PosixSignalOps.KIND_IGN, entry[1]);
        } catch (RuntimeException ignoredRestoreDisp) {
          // As above: never mask the exec outcome with a restore fault.
        }
      }
      ignoredReset.clear();
      closeSegments();
    }

    private void closeSegments() {
      if (emptySet != null) {
        emptySet.close();
        emptySet = null;
      }
      if (oldSet != null) {
        oldSet.close();
        oldSet = null;
      }
    }
  }

  /**
   * Snapshot mask + RTS-recorded {@code SIG_IGN} dispositions, then clear
   * the mask and reset those dispositions to {@code SIG_DFL} for the new
   * image. Inert when either signal profile is unselected. The caller
   * closes the reset on every returned (failed-exec) path.
   */
  static ExecSignalReset prepareSignalsForExec() {
    ExecSignalReset reset = new ExecSignalReset();
    if (!PosixSignalOps.isNativeProfile() || !PosixTermOps.isNativeProfile()) {
      reset.closed = true;
      return reset;
    }
    int bytes = PosixTermOps.sigsetBytes();
    reset.emptySet = new NativeSegment(bytes);
    reset.oldSet = new NativeSegment(bytes);
    Addr emptyAddr = reset.emptySet.addr(0);
    Addr oldAddr = reset.oldSet.addr(0);
    if (PosixTermOps.sigemptyset(emptyAddr) != 0
        || PosixTermOps.sigprocmask(PosixTermOps.sigBlock(), emptyAddr, oldAddr) != 0) {
      reset.closeSegments();
      reset.closed = true;
      throw refused("exec signal-mask snapshot failed");
    }
    reset.active = true;
    try {
      for (int sig : SignalHandlerStore.signiWithSpi(SignalHandlerStore.STG_SIG_IGN)) {
        int[] described = PosixSignalOps.describe(sig);
        if (described[0] == PosixSignalOps.KIND_IGN) {
          PosixSignalOps.restoreDisposition(sig, PosixSignalOps.KIND_DFL, 0);
          reset.ignoredReset.add(new int[] {sig, described[1]});
        }
      }
      if (PosixTermOps.sigprocmask(PosixTermOps.sigSetmask(), emptyAddr, null) != 0) {
        throw refused("exec signal-mask clear failed");
      }
    } catch (RuntimeException failure) {
      reset.close();
      throw failure;
    }
    return reset;
  }

  private static final class Binding {
    final MemorySegment execvpeAddr; // null when the provider lacks it (Darwin fallback)
    final MemorySegment execveAddr;  // null only when the provider lacks execve
    final String library;
    final Object handleLock = new Object();
    volatile MethodHandle execvpeHandle;
    volatile MethodHandle execveHandle;

    Binding(MemorySegment execvpeAddr, MemorySegment execveAddr, String library) {
      this.execvpeAddr = execvpeAddr;
      this.execveAddr = execveAddr;
      this.library = library;
    }
  }

  private record StringArray(MemorySegment array, List<MemorySegment> elements) {}

  private static final Object SELECT_LOCK = new Object();

  private static volatile Binding nativeBinding;

  /** Published frozen symbol view. Pure metadata. Package-private. */
  static List<String> symbolTable() {
    return TABLE;
  }

  /** True once {@link #selectNativeProfile()} has succeeded. Package-private. */
  static boolean isNativeProfile() {
    return nativeBinding != null;
  }

  /** Fail-closed native-access gate, before any library load. Package-private. */
  static void requireNativeAccess() {
    if (!PosixExecOps.class.getModule().isNativeAccessEnabled()) {
      throw new IllegalStateException(
          "REFUSED: PosixExecOps requires JVM native access for this module"
              + " (--enable-native-access=ALL-UNNAMED); refusing to bind libc"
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
    return requireBinding("boundLibrary").library;
  }

  /** True when the bound provider exports {@code execvpe} directly. Package-private. */
  static boolean usesExecvpe() {
    return requireBinding("usesExecvpe").execvpeAddr != null;
  }

  private static Binding requireBinding(String facade) {
    if (nativeBinding == null && PosixFdOps.isNativeProfile()) selectNativeProfile();
    Binding binding = nativeBinding;
    if (binding == null) {
      throw new IllegalStateException(
          "REFUSED: PosixExecOps." + facade + " requires the native profile;"
              + " pure profile has no libc binding");
    }
    return binding;
  }

  /**
   * {@code __hsunix_execvpe}: {@code int execvpe(const char *name,
   * char *const argv[], char *const envp[])}. Replaces the process image
   * on success (never returns); on failure returns {@code -1} with the
   * captured errno published in the {@link DeviceErrno} cell. All guest
   * strings/arrays are validated and copied before the downcall;
   * malformed guest spans refuse loudly before any syscall.
   */
  public static int execvpe(Addr path, Addr argv, Addr envp) {
    Binding binding = requireBinding("execvpe");
    byte[] name = readCStringBytes(path, "execvpe path");
    List<byte[]> argvBytes = readStringArray(argv, MAX_ARGV, "execvpe argv");
    List<byte[]> envBytes = readStringArray(envp, MAX_ENV_ENTRIES, "execvpe envp");
    if (argvBytes.isEmpty()) {
      DeviceErrno.set(DeviceErrno.EINVAL);
      return -1;
    }
    if (name.length == 0) {
      DeviceErrno.set(ENOENT);
      return -1;
    }
    // Buffered stdio/output must survive a successful replacement; a
    // failed exec simply continues with the streams already flushed.
    Main.flushLauncherOutput();
    MemorySegment state = ERRNO_STATE.get();
    int rc = -1;
    ExecSignalReset sigReset = prepareSignalsForExec();
    try {
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment nameSeg = copyCString(arena, name);
      StringArray argvCopy = copyStringArray(arena, argvBytes);
      StringArray envCopy = copyStringArray(arena, envBytes);
      if (binding.execveAddr != null) {
        // Pinned fallback search on both profiles: the search PATH is
        // the guest-visible inherited PATH, never envp's PATH (envp is
        // the new image's environment only); see guestSearchPath.
        // Only the unix package fallback prepends cwd on an unset PATH.
        // In particular, never introduce it on Linux with libc execvpe.
        rc = execveSearch(binding, state, arena, name, argvCopy, envCopy.array(),
            binding.execvpeAddr == null);
      } else {
        rc = invokeExec(binding, true, state, nameSeg, argvCopy.array(), envCopy.array());
      }
    }
    } finally {
      sigReset.close();
    }
    if (rc == -2) {
      rc = -1; // terminal /bin/sh leg sentinel from execveCandidate
    }
    // Only a failed exec reaches here; success replaced the image.
    int captured = state.get(ValueLayout.JAVA_INT, ERRNO_OFF);
    DeviceErrno.set(rc == -1 && captured != 0 ? captured : DeviceErrno.EIO);
    return rc;
  }

  /**
   * {@code execve}: {@code int execve(const char *path, char *const
   * argv[], char *const envp[])}. The explicit {@code path} is handed
   * to the kernel verbatim -- never a {@code PATH} search, whatever
   * {@code envp} carries -- and the explicit {@code envp} is the
   * complete environment. Success never returns; failure returns
   * {@code -1} with the captured errno published, exactly as
   * {@link #execvpe}. No {@code ENOEXEC} {@code /bin/sh} leg exists
   * here: that fallback belongs to the {@code vp} search legs only.
   */
  public static int execve(Addr path, Addr argv, Addr envp) {
    Binding binding = requireExecve("execve");
    byte[] name = readCStringBytes(path, "execve path");
    List<byte[]> argvBytes = readStringArray(argv, MAX_ARGV, "execve argv");
    List<byte[]> envBytes = readStringArray(envp, MAX_ENV_ENTRIES, "execve envp");
    if (argvBytes.isEmpty()) {
      DeviceErrno.set(DeviceErrno.EINVAL);
      return -1;
    }
    if (name.length == 0) {
      DeviceErrno.set(ENOENT);
      return -1;
    }
    return execDirect(binding, name, argvBytes, envBytes);
  }

  /**
   * {@code execv}: {@code int execv(const char *path, char *const
   * argv[])}. Like {@link #execve} with no {@code PATH} search, but the
   * environment is the guest {@link EnvOps} snapshot
   * ({@link EnvOps#snapshotForChild()}), never a raw host environ, so
   * guest tombstones and overlay values are exactly what the new image
   * inherits. Relative paths resolve against the process cwd only.
   */
  public static int execv(Addr path, Addr argv) {
    Binding binding = requireExecve("execv");
    byte[] name = readCStringBytes(path, "execv path");
    List<byte[]> argvBytes = readStringArray(argv, MAX_ARGV, "execv argv");
    if (argvBytes.isEmpty()) {
      DeviceErrno.set(DeviceErrno.EINVAL);
      return -1;
    }
    if (name.length == 0) {
      DeviceErrno.set(ENOENT);
      return -1;
    }
    return execDirect(binding, name, argvBytes, guestSnapshotBytes());
  }

  /**
   * {@code execvp}: {@code int execvp(const char *file, char *const
   * argv[])}. Slash-bearing names go straight to {@code execve}; bare
   * names search only the guest snapshot's {@code PATH} (see the
   * {@code guestSearchPath} helper; guest-unset answers the platform
   * default path alone, the native {@code execvp} unset form), driven
   * through the pinned {@code execve} search above, with the guest
   * snapshot as the complete environment. Guest argv is copied once
   * and never mutated across candidates; success never returns,
   * failure publishes errno.
   */
  public static int execvp(Addr path, Addr argv) {
    Binding binding = requireExecve("execvp");
    byte[] name = readCStringBytes(path, "execvp path");
    List<byte[]> argvBytes = readStringArray(argv, MAX_ARGV, "execvp argv");
    if (argvBytes.isEmpty()) {
      DeviceErrno.set(DeviceErrno.EINVAL);
      return -1;
    }
    if (name.length == 0) {
      DeviceErrno.set(ENOENT);
      return -1;
    }
    List<byte[]> envBytes = guestSnapshotBytes();
    Main.flushLauncherOutput();
    MemorySegment state = ERRNO_STATE.get();
    int rc = -1;
    ExecSignalReset sigReset = prepareSignalsForExec();
    try {
      try (Arena arena = Arena.ofConfined()) {
        StringArray argvCopy = copyStringArray(arena, argvBytes);
        StringArray envCopy = copyStringArray(arena, envBytes);
        rc = execveSearch(binding, state, arena, name, argvCopy, envCopy.array(), false);
      }
    } finally {
      sigReset.close();
    }
    return finishExec(rc, state);
  }

  /** Native binding that also exports {@code execve}; fail closed otherwise. */
  private static Binding requireExecve(String facade) {
    Binding binding = requireBinding(facade);
    if (binding.execveAddr == null) {
      throw refused(facade + " needs an execve-exporting provider; bound library "
          + binding.library + " lacks execve");
    }
    return binding;
  }

  /** Direct single-{@code execve} leg shared by {@code execve}/{@code execv}. */
  private static int execDirect(Binding binding, byte[] name,
      List<byte[]> argvBytes, List<byte[]> envBytes) {
    Main.flushLauncherOutput();
    MemorySegment state = ERRNO_STATE.get();
    int rc = -1;
    ExecSignalReset sigReset = prepareSignalsForExec();
    try {
      try (Arena arena = Arena.ofConfined()) {
        MemorySegment nameSeg = copyCString(arena, name);
        StringArray argvCopy = copyStringArray(arena, argvBytes);
        StringArray envCopy = copyStringArray(arena, envBytes);
        rc = invokeExec(binding, false, state, nameSeg, argvCopy.array(), envCopy.array());
      }
    } finally {
      sigReset.close();
    }
    return finishExec(rc, state);
  }

  /** Publish the captured errno for a returned (failed) exec, as {@code execvpe}. */
  private static int finishExec(int rc, MemorySegment state) {
    if (rc == -2) {
      rc = -1; // terminal /bin/sh leg sentinel from execveCandidate
    }
    // Only a failed exec reaches here; success replaced the image.
    int captured = state.get(ValueLayout.JAVA_INT, ERRNO_OFF);
    DeviceErrno.set(rc == -1 && captured != 0 ? captured : DeviceErrno.EIO);
    return rc;
  }

  /**
   * The guest {@link EnvOps} snapshot as raw {@code name=value} bytes:
   * the exact environment {@code execv}/{@code execvp} inherit. Entries
   * over the copied-string cap refuse before any syscall, matching the
   * guest-{@code envp} bound on the explicit legs.
   */
  private static List<byte[]> guestSnapshotBytes() {
    Map<String, String> snapshot = EnvOps.snapshotForChild();
    List<byte[]> out = new ArrayList<>(snapshot.size());
    for (Map.Entry<String, String> e : snapshot.entrySet()) {
      byte[] entry = (e.getKey() + "=" + e.getValue()).getBytes(StandardCharsets.UTF_8);
      if (entry.length > MAX_STRING_BYTES) {
        throw refused("guest environment entry for '" + e.getKey() + "' exceeds "
            + MAX_STRING_BYTES + " bytes");
      }
      out.add(entry);
    }
    return out;
  }

  // ---- pinned cbits/execvpe.c fallback (Darwin without libSystem execvpe) ----

  private static int execveSearch(Binding binding, MemorySegment state, Arena arena,
      byte[] name, StringArray argvCopy,
      MemorySegment envSeg, boolean pinnedForm) {
    if (indexOfByte(name, (byte) '/') >= 0) {
      int rc = execveCandidate(binding, state, arena, name, argvCopy, envSeg);
      return rc == -2 ? -1 : rc;
    }
    List<byte[]> elements = splitPath(guestSearchPath(pinnedForm));
    if (elements.size() > MAX_PATH_ELEMENTS) {
      throw refused("execvpe PATH has " + elements.size() + " elements, over the "
          + MAX_PATH_ELEMENTS + " bound");
    }
    boolean sawEacces = false;
    int lastErrno = 0;
    for (byte[] element : elements) {
      byte[] dir = element.length == 0 ? new byte[] {'.'} : element;
      byte[] candidate = joinPath(dir, name);
      int rc = execveCandidate(binding, state, arena, candidate, argvCopy, envSeg);
      if (rc == -2) {
        return -1; // pinned ENOEXEC leg: goto done with the /bin/sh errno
      }
      if (rc == 0) {
        return 0; // unreachable unless a non-execve provider returned success
      }
      int e = state.get(ValueLayout.JAVA_INT, ERRNO_OFF);
      lastErrno = e;
      switch (e) {
        case EACCES -> sawEacces = true;
        case ENOTDIR, ENOENT -> { /* continue searching */ }
        default -> {
          return -1; // pinned goto done
        }
      }
    }
    if (sawEacces) {
      state.set(ValueLayout.JAVA_INT, ERRNO_OFF, EACCES);
    } else if (lastErrno == 0) {
      state.set(ValueLayout.JAVA_INT, ERRNO_OFF, ENOENT);
    }
    return -1;
  }

  /**
   * One {@code execve(candidate, argv, envp)} attempt with the pinned
   * retry legs: {@code ETXTBSY} retries the same candidate up to three
   * times ({@code sleep(++etxtbsy)} seconds each); {@code ENOEXEC} falls
   * back to {@code /bin/sh} with {@code argv} shifted by one and the
   * candidate as its first script argument, terminally. Returns the C
   * result ({@code -1} on every observable path here; a successful exec
   * never returns) with the captured errno left in {@code state}.
   */
  private static int execveCandidate(Binding binding, MemorySegment state, Arena arena,
      byte[] candidateBytes, StringArray argvCopy, MemorySegment envSeg) {
    MemorySegment candidate = copyCString(arena, candidateBytes);
    int etxtbsy = 0;
    for (;;) {
      int rc = invokeExec(binding, false, state, candidate, argvCopy.array(), envSeg);
      int e = state.get(ValueLayout.JAVA_INT, ERRNO_OFF);
      if (rc != -1 || e != ETXTBSY || etxtbsy >= 3) {
        if (rc == -1 && e == ENOEXEC) {
          int shRc = execveViaSh(binding, state, arena, candidate, argvCopy, envSeg);
          return shRc == -1 ? -2 : shRc; // -2: terminal leg, errno in state
        }
        return rc;
      }
      etxtbsy++;
      try {
        Thread.sleep(1000L * etxtbsy);
      } catch (InterruptedException interrupted) {
        Thread.currentThread().interrupt();
        state.set(ValueLayout.JAVA_INT, ERRNO_OFF, DeviceErrno.EINTR);
        return -1;
      }
    }
  }

  /** Pinned {@code ENOEXEC} leg: {@code execve("/bin/sh", {"sh", bp, argv[1..]}, envp)}. */
  private static int execveViaSh(Binding binding, MemorySegment state, Arena arena,
      MemorySegment candidate, StringArray argvCopy, MemorySegment envSeg) {
    List<MemorySegment> elems = argvCopy.elements();
    MemorySegment shArgv = arena.allocate((elems.size() + 2L) * Long.BYTES, Long.BYTES);
    shArgv.set(ValueLayout.ADDRESS, 0L, copyCString(arena, new byte[] {'s', 'h'}));
    shArgv.set(ValueLayout.ADDRESS, Long.BYTES, candidate);
    for (int i = 1; i < elems.size(); i++) {
      shArgv.set(ValueLayout.ADDRESS, (long) (i + 1) * Long.BYTES, elems.get(i));
    }
    shArgv.set(ValueLayout.ADDRESS, (long) (elems.size() + 1) * Long.BYTES, MemorySegment.NULL);
    MemorySegment sh = copyCString(arena, "/bin/sh".getBytes(StandardCharsets.UTF_8));
    return invokeExec(binding, false, state, sh, shArgv, envSeg);
  }

  /**
   * The bare-name search PATH for both search legs: the guest-visible
   * inherited {@code PATH} ({@link EnvOps#snapshotForChild()} -- guest
   * overlay over the host snapshot, guest tombstones removed), which
   * is this RTS's {@code getenv("PATH")}; the explicit replacement
   * {@code envp} never supplies it. When the guest-visible {@code PATH}
   * is unset, {@code pinnedForm} (the {@code execvpe} fallback leg)
   * answers {@code ":"} prepended to the {@code confstr(_CS_PATH)}
   * default, exactly as pinned {@code cbits/execvpe.c}; the
   * {@code execvp} leg answers that default path alone, the native
   * libc {@code execvp} unset form (no leading empty element).
   */
  private static byte[] guestSearchPath(boolean pinnedForm) {
    String inherited = EnvOps.snapshotForChild().get("PATH");
    if (inherited != null) {
      return inherited.getBytes(StandardCharsets.UTF_8);
    }
    byte[] def = defaultPathBytes();
    if (!pinnedForm) {
      return def;
    }
    byte[] out = new byte[def.length + 1];
    out[0] = (byte) ':';
    System.arraycopy(def, 0, out, 1, def.length);
    return out;
  }

  /**
   * The platform {@code confstr(_CS_PATH)} default search path:
   * {@code /usr/bin:/bin} on Darwin (SDK {@code _PATH_DEFPATH}),
   * {@code /bin:/usr/bin} on Linux (glibc {@code _CS_PATH}). Any other
   * OS refuses: no provider binds there, so this is unreachable in
   * practice and fails closed rather than guessing a default.
   */
  private static byte[] defaultPathBytes() {
    String os = System.getProperty("os.name", "");
    if (PosixLibcLookup.isDarwinOs(os)) {
      return "/usr/bin:/bin".getBytes(StandardCharsets.UTF_8);
    }
    if (PosixLibcLookup.isLinuxOs(os)) {
      return "/bin:/usr/bin".getBytes(StandardCharsets.UTF_8);
    }
    throw refused("PATH unset and no confstr(_CS_PATH) default pinned for os.name=" + os);
  }

  /** Split on {@code ':'} preserving empty elements (pinned SHELL-path rule). */
  private static List<byte[]> splitPath(byte[] path) {
    List<byte[]> out = new ArrayList<>();
    int start = 0;
    for (int i = 0; i <= path.length; i++) {
      if (i == path.length || path[i] == ':') {
        byte[] element = new byte[i - start];
        System.arraycopy(path, start, element, 0, element.length);
        out.add(element);
        start = i + 1;
      }
    }
    return out;
  }

  private static byte[] joinPath(byte[] dir, byte[] name) {
    byte[] candidate = new byte[dir.length + 1 + name.length];
    System.arraycopy(dir, 0, candidate, 0, dir.length);
    candidate[dir.length] = (byte) '/';
    System.arraycopy(name, 0, candidate, dir.length + 1, name.length);
    return candidate;
  }

  private static int indexOfByte(byte[] bytes, byte sought) {
    for (int i = 0; i < bytes.length; i++) {
      if (bytes[i] == sought) {
        return i;
      }
    }
    return -1;
  }

  // ---- FFM binding (PosixPendingOps discipline) ----

  @SuppressWarnings("restricted")
  private static Binding bind() {
    List<String> candidates = PosixLibcLookup.candidates();
    if (candidates.isEmpty()) {
      throw new IllegalStateException(
          "REFUSED: PosixExecOps has no pinned libc provider for os.name="
              + System.getProperty("os.name", ""));
    }
    String failure = "";
    for (String path : candidates) {
      SymbolLookup lookup;
      try {
        lookup = SymbolLookup.libraryLookup(path, Arena.global());
      } catch (IllegalCallerException e) {
        throw new IllegalStateException(
            "REFUSED: PosixExecOps native-profile selection denied: JVM native"
                + " access is not enabled for this module: " + e, e);
      } catch (RuntimeException e) {
        failure += " [" + path + ": " + e + "]";
        continue;
      }
      MemorySegment execvpeAddr = findSymbol(lookup, SYM_EXECVPE, path);
      MemorySegment execveAddr = findSymbol(lookup, SYM_EXECVE, path);
      // Either leg suffices: with execve the execvpe search runs the
      // pinned fallback above (guest-PATH semantics, slot execpath68);
      // with execvpe alone only its direct leg remains. Keep execve
      // whenever exported: execv/execvp/execve (execmore66) reuse it.
      if (execvpeAddr != null || execveAddr != null) {
        return new Binding(execvpeAddr, execveAddr, path);
      }
      failure += " [" + path + ": missing execvpe and execve]";
    }
    throw new IllegalStateException(
        "PosixExecOps native-profile selection failed: no frozen provider resolved a"
            + " usable exec leg:" + failure);
  }

  private static MemorySegment findSymbol(SymbolLookup lookup, String name, String path) {
    try {
      return lookup.find(name).orElse(null);
    } catch (RuntimeException e) {
      throw new IllegalStateException(
          "PosixExecOps symbol lookup failed: " + path + "#" + name + ": " + e, e);
    }
  }

  private static final FunctionDescriptor EXEC_DESCRIPTOR = FunctionDescriptor.of(
      ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.ADDRESS, ValueLayout.ADDRESS);

  @SuppressWarnings("restricted")
  private static MethodHandle handle(Binding binding, boolean execvpeLeg) {
    MethodHandle h = execvpeLeg ? binding.execvpeHandle : binding.execveHandle;
    if (h != null) {
      return h;
    }
    synchronized (binding.handleLock) {
      h = execvpeLeg ? binding.execvpeHandle : binding.execveHandle;
      if (h == null) {
        MemorySegment symbol = execvpeLeg ? binding.execvpeAddr : binding.execveAddr;
        String name = execvpeLeg ? SYM_EXECVPE : SYM_EXECVE;
        try {
          h = Linker.nativeLinker().downcallHandle(symbol, EXEC_DESCRIPTOR,
              Linker.Option.captureCallState("errno"));
        } catch (IllegalCallerException e) {
          throw new IllegalStateException(
              "REFUSED: PosixExecOps native-profile selection denied while linking "
                  + name + ": " + e, e);
        } catch (RuntimeException e) {
          throw new IllegalStateException(
              "PosixExecOps downcall linking failed: " + name + ": " + e, e);
        }
        if (execvpeLeg) {
          binding.execvpeHandle = h;
        } else {
          binding.execveHandle = h;
        }
      }
      return h;
    }
  }

  private static int invokeExec(Binding binding, boolean execvpeLeg, MemorySegment state,
      MemorySegment name, MemorySegment argv, MemorySegment envp) {
    MethodHandle h = handle(binding, execvpeLeg);
    String symbol = execvpeLeg ? SYM_EXECVPE : SYM_EXECVE;
    try {
      return (int) h.invokeExact(state, name, argv, envp);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      state.set(ValueLayout.JAVA_INT, ERRNO_OFF, DeviceErrno.EINTR);
      return -1;
    } catch (Throwable t) {
      throw new IllegalStateException(
          "PosixExecOps downcall failed: " + symbol + ": " + t, t);
    }
  }

  // ---- validated guest copies ----

  private static MemorySegment copyCString(Arena arena, byte[] bytes) {
    MemorySegment seg = arena.allocate(bytes.length + 1L, 1L);
    for (int i = 0; i < bytes.length; i++) {
      seg.set(ValueLayout.JAVA_BYTE, i, bytes[i]);
    }
    seg.set(ValueLayout.JAVA_BYTE, bytes.length, (byte) 0);
    return seg;
  }

  private static StringArray copyStringArray(Arena arena, List<byte[]> strings) {
    List<MemorySegment> elements = new ArrayList<>(strings.size());
    for (byte[] s : strings) {
      elements.add(copyCString(arena, s));
    }
    MemorySegment array = arena.allocate((strings.size() + 1L) * Long.BYTES, Long.BYTES);
    for (int i = 0; i < elements.size(); i++) {
      array.set(ValueLayout.ADDRESS, (long) i * Long.BYTES, elements.get(i));
    }
    array.set(ValueLayout.ADDRESS, (long) strings.size() * Long.BYTES, MemorySegment.NULL);
    return new StringArray(array, elements);
  }

  private static IllegalStateException refused(String detail) {
    return new IllegalStateException("REFUSED: PosixExecOps." + detail);
  }

  private static boolean isCNull(Addr a) {
    return a == null || (a.profile() == Addr.Profile.PURE && a.token == 0L);
  }

  private static NativeSegment segOf(Addr a, String what) {
    if (a.profile() != Addr.Profile.NATIVE) {
      throw refused(what + " needs a native Addr, have " + a.profile());
    }
    if (!(a.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw refused(what + " owner closed or missing");
    }
    return seg;
  }

  /** Null-terminated guest pointer array; every element copied as raw bytes. */
  private static List<byte[]> readStringArray(Addr array, int max, String what) {
    if (array == null || isCNull(array)) {
      throw refused(what + " array pointer is null");
    }
    NativeSegment seg = segOf(array, what);
    if (array.token < 0 || array.token > seg.byteSize()) {
      throw refused(what + " array offset outside span");
    }
    long cells = (seg.byteSize() - array.token) / Long.BYTES;
    List<byte[]> out = new ArrayList<>();
    for (int i = 0; i < cells && i < max; i++) {
      Addr elem = array.readAddrOff(i);
      if (isCNull(elem)) {
        return out;
      }
      out.add(readCStringBytes(elem, what + "[" + i + "]"));
    }
    throw refused(what + " has no in-span terminator within " + max + " entries");
  }

  /**
   * Raw bytes of the NUL-terminated C string at {@code a} (STATIC virtual
   * NUL at payload end, NATIVE in-span NUL with per-byte lifted-cell
   * refusal), bounded by {@value #MAX_STRING_BYTES}. No decoding: exec
   * arguments are bytes, and a UTF-8 round trip could alter them.
   */
  private static byte[] readCStringBytes(Addr a, String what) {
    if (a == null || isCNull(a)) {
      throw refused(what + " is a null Addr");
    }
    if (a.profile() == Addr.Profile.STATIC) {
      if (!(a.owner instanceof byte[] payload)) {
        throw refused(what + " with malformed STATIC owner");
      }
      long start = a.token;
      if (start < 0 || start > payload.length) {
        throw refused(what + " offset outside STATIC span");
      }
      long remaining = payload.length - start;
      long len = 0;
      while (len < remaining && payload[(int) (start + len)] != 0) {
        len++;
        if (len > MAX_STRING_BYTES) {
          throw refused(what + " exceeds " + MAX_STRING_BYTES + " bytes");
        }
      }
      byte[] out = new byte[(int) len];
      System.arraycopy(payload, (int) start, out, 0, (int) len);
      return out;
    }
    NativeSegment seg = segOf(a, what);
    long start = a.token;
    long size = seg.byteSize();
    if (start < 0 || start > size) {
      throw refused(what + " offset outside span");
    }
    long len = 0;
    for (;;) {
      if (len > MAX_STRING_BYTES || start + len >= size) {
        throw refused(what + " has no in-span NUL within " + MAX_STRING_BYTES + " bytes");
      }
      long at = start + len;
      a.refuseIfLiftedIntersect(what, at, 1);
      if (seg.getByte(at) == 0) {
        break;
      }
      len++;
    }
    byte[] out = new byte[(int) len];
    for (long i = 0; i < len; i++) {
      long at = start + i;
      a.refuseIfLiftedIntersect(what, at, 1);
      out[(int) i] = seg.getByte(at);
    }
    return out;
  }
}
