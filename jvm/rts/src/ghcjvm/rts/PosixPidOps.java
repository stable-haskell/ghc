// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Pure-JDK leg for the pinned {@code getpid} foreign operation
 * (W262-01).
 *
 * <p>GHC 9.14 {@code GHC.Internal.System.Posix.Internals} declares
 * {@code foreign import ccall unsafe "getpid" c_getpid :: IO CPid}
 * ({@code CPid} is {@code CInt} on the pinned Unix profile), so the
 * JSTG foreign op reaches the compiler as {@code (void#) -> int32}.
 * The native call never blocks, touches no errno cell, and needs no
 * downcall: the answer is the current process id, which the JDK
 * exposes without any unsafe or native-API surface through {@link
 * ProcessHandle#current()} {@code .pid()}.
 *
 * <p>Fail closed: a non-positive pid, or one that does not fit the
 * {@code int32} lane ({@code CPid}/{@code CInt}), raises {@link
 * IllegalStateException} instead of truncating or returning a bogus
 * {@code 0}/{@code -1} that callers could mistake for a real pid.
 */
public final class PosixPidOps {
  private PosixPidOps() {}

  /** Current process id as a positive {@code int32}. */
  public static int getpid() {
    long pid = ProcessHandle.current().pid();
    if (pid <= 0L || pid > Integer.MAX_VALUE) {
      throw new IllegalStateException(
          "REFUSED: PosixPidOps.getpid pid does not fit a positive int32: " + pid);
    }
    return (int) pid;
  }

  /**
   * Parent process id leg for the pinned {@code getppid} foreign op
   * ({@code c_getppid :: IO CPid}, the {@link #getpid} sibling):
   * same pure-JDK shape, no downcall and no errno cell (POSIX
   * {@code getppid} has no failure return). {@code ProcessHandle}
   * reports the parent the kernel reparented to, so an orphaned
   * process reads pid 1 (init) exactly as libc does; an absent
   * parent handle is pid 1 itself, whose libc {@code getppid}
   * legitimately reads 0, so the absent case reads 0 (never a
   * fabricated 1). Fail closed above the {@code int32}
   * {@code CPid} lane, never narrowing.
   */
  public static int getppid() {
    long ppid = ProcessHandle.current().parent().map(ProcessHandle::pid).orElse(0L);
    if (ppid < 0L || ppid > Integer.MAX_VALUE) {
      throw new IllegalStateException(
          "REFUSED: PosixPidOps.getppid ppid does not fit a positive int32: " + ppid);
    }
    return (int) ppid;
  }

  /**
   * {@code ENOSYS} on this host ABI: 78 on Darwin, 38 on Linux
   * (selected from {@code os.name} like {@link #waitOptionBitsFor}).
   */
  public static final int ENOSYS =
      enosysFor(System.getProperty("os.name", ""));

  /**
   * The host {@code ENOSYS} value for an {@code os.name} probe string:
   * Darwin ({@code Mac}/{@code Darwin}) selects 78, everything else
   * (the pinned Linux profile) 38. Package seam for hermetic unit
   * assertion, mirroring {@link #waitOptionBitsFor(String)}.
   */
  static int enosysFor(String osName) {
    if (osName == null) {
      throw new IllegalArgumentException("osName must be non-null");
    }
    String lower = osName.toLowerCase(java.util.Locale.ROOT);
    boolean darwin = lower.contains("mac") || lower.contains("darwin");
    return darwin ? 78 : 38;
  }

  /**
   * {@code fork()} leg for the pinned {@code c_fork} foreign op
   * ({@code GHC.Internal.System.Posix.Internals.c_fork},
   * {@code ccall unsafe static fork :: IO CPid}, the
   * {@code (void#) -> int32} shape).
   *
   * <p>Target-defined unavailable-syscall behavior: a JVM cannot
   * safely fork a copy of its own image (the child would inherit a
   * half-initialised JVM, locks, threads and GC state), so actual
   * process replication is unsupported on this target. This leg
   * therefore never issues a libc {@code fork} downcall and never
   * fabricates a pid (neither the child-side {@code 0} nor a
   * parent-side positive pid, either of which guest code could
   * mistake for a real child). It publishes the real host-ABI
   * {@code ENOSYS} (78 on Darwin, 38 on Linux; see {@link #ENOSYS})
   * to the {@link DeviceErrno} cell -- the cell the pinned
   * {@code __hscore_get_errno} readback observes -- and returns
   * {@code -1} exactly as a failing C {@code fork}, so Haskell
   * {@code throwErrnoIfMinus1} raises the documented
   * unavailable-syscall error. This is distinct from the Haskell
   * thread primitive {@code fork#}/{@code forkOn#}
   * ({@link ForkOps}), which spawns a Haskell thread and is
   * unaffected.
   *
   * @return always {@code -1}, with {@link DeviceErrno} set to {@link #ENOSYS}
   */
  public static int fork() {
    DeviceErrno.set(ENOSYS);
    return -1;
  }

  /**
   * {@code kill(pid, sig)} leg for the pinned unix {@code c_kill}
   * ({@code CPid -> CInt -> IO CInt}, w271-s3e; {@code signalProcess}):
   * both lanes must fit the signed {@code int32} C-int range before
   * narrowing (never truncated, mirroring {@link SignalInstallOps});
   * the kernel rc rides back verbatim (0 or -1) with the
   * {@link DeviceErrno} cell set exactly on -1 by the delegate. Any
   * int32 pid/sig is the kernel's to judge (ESRCH/EINVAL/-1), exactly
   * as C. The pure profile refuses loudly in the delegate.
   *
   * @return 0 on delivery, -1 with errno set on kernel failure
   */
  public static int kill(long pid, long sig) {
    if (pid < Integer.MIN_VALUE || pid > Integer.MAX_VALUE) {
      throw new IllegalStateException(
          "REFUSED: PosixPidOps.kill pid " + pid
              + " outside signed 32-bit C-int range; refusing to narrow");
    }
    if (sig < Integer.MIN_VALUE || sig > Integer.MAX_VALUE) {
      throw new IllegalStateException(
          "REFUSED: PosixPidOps.kill sig " + sig
              + " outside signed 32-bit C-int range; refusing to narrow");
    }
    return SignalTerminal.killPid((int) pid, (int) sig);
  }

  // ---- waitpid status word (w284: exact exit/signal decoding) ----
  //
  // Note [Wait status encoding]
  // ~~~~~~~~~~~~~~~~~~~~~~~~~~~
  // The kernel wait-status word (identical layout on Darwin and Linux
  // LP64) packs: low 7 bits 0 = exited, exit code in bits 8..15;
  // low 7 bits 1..0x7e = killed by that signal (bit 7 = core dumped);
  // low 7 bits 0x7f = stopped (signal in bits 8..15). Native GHC
  // System.Process reports exited as ExitFailure code (0..255) and
  // signal death as ExitFailure (-signo). Java Process.exitValue()
  // merges exit(128+n) with death by signal n, so the band mapping in
  // DirectoryAndProcessOps cannot tell them apart; only the raw
  // waitpid word can (see DirectoryAndProcessOps posix_spawn path).

  /** Decode a wait-status word to the native-GHC exit convention. */
  public static int decodeWaitStatus(int status) {
    int low = status & 0x7f;
    if (low == 0) {
      return (status >>> 8) & 0xff;
    }
    if (low != 0x7f) {
      return -low;
    }
    throw new IllegalStateException(
        "REFUSED: PosixPidOps.decodeWaitStatus stopped/continued status "
            + status + " has no ExitFailure decoding (no WUNTRACED/WCONTINUED wait)");
  }

  /** Encode an exited wait-status word (inverse of {@link #decodeWaitStatus}). */
  public static int encodeWaitStatusExited(int code) {
    if (code < 0 || code > 255) {
      throw new IllegalStateException(
          "REFUSED: PosixPidOps.encodeWaitStatusExited code " + code + " outside 0..255");
    }
    return (code & 0xff) << 8;
  }

  /** Encode a signal-death wait-status word (inverse of {@link #decodeWaitStatus}). */
  public static int encodeWaitStatusSignaled(int signo, boolean coreDump) {
    if (signo <= 0 || signo >= 0x7f) {
      throw new IllegalStateException(
          "REFUSED: PosixPidOps.encodeWaitStatusSignaled signo " + signo
              + " outside 1..126 (0x7f is the stopped marker)");
    }
    return signo | (coreDump ? 0x80 : 0);
  }

  /** {@code WNOHANG} wait option (1 on Darwin and Linux). */
  public static final int WNOHANG = 1;
  /** {@code WUNTRACED} wait option (2 on Darwin and Linux). */
  public static final int WUNTRACED = 2;
  /**
   * {@code WCONTINUED} wait option: 16 on Darwin ({@code <sys/wait.h>},
   * host-verified) but 8 on Linux (asm-generic {@code <sys/wait.h>}).
   * The two profiles disagree here, so the bits are resolved per
   * platform instead of sharing one constant.
   */
  public static final int WCONTINUED = waitOptionBitsFor(
      System.getProperty("os.name", "")) & ~1 & ~2;

  /** Wait option bits accepted by {@link #waitpidStatus} on this host. */
  private static final int WAIT_OPTION_BITS = waitOptionBitsFor(
      System.getProperty("os.name", ""));

  /**
   * The {@code WNOHANG|WUNTRACED|WCONTINUED} mask for an {@code os.name}
   * probe string: Darwin selects {@code 1|2|16}, everything else the
   * Linux {@code 1|2|8}. Package seam for hermetic unit assertion.
   */
  static int waitOptionBitsFor(String osName) {
    if (osName == null) {
      throw new IllegalArgumentException("osName must be non-null");
    }
    String lower = osName.toLowerCase(java.util.Locale.ROOT);
    boolean darwin = lower.contains("mac") || lower.contains("darwin");
    return WNOHANG | WUNTRACED | (darwin ? 16 : 8);
  }

  /** Captured-state layout ({@code struct{int errno}}); the state segment leads each call. */
  @SuppressWarnings("restricted")
  private static final java.lang.foreign.StructLayout CAPTURE_LAYOUT =
      java.lang.foreign.Linker.Option.captureStateLayout();

  /** Lazily-resolved libc {@code waitpid} downcall (FFM, this class only). */
  @SuppressWarnings("restricted")
  private static java.lang.invoke.MethodHandle bindWaitpid() {
    try {
      java.lang.foreign.MemorySegment sym =
          java.lang.foreign.Linker.nativeLinker().defaultLookup().find("waitpid").orElse(null);
      if (sym == null) {
        return null;
      }
      return java.lang.foreign.Linker.nativeLinker().downcallHandle(
          sym,
          java.lang.foreign.FunctionDescriptor.of(
              java.lang.foreign.ValueLayout.JAVA_INT,
              java.lang.foreign.ValueLayout.JAVA_INT,
              java.lang.foreign.ValueLayout.ADDRESS,
              java.lang.foreign.ValueLayout.JAVA_INT),
          java.lang.foreign.Linker.Option.captureCallState("errno"));
    } catch (RuntimeException | LinkageError e) {
      return null;
    }
  }

  // Note [Lazy waitpid binding]
  // ~~~~~~~~~~~~~~~~~~~~~~~~~~~
  // The waitpid downcall binds on first native-profile use only, never
  // in <clinit>: touching this class (e.g. reading {@link #WCONTINUED}
  // or calling {@link #waitpidAvailable} from spawn selection) must not
  // resolve or bind libc symbols in the pure profile, even when the VM
  // grants this module native access for other lanes. A pure-phase
  // refusal caches nothing, so selecting the native profile later binds
  // lazily as usual; once tried in the native profile the outcome
  // (bound handle or missing symbol) is cached for the VM lifetime,
  // since the profile is one-way. Availability in the native profile
  // is exactly the old defaultLookup outcome; in pure it is false.
  private static java.lang.invoke.MethodHandle waitpidHandle;
  private static volatile boolean waitpidTried;

  private static java.lang.invoke.MethodHandle waitpidBinding() {
    // Read the publication flag before the handle. Seeing true must
    // publish the binding even on the very first concurrent lookup.
    if (!waitpidTried) {
      synchronized (PosixPidOps.class) {
        if (!waitpidTried) {
          PosixFdOps.requireNativeProfile();
          waitpidHandle = bindWaitpid();
          waitpidTried = true;
        }
      }
    }
    return waitpidHandle;
  }

  /**
   * True when the {@code waitpid} leg is bound on this JVM: false in
   * the pure profile (without binding anything), and in the native
   * profile exactly when the libc symbol resolved. Never throws, so
   * spawn selection may probe it in either profile.
   */
  public static boolean waitpidAvailable() {
    if (!PosixFdOps.isNativeProfile()) {
      return false;
    }
    try {
      return waitpidBinding() != null;
    } catch (RuntimeException e) {
      return false;
    }
  }

  /**
   * True when {@code pid} is a known legacy (JDK {@link Process})
   * child: the JDK reaper owns it, so a raw kernel reap here would
   * race it and starve it (the word could never be claimed back).
   * Mirrors the interruptible twin's gate in {@code ProcessWaitOps}.
   */
  private static boolean isLegacyPid(long pid) {
    Long handle = DirectoryAndProcessOps.handleForPid(pid);
    return handle != null && DirectoryAndProcessOps.isLegacyHandle(handle);
  }

  /**
   * One {@code waitpid(pid, &status, options)} call. Returns the raw
   * wait-status word, {@code -2} when {@code WNOHANG} reports the
   * child still running, or {@code -1} on any kernel error (ECHILD
   * when already reaped elsewhere, EINTR, EINVAL). Callers poll for
   * the blocking shape so EINTR retries stay in the caller.
   *
   * <p>Edge errnos (w288-p03): any signed {@code int32} pid rides to
   * the kernel verbatim ({@code -1} = any child, {@code 0}/{@code <-1}
   * = process-group shapes), exactly as C and as {@link #kill}; only
   * an out-of-{@code int32} lane refuses before the call. Option bits
   * outside WNOHANG|WUNTRACED|WCONTINUED publish {@code EINVAL} and
   * return {@code -1} with no downcall. On a kernel {@code -1} the
   * captured errno is published to {@link DeviceErrno} (ECHILD when
   * the capture is empty), so Haskell {@code throwErrnoIfMinus1} reads
   * the real cause; success and WNOHANG-still-running preserve the
   * cell, matching C. A Java interrupt publishes {@code EINTR} (flag
   * restored) instead of a stale cell. The pure profile refuses with
   * the native-profile message before any binding (see Note [Lazy
   * waitpid binding]); a known legacy JDK child fails closed
   * {@code ECHILD} with no downcall (see {@link #isLegacyPid}).
   */
  // Note [Publish nonblocking reaps]
  // A capability and the process worker can both attempt WNOHANG.
  // Publish the winner's status before another poll can observe ECHILD.
  // Never hold this monitor over a blocking wait or a scheduler action.
  static final Object POLL_LOCK = new Object();

  public static int waitpidStatus(long pid, int options) {
    if ((options & WNOHANG) == 0) return waitpidStatusImpl(pid, options);
    synchronized (POLL_LOCK) {
      return waitpidStatusImpl(pid, options);
    }
  }

  private static int waitpidStatusImpl(long pid, int options) {
    // Pure profile refuses here (native-profile message, errno cell
    // untouched) before any lookup or downcall; see Note [Lazy waitpid binding].
    java.lang.invoke.MethodHandle waitpid = waitpidBinding();
    if (waitpid == null) {
      throw new IllegalStateException(
          "REFUSED: PosixPidOps.waitpidStatus has no libc waitpid binding on this JVM");
    }
    if (pid < Integer.MIN_VALUE || pid > Integer.MAX_VALUE) {
      throw new IllegalStateException(
          "REFUSED: PosixPidOps.waitpidStatus pid " + pid + " outside signed int32 range");
    }
    if ((options & ~WAIT_OPTION_BITS) != 0) {
      DeviceErrno.set(DeviceErrno.EINVAL);
      return -1;
    }
    if (isLegacyPid(pid)) {
      // JDK-owned child: fail closed ECHILD with no downcall, exactly
      // as the interruptible twin in ProcessWaitOps.
      DeviceErrno.set(DeviceErrno.ECHILD);
      return -1;
    }
    try (var arena = java.lang.foreign.Arena.ofConfined()) {
      java.lang.foreign.MemorySegment buf = arena.allocate(4L);
      java.lang.foreign.MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      int rc = (int) waitpid.invokeExact(state, (int) pid, buf, options);
      if (rc == 0) {
        return -2;
      }
      if (rc < 0) {
        int captured = state.get(java.lang.foreign.ValueLayout.JAVA_INT, 0L);
        DeviceErrno.set(captured != 0 ? captured : DeviceErrno.ECHILD);
        return -1;
      }
      int word = buf.get(java.lang.foreign.ValueLayout.JAVA_INT, 0L);
      synchronized (POLL_LOCK) {
        DirectoryAndProcessOps.claimRawReaped(rc, word);
      }
      return word;
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return -1;
    } catch (Throwable e) {
      if (e instanceof IllegalStateException ise) {
        throw ise;
      }
      throw new IllegalStateException("REFUSED: PosixPidOps.waitpidStatus downcall failed: " + e, e);
    }
  }

  /**
   * {@code pid_t waitpid(pid_t pid, int *status, int options)} leg for
   * the pinned {@code ccall unsafe "waitpid"} boot shape
   * ({@code (int32, addr, int32, void#) -> int32} in
   * {@code GHC.Internal.System.Posix.Internals.c_waitpid}): the kernel
   * pid rides back verbatim (0 when WNOHANG reports the child still
   * running, -1 on kernel error with the captured errno published to
   * {@link DeviceErrno}, ECHILD when the capture is empty), and the
   * raw wait-status word lands in the caller's 4-byte status cell.
   * A Java {@code null}/{@code nullAddr} status crosses as C
   * {@code NULL} (status discarded, exactly as C permits); any other
   * non-native status, a closed owner, a span outside the segment, a
   * read-only target, or a lifted-cell intersection refuses before
   * any downcall with no effect. Pid and options must each fit the
   * signed int32 C lane (never narrowed); option bits outside
   * WNOHANG|WUNTRACED|WCONTINUED publish EINVAL and answer -1 with
   * no downcall, as in {@link #waitpidStatus}. This leg only reaps
   * existing children; it never forks. A terminal word reaped here is
   * claimed in the {@link DirectoryAndProcessOps} registry under the
   * kernel-returned pid (including through a NULL status), so a later
   * handle wait serves the cached code instead of a spurious ECHILD;
   * stopped/continued words never claim. The pure profile refuses
   * with the native-profile message before any binding (see Note
   * [Lazy waitpid binding]); a known legacy JDK child fails closed
   * {@code ECHILD} with no downcall and an untouched status cell.
   */
  public static int waitpid(long pid, Addr status, long options) {
    // See Note [Publish nonblocking reaps].
    if ((options & WNOHANG) == 0) return waitpidImpl(pid, status, options);
    synchronized (POLL_LOCK) {
      return waitpidImpl(pid, status, options);
    }
  }

  private static int waitpidImpl(long pid, Addr status, long options) {
    // Pure profile refuses here (native-profile message, errno cell
    // untouched) before any lookup or downcall; see Note [Lazy waitpid binding].
    java.lang.invoke.MethodHandle waitpid = waitpidBinding();
    if (waitpid == null) {
      throw new IllegalStateException(
          "REFUSED: PosixPidOps.waitpid has no libc waitpid binding on this JVM");
    }
    if (pid < Integer.MIN_VALUE || pid > Integer.MAX_VALUE) {
      throw new IllegalStateException(
          "REFUSED: PosixPidOps.waitpid pid " + pid + " outside signed int32 range");
    }
    if (options < Integer.MIN_VALUE || options > Integer.MAX_VALUE) {
      throw new IllegalStateException(
          "REFUSED: PosixPidOps.waitpid options " + options + " outside signed int32 range");
    }
    if (((int) options & ~WAIT_OPTION_BITS) != 0) {
      DeviceErrno.set(DeviceErrno.EINVAL);
      return -1;
    }
    java.lang.foreign.MemorySegment buf = statusSliceOrNull(status);
    if (isLegacyPid(pid)) {
      // JDK-owned child: fail closed ECHILD with no downcall and the
      // status cell untouched, exactly as the interruptible twin.
      DeviceErrno.set(DeviceErrno.ECHILD);
      return -1;
    }
    int prevErrno = DeviceErrno.get();
    try (var arena = java.lang.foreign.Arena.ofConfined()) {
      java.lang.foreign.MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      // A NULL guest status discards the word in C; route it through a
      // scratch cell here so a terminal reap of a registered child can
      // still be claimed in the registry (never write the scratch out).
      java.lang.foreign.MemorySegment cell =
          buf == java.lang.foreign.MemorySegment.NULL ? arena.allocate(4L) : buf;
      int rc = (int) waitpid.invokeExact(state, (int) pid, cell, (int) options);
      if (rc < 0) {
        int captured = state.get(java.lang.foreign.ValueLayout.JAVA_INT, 0L);
        int effective = captured != 0 ? captured : DeviceErrno.ECHILD;
        // Unsafe-twin retry of a cancelled interruptible wait: consume
        // its orphaned word exactly once (specific pids only; selector
        // pids never match an orphan key).
        if (effective == DeviceErrno.ECHILD && pid > 0) {
          Integer orphan;
          synchronized (POLL_LOCK) {
            orphan = DirectoryAndProcessOps.consumeOrphanRaw(pid);
          }
          if (orphan != null) {
            if (buf != java.lang.foreign.MemorySegment.NULL) {
              buf.set(java.lang.foreign.ValueLayout.JAVA_INT, 0L, orphan.intValue());
            }
            DeviceErrno.set(prevErrno);
            return (int) pid;
          }
        }
        DeviceErrno.set(effective);
        return -1;
      }
      if (rc > 0) {
        int raw = cell.get(java.lang.foreign.ValueLayout.JAVA_INT, 0L);
        if (DirectoryAndProcessOps.wifExited(raw)
            || DirectoryAndProcessOps.wifSignaled(raw)) {
          // Claim by the kernel-returned pid under POLL_LOCK (never
          // across the kernel call): selector waits (any-child,
          // process-group) reap a specific registered child behind the
          // input pid, and the registry must learn that reap exactly once.
          // claimRawReaped stale-clears any prior orphan for rc first.
          synchronized (POLL_LOCK) {
            DirectoryAndProcessOps.claimRawReaped((long) rc, raw);
          }
        }
      }
      return rc;
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return -1;
    } catch (Throwable e) {
      if (e instanceof IllegalStateException ise) {
        throw ise;
      }
      throw new IllegalStateException("REFUSED: PosixPidOps.waitpid downcall failed: " + e, e);
    }
  }

  /** Nullable 4-byte status-cell slice; see {@link #waitpid}. */
  private static java.lang.foreign.MemorySegment statusSliceOrNull(Addr status) {
    if (status == null || (status.profile() == Addr.Profile.PURE && status.token == 0L)) {
      return java.lang.foreign.MemorySegment.NULL;
    }
    if (status.profile() != Addr.Profile.NATIVE) {
      throw new IllegalStateException(
          "REFUSED: waitpid status needs a native Addr, have " + status.profile());
    }
    if (!(status.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw new IllegalStateException("REFUSED: waitpid status owner closed or missing");
    }
    long base = status.token;
    long size = seg.byteSize();
    if (base < 0 || base > size || 4L > size - base) {
      throw new IllegalStateException(
          "REFUSED: waitpid status span over [" + base + ",+4) outside 0.." + size);
    }
    if (seg.segment().isReadOnly()) {
      throw new IllegalStateException(
          "REFUSED: waitpid status target is read-only; refusing output span [" + base + ",+4)");
    }
    if (seg.hasLiftedCells()) {
      status.refuseIfLiftedIntersect("waitpid status", base, 4L);
    }
    return seg.segment().asSlice(base, 4L);
  }

  // ---- w296: uid/gid identity, getpgid, sysconf, group/passwd rewind ----
  //
  // Note [W296 Id Sysconf Group Rewind]
  // ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  // The closure-archive census refuses geteuid/sysconf/getpgid (and the
  // setgrent/setpwent pair at 16 hits) because no RTS leg existed: the
  // JDK exposes the pid ({@link #getpid}) but no uid/gid/pgid query, and
  // no way to rewind the libc group/passwd databases. These legs are
  // direct libc downcalls resolved per symbol through
  // {@link PosixLibcLookup#candidates()} (explicit libraryLookup against
  // the frozen candidates only; never defaultLookup):
  //
  // <ul>
  // <li>{@code getuid}/{@code geteuid}/{@code getgid}/{@code getegid}
  // return {@code uid_t}/{@code gid_t} (unsigned 32-bit on both pinned
  // profiles). The int32 downcall lane is widened unsigned
  // ({@code raw &amp; 0xffffffff}), so the {@code (uid_t)-1} sentinel
  // rides verbatim as 4294967295 exactly like C; the {@code long} lane
  // can never overflow. These four C calls have no failure return.</li>
  // <li>{@code getpgid(pid)}: any int32 pid rides to the kernel
  // verbatim (0 = self; negative/out-of-range pids are the kernel's
  // EINVAL/ESRCH to judge, exactly as C and as {@link #kill}). On -1
  // the captured errno is published (EINVAL when the capture is empty);
  // success preserves the cell.</li>
  // <li>{@code sysconf(_SC_OPEN_MAX)}: the name comes from
  // {@link PosixLibcLookup#scOpenMaxFor} (5 Darwin, 4 Linux; the spawn
  // fd-scan's old literal 30 named an unrelated variable on both).
  // sysconf reports errors as -1 with errno set, indistinguishable
  // from a genuine -1 value for other names; for _SC_OPEN_MAX a
  // negative answer is never valid, so -1 publishes the captured
  // errno (EINVAL when empty) and returns -1 like C callers expect.</li>
  // <li>{@code setgrent}/{@code setpwent} rewind the libc group/passwd
  // databases so a following {@code getgrent}/{@code getpwent} scan
  // restarts at the first entry; {@code endgrent}/{@code endpwent}
  // close the database (the pairing Haskell's GroupEntry/PasswdEntry
  // enumeration brackets). All four are {@code void(void)} in C with
  // no failure return (POSIX setgrent is specified void; implementations
  // that cannot open the file simply leave the scan empty), so a bound
  // leg answers 0 and an unbound leg answers -1 with EIO published,
  // fail-closed like every other -1 leg here.</li>
  // </ul>
  //
  // Binding is lazy and per symbol (the PosixFdOps pathOp precedent):
  // one missing symbol cannot fail the whole lane, and an unbound
  // symbol refuses loudly at its own leg instead of at class-init.

  /** First candidate providing each w296 symbol wins; handles built once. */
  private static volatile java.lang.invoke.MethodHandle[] idHandles;

  @SuppressWarnings("restricted")
  private static java.lang.invoke.MethodHandle[] idHandles() {
    java.lang.invoke.MethodHandle[] h = idHandles;
    if (h != null) {
      return h;
    }
    synchronized (PosixPidOps.class) {
      h = idHandles;
      if (h != null) {
        return h;
      }
      // Same pure-profile gate as waitpid: VM native access alone must
      // not bind this lazy family; a pure-phase refusal caches nothing.
      PosixFdOps.requireNativeProfile();
      String[] logical = {
        "getuid", "geteuid", "getgid", "getegid", "getpgid", "sysconf",
        "setgrent", "setpwent", "endgrent", "endpwent",
      };
      java.lang.foreign.FunctionDescriptor idDesc = java.lang.foreign.FunctionDescriptor.of(
          java.lang.foreign.ValueLayout.JAVA_INT);
      java.lang.foreign.FunctionDescriptor[] descs = {
        idDesc, idDesc, idDesc, idDesc,
        java.lang.foreign.FunctionDescriptor.of(
            java.lang.foreign.ValueLayout.JAVA_INT, java.lang.foreign.ValueLayout.JAVA_INT),
        java.lang.foreign.FunctionDescriptor.of(
            java.lang.foreign.ValueLayout.JAVA_LONG, java.lang.foreign.ValueLayout.JAVA_INT),
        java.lang.foreign.FunctionDescriptor.ofVoid(),
        java.lang.foreign.FunctionDescriptor.ofVoid(),
        java.lang.foreign.FunctionDescriptor.ofVoid(),
        java.lang.foreign.FunctionDescriptor.ofVoid(),
      };
      java.lang.foreign.Linker.Option capture = java.lang.foreign.Linker.Option.captureCallState("errno");
      h = new java.lang.invoke.MethodHandle[logical.length];
      for (int i = 0; i < logical.length; i++) {
        for (String candidate : PosixLibcLookup.candidates()) {
          java.lang.foreign.SymbolLookup lookup;
          try {
            lookup = java.lang.foreign.SymbolLookup.libraryLookup(
                candidate, java.lang.foreign.Arena.global());
          } catch (RuntimeException e) {
            continue;
          }
          var found = lookup.find(logical[i]);
          if (found.isPresent()) {
            try {
              h[i] = java.lang.foreign.Linker.nativeLinker().downcallHandle(
                  found.get(), descs[i], capture);
            } catch (RuntimeException e) {
              h[i] = null;
            }
            break;
          }
        }
      }
      idHandles = h;
      return h;
    }
  }

  private static final int ID_GETUID = 0;
  private static final int ID_GETEUID = 1;
  private static final int ID_GETGID = 2;
  private static final int ID_GETEGID = 3;
  private static final int ID_GETPGID = 4;
  private static final int ID_SYSCONF = 5;
  private static final int ID_SETGRENT = 6;
  private static final int ID_SETPWENT = 7;
  private static final int ID_ENDGRENT = 8;
  private static final int ID_ENDPWENT = 9;

  private static java.lang.invoke.MethodHandle idOp(int index, String facade) {
    java.lang.invoke.MethodHandle h = idHandles()[index];
    if (h == null) {
      throw new IllegalStateException(
          "REFUSED: PosixPidOps." + facade + " has no libc " + facade + " binding on this JVM");
    }
    return h;
  }

  /**
   * Widen one {@code uid_t}/{@code gid_t} downcall lane unsigned: the
   * raw int32 bits are the C value verbatim, so {@code (uid_t)-1} reads
   * 4294967295L, never a sign-extended -1. Package seam for hermetic
   * assertion of the unsigned widening (no syscall needed).
   */
  static long checkedId(int raw) {
    return raw & 0xffff_ffffL;
  }

  /** {@code uid_t geteuid(void)}: effective user id, unsigned widened. See Note [W296 Id Sysconf Group Rewind]. */
  public static long geteuid() {
    return invokeId(ID_GETEUID, "geteuid");
  }

  /** {@code uid_t getuid(void)}: real user id, unsigned widened. */
  public static long getuid() {
    return invokeId(ID_GETUID, "getuid");
  }

  /** {@code gid_t getegid(void)}: effective group id, unsigned widened. */
  public static long getegid() {
    return invokeId(ID_GETEGID, "getegid");
  }

  /** {@code gid_t getgid(void)}: real group id, unsigned widened. */
  public static long getgid() {
    return invokeId(ID_GETGID, "getgid");
  }

  private static long invokeId(int index, String facade) {
    try (var arena = java.lang.foreign.Arena.ofConfined()) {
      java.lang.foreign.MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      int raw = (int) idOp(index, facade).invokeExact(state);
      return checkedId(raw);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      throw new IllegalStateException(
          "REFUSED: PosixPidOps." + facade + " interrupted during downcall", e);
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable e) {
      throw new IllegalStateException(
          "REFUSED: PosixPidOps." + facade + " downcall failed: " + e, e);
    }
  }

  /**
   * {@code pid_t getpgid(pid_t pid)}: process-group id for {@code pid}
   * (0 = the calling process), or -1 with the captured errno published
   * (ESRCH for a dead pid, EINVAL for a negative one) exactly like C.
   * An out-of-int32 pid lane refuses before the call, never narrowed.
   */
  public static long getpgid(long pid) {
    if (pid < Integer.MIN_VALUE || pid > Integer.MAX_VALUE) {
      throw new IllegalStateException(
          "REFUSED: PosixPidOps.getpgid pid " + pid + " outside signed int32 range");
    }
    try (var arena = java.lang.foreign.Arena.ofConfined()) {
      java.lang.foreign.MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      int rc = (int) idOp(ID_GETPGID, "getpgid").invokeExact(state, (int) pid);
      if (rc < 0) {
        int captured = state.get(java.lang.foreign.ValueLayout.JAVA_INT, 0L);
        DeviceErrno.set(captured != 0 ? captured : DeviceErrno.EINVAL);
        return -1L;
      }
      return rc & 0xffff_ffffL;
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return -1L;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable e) {
      throw new IllegalStateException(
          "REFUSED: PosixPidOps.getpgid downcall failed: " + e, e);
    }
  }

  /**
   * {@code sysconf(_SC_OPEN_MAX)}: the kernel's open-file ceiling for
   * this process (the {@code getdtablesize} shape), resolved under the
   * per-OS name from {@link PosixLibcLookup#scOpenMaxFor}. Returns the
   * value verbatim on success (errno preserved, like C); on -1 the
   * captured errno is published (EINVAL when empty) and -1 rides back,
   * exactly how C callers disambiguate sysconf errors.
   */
  public static long sysconfOpenMax() {
    int name = PosixLibcLookup.scOpenMaxFor(System.getProperty("os.name", ""));
    if (name < 0) {
      throw new IllegalStateException(
          "REFUSED: PosixPidOps.sysconfOpenMax has no _SC_OPEN_MAX name for os.name="
              + System.getProperty("os.name", ""));
    }
    try (var arena = java.lang.foreign.Arena.ofConfined()) {
      java.lang.foreign.MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      long rc = (long) idOp(ID_SYSCONF, "sysconf").invokeExact(state, name);
      if (rc < 0L) {
        int captured = state.get(java.lang.foreign.ValueLayout.JAVA_INT, 0L);
        DeviceErrno.set(captured != 0 ? captured : DeviceErrno.EINVAL);
        return -1L;
      }
      return rc;
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return -1L;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable e) {
      throw new IllegalStateException(
          "REFUSED: PosixPidOps.sysconfOpenMax downcall failed: " + e, e);
    }
  }

  /** {@code void setgrent(void)}: rewind the group database. 0 when bound, -1 (EIO published) when unbound. */
  public static int setgrent() {
    return invokeRewind(ID_SETGRENT, "setgrent");
  }

  /** {@code void setpwent(void)}: rewind the passwd database. 0 when bound, -1 (EIO published) when unbound. */
  public static int setpwent() {
    return invokeRewind(ID_SETPWENT, "setpwent");
  }

  /** {@code void endgrent(void)}: close the group database. 0 when bound, -1 (EIO published) when unbound. */
  public static int endgrent() {
    return invokeRewind(ID_ENDGRENT, "endgrent");
  }

  /** {@code void endpwent(void)}: close the passwd database. 0 when bound, -1 (EIO published) when unbound. */
  public static int endpwent() {
    return invokeRewind(ID_ENDPWENT, "endpwent");
  }

  private static int invokeRewind(int index, String facade) {
    java.lang.invoke.MethodHandle h = idHandles()[index];
    if (h == null) {
      DeviceErrno.set(DeviceErrno.EIO);
      return -1;
    }
    try (var arena = java.lang.foreign.Arena.ofConfined()) {
      java.lang.foreign.MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      h.invokeExact(state);
      return 0;
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return -1;
    } catch (Throwable e) {
      if (e instanceof IllegalStateException ise) {
        throw ise;
      }
      throw new IllegalStateException(
          "REFUSED: PosixPidOps." + facade + " downcall failed: " + e, e);
    }
  }
}
