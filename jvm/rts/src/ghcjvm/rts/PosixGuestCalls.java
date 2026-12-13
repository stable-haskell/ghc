// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Map;
import java.util.Set;

/**
 * Note [Generated POSIX calls]
 * The generated ABI is a set of static calls. Some owners also manage
 * scheduler lifetime, signal delivery or native handles. Admitting those
 * classes wholesale would expose unrelated operations to a Code module.
 * Keep the JVM descriptor with each name so overloads need explicit review.
 */
final class PosixGuestCalls {
  private PosixGuestCalls() {}

  private static final Map<String, Set<String>> METHODS = Map.ofEntries(
      Map.entry("ghcjvm/rts/BoundEntryOps", Set.of("enter(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I")),
      Map.entry("ghcjvm/rts/PosixCredentialOps", Set.of(
          "setegid(J)I",
          "seteuid(J)I",
          "setgid(J)I",
          "setgroups(ILghcjvm/rts/Addr;)I",
          "setuid(J)I")),
      Map.entry("ghcjvm/rts/PosixCwdOps", Set.of(
          "chdir(Lghcjvm/rts/Addr;)I",
          "fchdir(J)I",
          "getcwd(Lghcjvm/rts/Addr;J)Lghcjvm/rts/Addr;")),
      Map.entry("ghcjvm/rts/PosixDelayOps", Set.of(
          "nanosleepSafe(Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)I",
          "sleepSafe(Lghcjvm/rts/Fiber;J)I")),
      Map.entry("ghcjvm/rts/PosixDirOps", Set.of(
          "closedir(Lghcjvm/rts/Addr;)I",
          "dName(Lghcjvm/rts/Addr;)Lghcjvm/rts/Addr;",
          "dType(Lghcjvm/rts/Addr;)I",
          "fdopendir(J)Lghcjvm/rts/Addr;",
          "freeDirent(Lghcjvm/rts/Addr;)V",
          "opendir(Lghcjvm/rts/Addr;)Lghcjvm/rts/Addr;",
          "readdir(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)I",
          "rewinddir(Lghcjvm/rts/Addr;)V",
          "seekdir(Lghcjvm/rts/Addr;J)V",
          "telldir(Lghcjvm/rts/Addr;)J")),
      Map.entry("ghcjvm/rts/PosixDlOps", Set.of(
          "dlopenSafe(Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;J)I",
          "dlcloseSafe(Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;)I",
          "dlerror(Lghcjvm/rts/Fiber;)Lghcjvm/rts/Addr;",
          "dlsym(Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)Lghcjvm/rts/Addr;",
          "rtldNext()Lghcjvm/rts/Addr;",
          "rtldDefault()Lghcjvm/rts/Addr;")),
      Map.entry("ghcjvm/rts/PosixExecOps", Set.of(
          "execv(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)I",
          "execvp(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)I",
          "execve(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)I",
          "execvpe(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)I")),
      Map.entry("ghcjvm/rts/PosixNodeOps", Set.of(
          "mknod(Lghcjvm/rts/Addr;JJ)I")),
      Map.entry("ghcjvm/rts/PosixSuspendOps", Set.of(
          "sigsuspendSafe(Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;)I")),
      Map.entry("ghcjvm/rts/PosixTickerOps", Set.of("rtsTimerSignal()I", "stopTimer()V")),
      Map.entry("ghcjvm/rts/PosixFileChangeOps", Set.of(
          "futimens(JLghcjvm/rts/Addr;)I",
          "futimes(JLghcjvm/rts/Addr;)I",
          "truncate(Lghcjvm/rts/Addr;J)I",
          "utimes(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)I")),
      Map.entry("ghcjvm/rts/PosixGroupsOps", Set.of(
          "getgroups(ILghcjvm/rts/Addr;)I")),
      Map.entry("ghcjvm/rts/PosixLimitOps", Set.of(
          "getrlimit(ILghcjvm/rts/Addr;)I",
          "setrlimit(ILghcjvm/rts/Addr;)I")),
      Map.entry("ghcjvm/rts/PosixOwnershipOps", Set.of(
          "chown(Lghcjvm/rts/Addr;JJ)I",
          "fchmod(JJ)I",
          "fchown(JJJ)I",
          "lchown(Lghcjvm/rts/Addr;JJ)I")),
      Map.entry("ghcjvm/rts/PosixPathConfigOps", Set.of(
          "fpathconf(II)J",
          "pathconf(Lghcjvm/rts/Addr;I)J")),
      Map.entry("ghcjvm/rts/PosixPathOps", Set.of(
          "mkdir(Lghcjvm/rts/Addr;J)I",
          "rename(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)I",
          "rmdir(Lghcjvm/rts/Addr;)I",
          "symlink(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)I")),
      Map.entry("ghcjvm/rts/PosixPendingOps", Set.of(
          "alarm(J)J",
          "getlogin()Lghcjvm/rts/Addr;",
          "sigpending(Lghcjvm/rts/Addr;)I")),
      Map.entry("ghcjvm/rts/PosixPriorityOps", Set.of(
          "getpriority(II)I",
          "nice(I)I",
          "setpriority(III)I")),
      Map.entry("ghcjvm/rts/PosixReadlinkOps", Set.of(
          "readlink(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;J)I")),
      Map.entry("ghcjvm/rts/PosixSemaphoreOps", Set.of(
          "sem_closeSafe(Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;)I",
          "sem_getvalueSafe(Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)I",
          "sem_openSafe(Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;JJJ)I",
          "sem_postSafe(Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;)I",
          "sem_trywaitSafe(Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;)I",
          "sem_waitSafe(Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;)I",
          "sem_waitInterruptible(Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;)I",
          "sem_unlinkSafe(Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;)I")),
      Map.entry("ghcjvm/rts/PosixSessionOps", Set.of(
          "setpgid(II)I",
          "setsid()I")),
      Map.entry("ghcjvm/rts/PosixShmOps", Set.of(
          "shm_open(Lghcjvm/rts/Addr;IJ)I",
          "shm_unlink(Lghcjvm/rts/Addr;)I")),
      Map.entry("ghcjvm/rts/PosixSignalOps", Set.of(
          "readNoCldstop()J",
          "writeNoCldstop(J)V")),
      Map.entry("ghcjvm/rts/PosixSignalSendOps", Set.of(
          "killpg(JJ)I",
          "raise(J)I")),
      Map.entry("ghcjvm/rts/PosixSpawnOps", Set.of(
          "runInteractiveProcess(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;JJJLghcjvm/rts/Addr;Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;JLghcjvm/rts/Addr;)I")),
      Map.entry("ghcjvm/rts/PosixTempOps", Set.of(
          "mkdtemp(Lghcjvm/rts/Addr;)Lghcjvm/rts/Addr;",
          "mkstemp(Lghcjvm/rts/Addr;)I",
          "mkstemps(Lghcjvm/rts/Addr;J)I")),
      Map.entry("ghcjvm/rts/PosixTerminalControlOps", Set.of(
          "tcflow(II)I",
          "tcflush(II)I",
          "tcgetpgrp(I)I",
          "tcsendbreak(II)I",
          "tcsetpgrp(II)I")),
      Map.entry("ghcjvm/rts/PosixTerminalNameOps", Set.of(
          "ctermid(Lghcjvm/rts/Addr;)Lghcjvm/rts/Addr;",
          "ptsname(I)Lghcjvm/rts/Addr;",
          "ttyname(I)Lghcjvm/rts/Addr;")),
      Map.entry("ghcjvm/rts/PosixUnameOps", Set.of(
          "uname(Lghcjvm/rts/Addr;)I")),
      Map.entry("ghcjvm/rts/PosixUserDbOps", Set.of(
          "endgrentSafe(Lghcjvm/rts/Fiber;)I",
          "endpwentSafe(Lghcjvm/rts/Fiber;)I",
          "getgrentSafe(Lghcjvm/rts/Fiber;)I",
          "getgrgid_rSafe(Lghcjvm/rts/Fiber;JLghcjvm/rts/Addr;Lghcjvm/rts/Addr;JLghcjvm/rts/Addr;)I",
          "getgrnam_rSafe(Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;JLghcjvm/rts/Addr;)I",
          "getpwentSafe(Lghcjvm/rts/Fiber;)I",
          "getpwnam_rSafe(Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;JLghcjvm/rts/Addr;)I",
          "getpwuid_rSafe(Lghcjvm/rts/Fiber;JLghcjvm/rts/Addr;Lghcjvm/rts/Addr;JLghcjvm/rts/Addr;)I",
          "setgrentSafe(Lghcjvm/rts/Fiber;)I",
          "setpwentSafe(Lghcjvm/rts/Fiber;)I")),
      Map.entry("ghcjvm/rts/ProcessWaitOps", Set.of(
          "waitForProcess(Lghcjvm/rts/Fiber;JLghcjvm/rts/Addr;)I",
          "waitpid(Lghcjvm/rts/Fiber;JLghcjvm/rts/Addr;J)I")));

  static boolean containsOwner(String owner) {
    return METHODS.containsKey(owner);
  }

  static void checkMethod(String caller, String owner, String name, String descriptor)
      throws Loader.Rejected {
    Set<String> allowed = METHODS.get(owner);
    if (allowed != null && !allowed.contains(name + descriptor)) {
      throw new Loader.Rejected(caller + ": denied runtime method " + owner + "." + name + descriptor);
    }
  }

  static void checkNonMethod(String caller, String owner) throws Loader.Rejected {
    if (containsOwner(owner)) {
      throw new Loader.Rejected(caller + ": runtime owner permits only method references: " + owner);
    }
  }
}
