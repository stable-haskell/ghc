// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;
/** Temp-only PosixSpawnOps triad (process59): regression pipes+wait over
 * spawnProcessFd; positive dup/inherit streams with untouched out cells;
 * close_fds/inheritance legs (process007: recorded non-CLOEXEC guest fd
 * inherited under flags 0, closed under flags 0x1, CLOEXEC and host-only
 * fds excluded, close/reuse reads the live registry, plain spawns never
 * EBADF, unverifiable enumerated fds fail closed); the legacy
 * {@code MallocOps} C-helper leg (explicit pipes/stdio, unknown-flag
 * and spawn-failure refusals publishing and leaking nothing);
 * positive explicit-env (valid and empty arrays) and -2
 * close-stream legs; negative flags/group/bad-fd refusals,
 * malformed-env refusals, spawn failure, and malformed spans.
 * Darwin CLOEXEC_DEFAULT inherit set and
 * internal-incarnation revalidation units. Only /bin/sh children
 * (builtin true; macOS has no /bin/true), no network. */
public final class PosixSpawn59Check {
  private PosixSpawn59Check() {}
  private static void check(boolean ok, String msg) {
    if (!ok) throw new AssertionError("FAIL: " + msg);
  }
  private static void expectRefuse(String msg, Runnable body) {
    try { body.run(); } catch (IllegalStateException e) {
      check(e.getMessage() != null && e.getMessage().contains("REFUSED"), msg + ": REFUSED");
      return;
    }
    throw new AssertionError("FAIL: " + msg + ": expected refusal");
  }
  private static final class CString implements AutoCloseable {
    final NativeSegment seg; final Addr addr;
    CString(String s) {
      byte[] b = s.getBytes(StandardCharsets.UTF_8);
      seg = new NativeSegment(b.length + 1L);
      for (int i = 0; i < b.length; i++) seg.setByte(i, b[i]);
      addr = seg.addr(0L);
    }
    @Override public void close() { seg.close(); }
  }
  private static final class Fixture implements AutoCloseable {
    final List<CString> strs = new ArrayList<>();
    final NativeSegment argvSeg; final Addr argv;
    final NativeSegment outSeg = new NativeSegment(12L);
    final NativeSegment failedSeg = new NativeSegment(8L);
    Fixture(String... items) {
      for (String s : items) strs.add(new CString(s));
      argvSeg = new NativeSegment((items.length + 1L) * 8L);
      argv = argvSeg.addr(0L);
      for (int i = 0; i < items.length; i++) {
        OffAddrPointerOps.writeAddrOff(argv, i, strs.get(i).addr);
      }
      OffAddrPointerOps.writeAddrOff(argv, items.length, Addr.nullAddr());
      for (int s = 0; s < 3; s++) outSeg.setInt(s * 4L, -99);
      failedSeg.setLong(0L, 0x5BADL);
    }
    int outFd(int s) { return outSeg.getInt(s * 4L); }
    long failedPtr() { return failedSeg.getLong(0L); }
    int spawn(long in, long out, long err) { return call(argv, in, out, err, 0L); }
    int spawnEnv(Addr env) {
      return PosixSpawnOps.runInteractiveProcess(argv, Addr.nullAddr(), env,
          -1L, -1L, -1L, outSeg.addr(0L), outSeg.addr(4L), outSeg.addr(8L),
          Addr.nullAddr(), Addr.nullAddr(), 0L, failedSeg.addr(0L));
    }
    int call(Addr av, long in, long outF, long err, long flags) {
      return PosixSpawnOps.runInteractiveProcess(av, Addr.nullAddr(), Addr.nullAddr(),
          in, outF, err, outSeg.addr(0L), outSeg.addr(4L), outSeg.addr(8L),
          Addr.nullAddr(), Addr.nullAddr(), flags, failedSeg.addr(0L));
    }
    @Override public void close() {
      argvSeg.close(); outSeg.close(); failedSeg.close();
      strs.forEach(CString::close);
    }
  }
  /** Null-terminated C-string array for explicit-environment legs. */
  private static final class CStringArray implements AutoCloseable {
    final List<CString> strs = new ArrayList<>();
    final NativeSegment seg; final Addr addr;
    CStringArray(String... items) {
      for (String s : items) strs.add(new CString(s));
      seg = new NativeSegment((items.length + 1L) * 8L);
      addr = seg.addr(0L);
      for (int i = 0; i < items.length; i++) {
        OffAddrPointerOps.writeAddrOff(addr, i, strs.get(i).addr);
      }
      OffAddrPointerOps.writeAddrOff(addr, items.length, Addr.nullAddr());
    }
    @Override public void close() { seg.close(); strs.forEach(CString::close); }
  }
  public static void main(String[] args) throws Exception {
    PosixFdOps.selectNativeProfile();
    PosixTermOps.selectNativeProfile();
    SignalTerminal.selectNativeProfile();
    runTriad();
    System.out.println("PosixSpawn59Check: PASS (regression + positive + negative)");
  }
  private static void runTriad() throws Exception {
    // Regression/positive: all-pipe spawn of /bin/sh, output + exit 7.
    try (Fixture f = new Fixture("/bin/sh", "-c", "printf hi; exit 7")) {
      int h = f.spawn(-1L, -1L, -1L);
      check(h > 0, "pipe spawn handle > 0 rc=" + h + " errno=" + DeviceErrno.get() + " phase=" + (h > 0 ? "ok" : CStringOps.decodeCString(f.failedSeg.addr(0L).readAddrOff(0L))));
      check(f.failedPtr() == 0L, "failedDoing cleared on success");
      check(f.outFd(0) >= 0 && f.outFd(1) >= 0 && f.outFd(2) >= 0, "parent ends published");
      check(PosixFdOps.close(f.outFd(0)) == 0, "close stdin write end");
      NativeSegment buf = new NativeSegment(16L);
      try {
        StringBuilder got = new StringBuilder();
        long n;
        while ((n = PosixFdOps.read(f.outFd(1), buf.addr(0L), 16L)) > 0) {
          for (long i = 0; i < n; i++) got.append((char) buf.getByte(i));
        }
        check(got.toString().equals("hi"), "stdout pipe bytes, got '" + got + "'");
      } finally { buf.close(); }
      check(DirectoryAndProcessOps.waitForProcess(h) == 7, "exit code 7 reaped");
      check(PosixFdOps.close(f.outFd(1)) == 0, "close stdout read end");
      check(PosixFdOps.close(f.outFd(2)) == 0, "close stderr read end");
    }
    // Positive: inherit fds (0,1,2); out cells untouched like C FINALISE.
    try (Fixture f = new Fixture("/bin/sh", "-c", "exit 3")) {
      int h = f.spawn(0L, 1L, 2L);
      check(h > 0, "inherit spawn handle > 0");
      check(f.outFd(0) == -99 && f.outFd(1) == -99 && f.outFd(2) == -99, "out cells untouched");
      check(DirectoryAndProcessOps.waitForProcess(h) == 3, "exit code 3 reaped");
    }
    // Positive: pinned close_fds bit 0x1 is honored, pipes still work.
    try (Fixture f = new Fixture("/bin/sh", "-c", "exit 0")) {
      int h = f.call(f.argv, -1L, -1L, -1L, 1L);
      check(h > 0, "close_fds spawn handle > 0 errno=" + DeviceErrno.get());
      check(f.failedPtr() == 0L, "failedDoing cleared on close_fds spawn");
      check(PosixFdOps.close(f.outFd(0)) == 0, "close stdin write end (close_fds)");
      check(DirectoryAndProcessOps.waitForProcess(h) == 0, "close_fds exit 0 reaped");
      check(PosixFdOps.close(f.outFd(1)) == 0, "close stdout read end (close_fds)");
      check(PosixFdOps.close(f.outFd(2)) == 0, "close stderr read end (close_fds)");
    }
    runInheritanceTriad();
    runSourceCloseTriad();
    runLegacyRipTriad();
    // Positive: a valid explicit env array reaches the child on the
    // real route (regression: non-null env used to be expected to
    // refuse -1/EINVAL; the child now observes the supplied value).
    try (Fixture f = new Fixture("/bin/sh", "-c", "printf %s \"$PROCESS59_MARK\"");
         CStringArray env = new CStringArray("PROCESS59_MARK=spawn-ok")) {
      int h = f.spawnEnv(env.addr);
      check(h > 0, "env spawn handle > 0 errno=" + DeviceErrno.get());
      check(f.failedPtr() == 0L, "failedDoing cleared on env spawn");
      check(PosixFdOps.close(f.outFd(0)) == 0, "close env stdin write end");
      NativeSegment buf = new NativeSegment(16L);
      try {
        StringBuilder got = new StringBuilder();
        long n;
        while ((n = PosixFdOps.read(f.outFd(1), buf.addr(0L), 16L)) > 0) {
          for (long i = 0; i < n; i++) got.append((char) buf.getByte(i));
        }
        check(n == 0, "env pipe reached EOF");
        check(got.toString().equals("spawn-ok"), "env value observed, got '" + got + "'");
      } finally { buf.close(); }
      check(DirectoryAndProcessOps.waitForProcess(h) == 0, "env exit 0 reaped");
      check(PosixFdOps.close(f.outFd(1)) == 0, "close env stdout read end");
      check(PosixFdOps.close(f.outFd(2)) == 0, "close env stderr read end");
    }
    // Positive: an empty explicit env array (first cell null) is a
    // supported environment -- not a refusal. The marker is unset
    // in the child and the spawn still succeeds and reaps 0.
    try (Fixture f = new Fixture("/bin/sh", "-c", "printf [%s] \"$PROCESS59_MARK\"");
         CStringArray env = new CStringArray()) {
      int h = f.spawnEnv(env.addr);
      check(h > 0, "empty-env spawn handle > 0 errno=" + DeviceErrno.get());
      check(PosixFdOps.close(f.outFd(0)) == 0, "close empty-env stdin write end");
      NativeSegment buf = new NativeSegment(16L);
      try {
        StringBuilder got = new StringBuilder();
        long n;
        while ((n = PosixFdOps.read(f.outFd(1), buf.addr(0L), 16L)) > 0) {
          for (long i = 0; i < n; i++) got.append((char) buf.getByte(i));
        }
        check(n == 0, "empty-env pipe reached EOF");
        check(got.toString().equals("[]"), "empty env leaves marker unset, got '" + got + "'");
      } finally { buf.close(); }
      check(DirectoryAndProcessOps.waitForProcess(h) == 0, "empty-env exit 0 reaped");
      check(PosixFdOps.close(f.outFd(1)) == 0, "close empty-env stdout read end");
      check(PosixFdOps.close(f.outFd(2)) == 0, "close empty-env stderr read end");
    }
    // Negative: unsupported features refuse -1/EINVAL with failedDoing set.
    try (Fixture f = new Fixture("/bin/sh", "-c", "exit 0")) {
      check(f.call(f.argv, -1L, -1L, -1L, 0x40L) == -1, "unknown flags bit refused");
      check(CStringOps.decodeCString(f.failedSeg.addr(0L).readAddrOff(0L))
          .equals("runInteractiveProcess: unsupported flags"), "failedDoing retains the reason");
      check(DeviceErrno.get() == 22 && f.failedPtr() != 0L, "flags EINVAL + failedDoing");
      check(f.outFd(0) == -99, "no pipe published on flags refusal");
      // Negative: malformed explicit env refuses loudly (REFUSED)
      // before any pipe or spawn. Regression shape: argv passed as
      // env (entry 0 "/bin/sh", no '=') used to be expected to
      // answer -1/EINVAL and instead propagated the REFUSED throw
      // uncaught; valid env is supported above, malformed env must
      // fail closed here without publishing or leaking anything.
      java.util.Set<Integer> envBefore = PosixFdTable.openRecordedFdsAtLeast3();
      try (CStringArray bad = new CStringArray("/bin/sh")) {
        expectRefuse("env entry without '='", () -> f.spawnEnv(bad.addr));
      }
      try (CStringArray bad = new CStringArray("=spawn-ok")) {
        expectRefuse("env entry with empty name", () -> f.spawnEnv(bad.addr));
      }
      try (CStringArray bad = new CStringArray("PROCESS59_MARK=a", "PROCESS59_MARK=b")) {
        expectRefuse("env repeated name", () -> f.spawnEnv(bad.addr));
      }
      NativeSegment shortEnv = new NativeSegment(8L);
      try {
        try (CStringArray one = new CStringArray("PROCESS59_MARK=a")) {
          OffAddrPointerOps.writeAddrOff(shortEnv.addr(0L), 0L, one.strs.get(0).addr);
          expectRefuse("unterminated env array", () -> f.spawnEnv(shortEnv.addr(0L)));
        }
      } finally { shortEnv.close(); }
      check(f.outFd(0) == -99 && f.outFd(1) == -99, "env refusal published no pipe end");
      check(PosixFdTable.openRecordedFdsAtLeast3().equals(envBefore),
          "env refusal created no recorded fd");
      int grp = PosixSpawnOps.runInteractiveProcess(f.argv, Addr.nullAddr(), Addr.nullAddr(),
          -1L, -1L, -1L, f.outSeg.addr(0L), f.outSeg.addr(4L), f.outSeg.addr(8L),
          f.argv, Addr.nullAddr(), 0L, f.failedSeg.addr(0L));
      check(grp == -1 && DeviceErrno.get() == 22, "childGroup refused EINVAL");
      // Positive: -2 close-stream is supported on the pinned C
      // contract (stdin closed in the child), not refused EINVAL.
      // Regression: this leg used to expect -1/EINVAL, contradicting
      // the rip leg's own -2 stderr spawn below. Pipes publish and
      // the child reaps 0; the stdin out cell stays untouched.
      {
        int h = f.spawn(-2L, -1L, -1L);
        check(h > 0, "close-stream spawn handle > 0 errno=" + DeviceErrno.get());
        check(f.outFd(0) == -99, "close-stream stdin out cell untouched");
        check(f.outFd(1) >= 0 && f.outFd(2) >= 0, "close-stream parent ends published");
        check(DirectoryAndProcessOps.waitForProcess(h) == 0, "close-stream exit 0 reaped");
        check(PosixFdOps.close(f.outFd(1)) == 0, "close close-stream stdout read end");
        check(PosixFdOps.close(f.outFd(2)) == 0, "close close-stream stderr read end");
      }
      check(f.spawn(-3L, -1L, -1L) == -1 && DeviceErrno.get() == 9, "bad fd refused EBADF");
    }
    // Negative/regression: missing program publishes ENOENT, no out
    // cells written, and failedDoing names the failed step bare
    // ("exec") so the Haskell caller composes "rawSystem: exec: ...".
    // Regression: this cell carried "runInteractiveProcess: spawn
    // failed", composing a location no upstream caller produces.
    try (Fixture f = new Fixture("/nonexistent-prog-process59")) {
      check(f.spawn(-1L, -1L, -1L) == -1, "missing program refused");
      check(DeviceErrno.get() == 2, "ENOENT published, got " + DeviceErrno.get());
      check(f.failedPtr() != 0L && f.outFd(1) == -99, "failedDoing set, out untouched");
      check(CStringOps.decodeCString(f.failedSeg.addr(0L).readAddrOff(0L))
          .equals("exec"), "failedDoing names the exec step bare");
    }
    // Negative (non-exec): empty argv keeps its exact own failure,
    // never the exec cell. Regression for the shared-cell shape: the
    // bare "exec" label belongs only to the shared-spawn failure.
    try (Fixture f = new Fixture()) {
      check(f.spawn(-1L, -1L, -1L) == -1, "empty argv refused");
      check(DeviceErrno.get() == 22, "empty argv EINVAL, got " + DeviceErrno.get());
      check(f.failedPtr() != 0L && f.outFd(1) == -99, "empty argv failedDoing set, out untouched");
      check(CStringOps.decodeCString(f.failedSeg.addr(0L).readAddrOff(0L))
          .equals("runInteractiveProcess: empty argv"),
          "empty argv keeps its exact failure, not exec");
    }
    // Negative (non-exec-specific): an invalid cwd refuses with its
    // errno preserved, but the label is deliberately NOT pinned here.
    // Limitation: the shared spawn leg answers only handle+errno, so
    // a cwd ENOENT is indistinguishable from a missing-program ENOENT
    // in this leg and publishes the same exec cell; the pinned C
    // contract would say "chdir" (fork leg) or "posix_spawnp"
    // (posix_spawn leg). Pinning "exec" here would enshrine the
    // mislabel; pinning "chdir" would invent one. Refusal + ENOENT +
    // nothing published is the exact shared contract available.
    try (Fixture f = new Fixture("/bin/sh", "-c", "exit 0");
         CString badCwd = new CString("/nonexistent-dir-process59")) {
      int h = PosixSpawnOps.runInteractiveProcess(f.argv, badCwd.addr, Addr.nullAddr(),
          -1L, -1L, -1L, f.outSeg.addr(0L), f.outSeg.addr(4L), f.outSeg.addr(8L),
          Addr.nullAddr(), Addr.nullAddr(), 0L, f.failedSeg.addr(0L));
      check(h == -1, "invalid cwd refused, got " + h);
      check(DeviceErrno.get() == 2, "invalid cwd ENOENT preserved, got " + DeviceErrno.get());
      check(f.failedPtr() != 0L && f.outFd(1) == -99, "invalid cwd failedDoing set, out untouched");
    }
    // Negative: malformed spans refuse loudly before any spawn.
    try (Fixture f = new Fixture("/bin/sh", "-c", "exit 0")) {
      expectRefuse("static argv array", () -> f.call(Addr.staticBytes(new byte[24]), -1L, -1L, -1L, 0L));
      expectRefuse("null failedDoing", () -> PosixSpawnOps.runInteractiveProcess(
          f.argv, Addr.nullAddr(), Addr.nullAddr(), -1L, -1L, -1L,
          f.outSeg.addr(0L), f.outSeg.addr(4L), f.outSeg.addr(8L),
          Addr.nullAddr(), Addr.nullAddr(), 0L, Addr.nullAddr()));
      NativeSegment shortArr = new NativeSegment(8L);
      try {
        OffAddrPointerOps.writeAddrOff(shortArr.addr(0L), 0L, f.strs.get(0).addr);
        expectRefuse("unterminated argv array", () -> f.call(shortArr.addr(0L), -1L, -1L, -1L, 0L));
      } finally { shortArr.close(); }
    }
    runClosedStdinTriad();
  }

  // ---- closed parent stdin (process003) triad ----
  // Regression: hClose stdin closed fd 0 in the parent, so the stdin
  // pipe's O_CLOEXEC read end reused number 0. The spawn then needs
  // dup2(0,0) for the child, but a self-dup2 is a no-op that does not
  // clear FD_CLOEXEC, so exec (and Darwin CLOEXEC_DEFAULT) closed the
  // child's stdin: cat reported "Bad file descriptor" and the parent
  // write hit a broken pipe. Positive: with fd 0 closed, an all-pipe
  // cat round-trips bytes and reaps 0. Negative: an explicitly closed
  // source fd 0 still fails the spawn closed (EBADF, no handle), and
  // fd 0 is restored (/dev/null) for the legs that follow.

  private static String readAllFd(int fd) {
    NativeSegment buf = new NativeSegment(64L);
    StringBuilder got = new StringBuilder();
    try {
      long n;
      while ((n = PosixFdOps.read(fd, buf.addr(0L), 64L)) > 0) {
        for (long i = 0; i < n; i++) got.append((char) buf.getByte(i));
      }
      check(n == 0, "pipe fd " + fd + " reached EOF after read error " + n);
    } finally { buf.close(); }
    return got.toString();
  }

  private static void runClosedStdinTriad() throws Exception {
    // Pure classification: only a self-dup2 on the CLOEXEC_DEFAULT
    // path switches to addinherit_np; distinct sources always dup2,
    // and off that path the previous self-dup2 shape is kept.
    check(DirectoryAndProcessOps.spawnStdioSelfInherit(0, 0, true),
        "self-dup2 stdin under CLOEXEC_DEFAULT inherits");
    check(DirectoryAndProcessOps.spawnStdioSelfInherit(2, 2, true),
        "self-dup2 stderr under CLOEXEC_DEFAULT inherits");
    check(!DirectoryAndProcessOps.spawnStdioSelfInherit(0, 0, false),
        "self-dup2 off CLOEXEC_DEFAULT keeps dup2");
    check(!DirectoryAndProcessOps.spawnStdioSelfInherit(17, 0, true),
        "distinct source under CLOEXEC_DEFAULT keeps dup2");
    check(!DirectoryAndProcessOps.spawnStdioSelfInherit(0, 1, true),
        "cross-stream source keeps dup2");
    check(PosixFdOps.fcntlRead(0L, PosixFdOps.fcntlGetfd()) >= 0,
        "regression precondition: fd 0 open before close");
    check(PosixFdOps.close(0L) == 0, "close parent fd 0 (hClose stdin shape)");
    // Positive/regression: the stdin pipe read end reuses fd 0; the
    // child cat must still read its stdin pipe and echo the line.
    try (Fixture f = new Fixture("cat")) {
      int h = f.spawn(-1L, -1L, -1L);
      check(h > 0, "closed-stdin cat spawn handle > 0 errno=" + DeviceErrno.get()
          + " failedDoing=" + (h <= 0
              ? CStringOps.decodeCString(f.failedSeg.addr(0L).readAddrOff(0L)) : ""));
      check(f.failedPtr() == 0L, "failedDoing cleared on closed-stdin spawn");
      check(f.outFd(0) >= 0 && f.outFd(1) >= 0 && f.outFd(2) >= 0, "parent ends published");
      NativeSegment wbuf = new NativeSegment(4L);
      try {
        byte[] bytes = "foo\n".getBytes(StandardCharsets.UTF_8);
        for (int i = 0; i < bytes.length; i++) wbuf.setByte(i, bytes[i]);
        check(PosixFdOps.write(f.outFd(0), wbuf.addr(0L), bytes.length) == bytes.length,
            "write closed-stdin cat pipe errno=" + DeviceErrno.get());
      } finally { wbuf.close(); }
      check(PosixFdOps.close(f.outFd(0)) == 0, "close closed-stdin cat write end");
      check(readAllFd(f.outFd(1)).equals("foo\n"), "closed-stdin cat echoed stdin line");
      check(readAllFd(f.outFd(2)).isEmpty(), "closed-stdin cat stderr empty");
      check(DirectoryAndProcessOps.waitForProcess(h) == 0, "closed-stdin cat exit 0");
      check(PosixFdOps.close(f.outFd(1)) == 0, "close closed-stdin cat stdout read end");
      check(PosixFdOps.close(f.outFd(2)) == 0, "close closed-stdin cat stderr read end");
    }
    // Negative: fd 0 is closed again now (the spawn leg closed its
    // child result). Naming it as an explicit stdio source must still
    // fail closed with EBADF and publish no handle; no pipe is made
    // (streams are explicit/closed), so nothing reuses number 0.
    try (Fixture f = new Fixture("/bin/sh", "-c", "true")) {
      int h = f.call(f.argv, 0L, -2L, -2L, 0L);
      check(h == -1, "closed source fd 0 refused, got handle " + h);
      check(DeviceErrno.get() == 9,
          "closed source publishes EBADF, got " + DeviceErrno.get());
      check(f.failedPtr() != 0L, "failedDoing set on closed-source refusal");
      check(f.outFd(0) == -99 && f.outFd(1) == -99 && f.outFd(2) == -99,
          "closed-source refusal published no pipe end");
    }
    // Restore fd 0 as /dev/null for every later leg and the PASS line.
    try (CString cs = new CString("/dev/null")) {
      int fd = PosixFdOps.open(cs.addr, 0L, 0L);
      check(fd == 0, "restore fd 0 via /dev/null open, got " + fd
          + " errno=" + DeviceErrno.get());
    }
  }

  // ---- close_fds / inheritance triad (process007) ----

  private static java.nio.file.Path tempText(String content) throws Exception {
    java.nio.file.Path p = java.nio.file.Files.createTempFile("process59-", ".txt");
    java.nio.file.Files.writeString(p, content);
    return p;
  }

  private static int openGuest(java.nio.file.Path p, int flags) {
    CString cs = new CString(p.toString());
    try {
      int fd = PosixFdOps.open(cs.addr, flags, 0L);
      check(fd >= 3, "guest open fd >= 3, got " + fd + " errno=" + DeviceErrno.get());
      return fd;
    } finally { cs.close(); }
  }

  /** Spawn {@code sh -c 'cat /dev/fd/fd'} with pipe stdio; returns
   *  stdout. Reading via /dev/fd/N never assumes the shell parses
   *  multi-digit {@code <&N} redirections (fd numbers > 9). */
  private static String spawnCat(int fd, long flags, int[] exitOut) {
    try (Fixture f = new Fixture("/bin/sh", "-c", "cat /dev/fd/" + fd)) {
      int h = f.call(f.argv, -1L, -1L, -1L, flags);
      check(h > 0, "cat spawn flags=" + flags + " handle > 0 errno=" + DeviceErrno.get());
      check(PosixFdOps.close(f.outFd(0)) == 0, "close stdin write end (cat)");
      NativeSegment buf = new NativeSegment(128L);
      StringBuilder got = new StringBuilder();
      try {
        long n;
        while ((n = PosixFdOps.read(f.outFd(1), buf.addr(0L), 128L)) > 0) {
          for (long i = 0; i < n; i++) got.append((char) buf.getByte(i));
        }
      } finally { buf.close(); }
      exitOut[0] = DirectoryAndProcessOps.waitForProcess(h);
      check(PosixFdOps.close(f.outFd(1)) == 0, "close stdout read end (cat)");
      check(PosixFdOps.close(f.outFd(2)) == 0, "close stderr read end (cat)");
      return got.toString();
    }
  }

  private static void runInheritanceTriad() throws Exception {
    int[] exit = new int[1];
    java.nio.file.Path file = tempText("inherit-ok\n");
    // Negative: a guest O_CLOEXEC fd is not inherited under flags 0.
    int cloexecFd = openGuest(file, PosixOpenFlags.O_CLOEXEC);
    check(spawnCat(cloexecFd, 0L, exit).isEmpty() && exit[0] != 0,
        "cloexec fd excluded under flags 0, exit=" + exit[0]);
    check(PosixFdOps.close(cloexecFd) == 0, "close cloexec guest fd");
    // Negative: a host-only fd (never recorded by PosixFdTable) is
    // excluded under flags 0 -- forgetForTest drops the guest record,
    // leaving a kernel-open fd the registry cannot vouch for.
    int hostFd = openGuest(file, 0);
    PosixFdTable.forgetForTest(hostFd);
    check(spawnCat(hostFd, 0L, exit).isEmpty() && exit[0] != 0,
        "host-only fd excluded under flags 0, exit=" + exit[0]);
    check(PosixFdOps.close(hostFd) == 0, "close host-only fd");
    // Regression + positive (process007 phases): the same recorded
    // non-CLOEXEC guest fd is closed under close_fds=0x1 (phase 2)
    // and inherited under the pinned default flags 0 (phase 1).
    int guestFd = openGuest(file, 0);
    check(PosixFdTable.describeForTest(guestFd) >= 0, "guest fd recorded open");
    check(spawnCat(guestFd, 1L, exit).isEmpty() && exit[0] != 0,
        "close_fds closes guest fd, exit=" + exit[0]);
    check(spawnCat(guestFd, 0L, exit).equals("inherit-ok\n") && exit[0] == 0,
        "guest fd inherited under flags 0, exit=" + exit[0]);
    check(PosixFdOps.close(guestFd) == 0, "close guest fd");
    // Close/reuse: closing then reopening (the kernel may hand back
    // the same number) must read the live registry at spawn time --
    // the child sees the new file, never the closed predecessor.
    int firstFd = openGuest(tempText("first\n"), 0);
    check(PosixFdOps.close(firstFd) == 0, "close predecessor fd");
    int reusedFd = openGuest(tempText("second\n"), 0);
    check(PosixFdTable.describeForTest(reusedFd) >= 0, "reused fd recorded open");
    check(spawnCat(reusedFd, 0L, exit).equals("second\n") && exit[0] == 0,
        "reused fd inherits new file, exit=" + exit[0]);
    check(PosixFdOps.close(reusedFd) == 0, "close reused fd");
    // High-fd positive: dup2 the guest fd to 42 (> 9) and read it
    // back via /dev/fd/42 -- no shell multi-digit <&42 assumption.
    {
      int highBase = openGuest(tempText("high-fd\n"), 0);
      check(PosixFdTable.describeForTest(42) < 0, "fd 42 free before high-fd leg");
      check(PosixFdOps.dup2(highBase, 42L) == 42, "dup2 guest fd to 42 errno=" + DeviceErrno.get());
      check(spawnCat(42, 0L, exit).equals("high-fd\n") && exit[0] == 0,
          "fd 42 inherited under flags 0, exit=" + exit[0]);
      check(PosixFdOps.close(42) == 0, "close high fd 42");
      check(PosixFdOps.close(highBase) == 0, "close high-fd base fd");
    }
    // Regression (universal EBADF + darwin-5 ENOENT): a plain spawn
    // succeeds under both flag spellings (process010 rawSystem
    // true/false shape). Portable builtin true via /bin/sh: macOS
    // ships no /bin/true, so the old fixture path failed ENOENT.
    for (long flags : new long[] {0L, 1L}) {
      try (Fixture f = new Fixture("/bin/sh", "-c", "true")) {
        int h = f.call(f.argv, 0L, 1L, 2L, flags);
        check(h > 0, "true spawn flags=" + flags + " handle > 0 errno=" + DeviceErrno.get());
        check(DirectoryAndProcessOps.waitForProcess(h) == 0, "true exit 0 flags=" + flags);
      }
    }
    java.nio.file.Files.deleteIfExists(file);
  }

  // ---- stdio-source / internal-pipe close triad ----
  // Regression shape: an unconditional stdio-source exemption in
  // spawnChildCloseFds leaked the raw >=3 alias after adddup2 when
  // the source was host-only, internal, or CLOEXEC, and recorded
  // non-CLOEXEC internal parent ends were inherited outright.

  /** Spawn {@code sh -c 'cat /dev/fd/srcFd'} with stdin dup'd from
   *  srcFd and pipe stdout/stderr; returns stdout. The /dev/fd read
   *  proves the raw source number's retention without any shell
   *  multi-digit redirection assumption. */
  private static String spawnCatFromSource(int srcFd, long flags, int[] exitOut) {
    try (Fixture f = new Fixture("/bin/sh", "-c", "cat /dev/fd/" + srcFd)) {
      int h = f.call(f.argv, (long) srcFd, -1L, -1L, flags);
      check(h > 0, "source cat spawn flags=" + flags + " handle > 0 errno=" + DeviceErrno.get());
      NativeSegment buf = new NativeSegment(128L);
      StringBuilder got = new StringBuilder();
      try {
        long n;
        while ((n = PosixFdOps.read(f.outFd(1), buf.addr(0L), 128L)) > 0) {
          for (long i = 0; i < n; i++) got.append((char) buf.getByte(i));
        }
      } finally { buf.close(); }
      exitOut[0] = DirectoryAndProcessOps.waitForProcess(h);
      check(PosixFdOps.close(f.outFd(1)) == 0, "close stdout read end (source cat)");
      check(PosixFdOps.close(f.outFd(2)) == 0, "close stderr read end (source cat)");
      return got.toString();
    }
  }

  private static int[] pipePair() {
    NativeSegment seg = new NativeSegment(8L);
    check(PosixFdOps.pipe(Addr.box(seg, 0L)) == 0, "guest pipe created errno=" + DeviceErrno.get());
    int r = seg.getInt(0L);
    int w = seg.getInt(4L);
    check(r >= 3 && w >= 3, "pipe ends >= 3, got " + r + "," + w);
    return new int[] {r, w};
  }

  private static void runSourceCloseTriad() throws Exception {
    int[] exit = new int[1];
    // Pure close-set unit (discriminating vs the unconditional
    // stdio-source skip): 3 eligible guest inherits; 4 eligible
    // guest SOURCE alias inherits at its own number; 5 host-only
    // source closes after dup2; 6 internal pipe child end
    // (recorded, non-CLOEXEC, MallocOps pipe() shape) closes after
    // dup2; 7 internal pipe PARENT end (recorded, non-CLOEXEC)
    // closes outright; 8 CLOEXEC guest closes; 9 closed-at-verify
    // (flags -1) is never addclosed; 2 and a duplicate 4 are ignored;
    // 10 has NO verify entry (unverifiable, not closed-at-verify) and
    // must addclose in both modes (regression: the old -1 default
    // silently skipped it, inheriting an unverified fd).
    {
      java.util.List<Integer> enumerated = java.util.List.of(3, 4, 5, 6, 7, 8, 9, 10, 2, 4);
      java.util.Set<Integer> recorded = java.util.Set.of(3, 4, 6, 7, 8, 10);
      java.util.Map<Integer, Integer> flags = java.util.Map.of(
          3, 0, 4, 0, 5, 0, 6, 0, 7, 0, 8, (int) PosixFdOps.fdCloexec(), 9, -1);
      java.util.Set<Integer> internal = java.util.Set.of(6, 7);
      java.util.List<Integer> close0 = DirectoryAndProcessOps.spawnChildCloseFds(
          enumerated, recorded, flags, internal, false);
      check(close0.equals(java.util.List.of(5, 6, 7, 8, 10)),
          "close set flags0 == [5,6,7,8,10], got " + close0);
      java.util.List<Integer> close1 = DirectoryAndProcessOps.spawnChildCloseFds(
          enumerated, recorded, flags, internal, true);
      check(close1.equals(java.util.List.of(3, 4, 5, 6, 7, 8, 10)),
          "close set close_fds == [3,4,5,6,7,8,10], got " + close1);
    }
    // Pure Darwin inherit-set unit (CLOEXEC_DEFAULT/addinherit_np):
    // stdio inherit targets 0,2 named explicitly; eligible recorded
    // guests 3,4 inherited; internal 6, CLOEXEC 8, closed-at-verify
    // 10 (-1) and unverifiable 11 (no entry) omitted -- the kernel
    // default-closes them, no addclose EBADF surface. Host-only 5 is
    // absent from recorded, so never inherited at its raw number
    // (its dup2 stdio copy is the caller's explicit action).
    // close_fds=true drops every >=3 inherit but keeps 0,2.
    {
      java.util.Set<Integer> recorded = java.util.Set.of(3, 4, 6, 8, 10, 11);
      java.util.Map<Integer, Integer> flags = java.util.Map.of(
          0, 0, 2, 0, 3, 0, 4, 0, 6, 0, 8, (int) PosixFdOps.fdCloexec(), 10, -1);
      java.util.Set<Integer> internal = java.util.Set.of(6, 7);
      int[] stdio = {-1, 9, -1};
      java.util.List<Integer> inherit0 = DirectoryAndProcessOps.spawnChildInheritFds(
          recorded, flags, internal, false, stdio);
      check(inherit0.equals(java.util.List.of(0, 2, 3, 4)),
          "inherit set flags0 == [0,2,3,4], got " + inherit0);
      java.util.List<Integer> inherit1 = DirectoryAndProcessOps.spawnChildInheritFds(
          recorded, flags, internal, true, stdio);
      check(inherit1.equals(java.util.List.of(0, 2)),
          "inherit set close_fds == [0,2], got " + inherit1);
      // Eligible stdio SOURCE at its own number is retained (5
      // recorded here; dup2 copy plus inherit of the raw alias).
      java.util.List<Integer> inheritSrc = DirectoryAndProcessOps.spawnChildInheritFds(
          java.util.Set.of(5), java.util.Map.of(1, 0, 2, 0, 5, 0), java.util.Set.of(),
          false, new int[] {5, -1, -1});
      check(inheritSrc.equals(java.util.List.of(1, 2, 5)),
          "inherit set source == [1,2,5], got " + inheritSrc);
    }
    // Regression/+/- (Darwin closed stdio + wrapped interrupt):
    // a closed parent stdio target (F_GETFD word -1 for fd 1) was
    // named unconditionally in addinherit_np, failing the spawn
    // where the pre-CLOEXEC_DEFAULT path inherited the closed
    // stream unchanged; an unverifiable target (no F_GETFD entry)
    // must likewise be omitted, never named on missing evidence.
    // Omitting it yields a closed fd in the child under
    // CLOEXEC_DEFAULT, matching that old outcome. Positive: all
    // three verified-open targets are named.
    {
      int[] allInherit = {-1, -1, -1};
      java.util.List<Integer> closedStdio = DirectoryAndProcessOps.spawnChildInheritFds(
          java.util.Set.of(3), java.util.Map.of(0, 0, 1, -1, 2, 0, 3, 0),
          java.util.Set.of(), false, allInherit);
      check(closedStdio.equals(java.util.List.of(0, 2, 3)),
          "closed stdio omitted == [0,2,3], got " + closedStdio);
      java.util.List<Integer> openStdio = DirectoryAndProcessOps.spawnChildInheritFds(
          java.util.Set.of(3), java.util.Map.of(0, 0, 1, 0, 2, 0, 3, 0),
          java.util.Set.of(), false, allInherit);
      check(openStdio.equals(java.util.List.of(0, 1, 2, 3)),
          "open stdio named == [0,1,2,3], got " + openStdio);
      java.util.List<Integer> unverifiableStdio = DirectoryAndProcessOps.spawnChildInheritFds(
          java.util.Set.of(3), java.util.Map.of(0, 0, 2, 0, 3, 0),
          java.util.Set.of(), true, allInherit);
      check(unverifiableStdio.equals(java.util.List.of(0, 2)),
          "unverifiable stdio omitted == [0,2], got " + unverifiableStdio);
    }
    // Regression: fdFlags wraps an interrupted F_GETFD downcall in
    // IllegalStateException; the spawn caller must still publish
    // EINTR, not EIO. Positive: direct and wrapped interrupts map.
    // Negative: unrelated failures and null do not map to EINTR.
    check(DirectoryAndProcessOps.spawnInterrupted(new InterruptedException()),
        "direct interrupt maps to EINTR");
    check(DirectoryAndProcessOps.spawnInterrupted(new IllegalStateException(
        "F_GETFD downcall failed for fd 3", new InterruptedException())),
        "wrapped interrupt maps to EINTR");
    check(!DirectoryAndProcessOps.spawnInterrupted(
        new IllegalStateException("addinherit_np")), "unrelated failure is not EINTR");
    IllegalStateException first = new IllegalStateException();
    IllegalStateException second = new IllegalStateException(first);
    first.initCause(second);
    check(!DirectoryAndProcessOps.spawnInterrupted(first), "cyclic cause graph is not EINTR");
    check(!DirectoryAndProcessOps.spawnInterrupted(new IllegalStateException(
        new RuntimeException(new InterruptedException()))), "unrelated nested interrupt is not EINTR");
    check(!DirectoryAndProcessOps.spawnInterrupted(null), "null is not EINTR");
    // Pure incarnation unit: only the claim whose live epoch still
    // matches stays internal; a reused number (7: 20 -> 99) and a
    // vanished number (12, absent live) drop out fail-closed.
    {
      java.util.Map<Integer, Long> captured = java.util.Map.of(6, 10L, 7, 20L, 12, 30L);
      java.util.Map<Integer, Long> live = java.util.Map.of(6, 10L, 7, 99L);
      check(DirectoryAndProcessOps.effectiveInternalFds(captured, live)
          .equals(java.util.Set.of(6)), "effective internal == {6}");
    }
    java.nio.file.Path file = tempText("src-ok\n");
    // Negative/regression: a HOST-ONLY stdio source (record dropped)
    // is closed at its raw number after dup2 -- the child still gets
    // stdin from the dup, but `cat /dev/fd/fd` must fail. Under the old
    // unconditional skip the leaked raw fd made cat succeed.
    int hostSrc = openGuest(file, 0);
    PosixFdTable.forgetForTest(hostSrc);
    check(spawnCatFromSource(hostSrc, 0L, exit).isEmpty() && exit[0] != 0,
        "host-only source raw fd closed after dup2, exit=" + exit[0]);
    check(PosixFdOps.close(hostSrc) == 0, "close host-only source fd");
    // Positive: an ELIGIBLE recorded non-CLOEXEC guest source keeps
    // its own number (stock dup2-only semantics), so `cat /dev/fd/fd`
    // reads the file; the same source under close_fds=0x1 is closed.
    int guestSrc = openGuest(file, 0);
    check(spawnCatFromSource(guestSrc, 0L, exit).equals("src-ok\n") && exit[0] == 0,
        "eligible guest source retained at own number, exit=" + exit[0]);
    check(spawnCatFromSource(guestSrc, 1L, exit).isEmpty() && exit[0] != 0,
        "close_fds closes guest source raw fd, exit=" + exit[0]);
    check(PosixFdOps.close(guestSrc) == 0, "close guest source fd");
    // Close/reuse through a SOURCE: predecessor closed, number may be
    // recycled for a new file; spawn must read the live registry.
    int pred = openGuest(tempText("pred-src\n"), 0);
    check(PosixFdOps.close(pred) == 0, "close predecessor source fd");
    int reused = openGuest(tempText("reused-src\n"), 0);
    check(spawnCatFromSource(reused, 0L, exit).equals("reused-src\n") && exit[0] == 0,
        "reused source inherits new file, exit=" + exit[0]);
    check(PosixFdOps.close(reused) == 0, "close reused source fd");
    // Internal-pipe self-hang (MallocOps acquisition shape): plain
    // PosixFdOps.pipe() ends are recorded non-CLOEXEC; threaded as
    // internal, BOTH ends close in the child, so `cat` sees EOF
    // when the parent closes the write end instead of holding its
    // own write end open and hanging forever.
    {
      int[] inPipe = pipePair();
      int[] outPipe = pipePair();
      java.util.Set<Integer> internal = java.util.Set.of(inPipe[0], inPipe[1], outPipe[0], outPipe[1]);
      long h = DirectoryAndProcessOps.spawnProcessFdFlags(
          new String[] {"/bin/sh", "-c", "cat"}, null,
          inPipe[0], outPipe[1], -1, null, false, false, false, internal);
      check(h > 0, "internal-pipe cat spawn handle > 0 errno=" + DeviceErrno.get());
      // Release the parent's copies of the child's endpoints before
      // reading to EOF. Only an inherited writer can then delay EOF.
      check(PosixFdOps.close(inPipe[0]) == 0, "close internal stdin read end (parent copy)");
      check(PosixFdOps.close(outPipe[1]) == 0, "close internal stdout write end (parent copy)");
      NativeSegment buf = new NativeSegment(16L);
      try {
        byte[] bytes = "self-ok\n".getBytes(StandardCharsets.UTF_8);
        for (int i = 0; i < bytes.length; i++) buf.setByte(i, bytes[i]);
        check(PosixFdOps.write(inPipe[1], buf.addr(0L), bytes.length) == bytes.length,
            "write internal stdin pipe");
      } finally { buf.close(); }
      check(PosixFdOps.close(inPipe[1]) == 0, "close internal stdin write end");
      NativeSegment rbuf = new NativeSegment(64L);
      StringBuilder got = new StringBuilder();
      try {
        long n;
        while ((n = PosixFdOps.read(outPipe[0], rbuf.addr(0L), 64L)) > 0) {
          for (long i = 0; i < n; i++) got.append((char) rbuf.getByte(i));
        }
        check(n == 0, "internal pipe reached EOF");
      } finally { rbuf.close(); }
      check(got.toString().equals("self-ok\n"), "internal pipe bytes, got '" + got + "'");
      check(DirectoryAndProcessOps.waitForProcess(h) == 0, "internal pipe cat exit 0");
      check(PosixFdOps.close(outPipe[0]) == 0, "close internal stdout read end");
    }
    // Concurrent guest mirror: a second thread dup+closes aliases of
    // the inherited guest fd while the main thread spawns readers.
    // Every PosixFdOps op and the whole spawn snapshot hold the fd
    // lifecycle lock, so each spawn still inherits the live file.
    {
      int mirrorFd = openGuest(file, 0);
      java.util.concurrent.atomic.AtomicBoolean mirrorFailed = new java.util.concurrent.atomic.AtomicBoolean(false);
      Thread mirror = new Thread(() -> {
        for (int i = 0; i < 50 && !mirrorFailed.get(); i++) {
          int alias = PosixFdOps.dup(mirrorFd);
          if (alias < 3 || PosixFdOps.close(alias) != 0) {
            mirrorFailed.set(true);
          }
        }
      });
      mirror.start();
      for (int i = 0; i < 10; i++) {
        // Fresh description per spawn (inherited fds share the file
        // offset, so a reused fd would read EOF after iteration 0).
        int eachFd = openGuest(file, 0);
        check(spawnCat(eachFd, 0L, exit).equals("src-ok\n") && exit[0] == 0,
            "concurrent mirror spawn " + i + " inherits live file, exit=" + exit[0]);
        check(PosixFdOps.close(eachFd) == 0, "close per-iteration guest fd");
      }
      mirror.join(10000L);
      check(!mirror.isAlive(), "mirror thread finished");
      check(!mirrorFailed.get(), "mirror dup/close succeeded");
      check(PosixFdOps.close(mirrorFd) == 0, "close mirror guest fd");
    }
    java.nio.file.Files.deleteIfExists(file);
  }

  // ---- legacy MallocOps C-helper leg triad ----
  // The explicit C pipes/stdio leg (runInteractiveProcess intercept):
  // unknown flag bits used to be truncated/advisory and parent pipe
  // ends leaked recorded on spawn failure. The positive case uses
  // explicit dup'd pipe stdio (fd 0/1), never a /bin/sh high-fd
  // redirection assumption.

  // The legacy API writes an unregistered pointer word. Check that it
  // names the expected static segment before reading that segment through
  // its owner. A broken return value must never authorize a memory read.
  private static String ripFailure(long pointer, String fieldName) {
    try {
      java.lang.reflect.Field field = MallocOps.class.getDeclaredField(fieldName);
      field.setAccessible(true);
      var message = (java.lang.foreign.MemorySegment) field.get(null);
      check(pointer == message.address(), "failedDoing did not publish " + fieldName);
      return message.getString(0L, StandardCharsets.UTF_8);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("missing failedDoing storage", e);
    }
  }

  private static long ripSpawn(Fixture f, long in, long out, long err, long flags) {
    Object ret = MallocOps.invokeForeign("runInteractiveProcess",
        "addr,addr,addr->int64",
        new Object[] {f.argv, Addr.nullAddr(), null,
            in, out, err,
            f.outSeg.addr(0L), f.outSeg.addr(4L), f.outSeg.addr(8L),
            Addr.nullAddr(), Addr.nullAddr(), flags, f.failedSeg.addr(0L)});
    check(ret instanceof Number, "rip leg answered a number, got " + ret);
    return ((Number) ret).longValue();
  }

  private static void runLegacyRipTriad() throws Exception {
    // Positive: explicit C pipes, /bin/sh -c cat on dup'd stdio.
    try (Fixture f = new Fixture("/bin/sh", "-c", "cat")) {
      f.failedSeg.setLong(0L, 0L);
      long h = ripSpawn(f, -1L, -1L, -2L, 0L);
      check(h > 0, "rip pipe spawn handle > 0 errno=" + DeviceErrno.get());
      check(f.failedPtr() == 0L, "rip success writes no failedDoing");
      check(f.outFd(0) >= 3 && f.outFd(1) >= 3 && f.outFd(2) == -1,
          "rip parent ends published, got " + f.outFd(0) + "," + f.outFd(1) + "," + f.outFd(2));
      NativeSegment buf = new NativeSegment(16L);
      try {
        byte[] bytes = "rip-ok\n".getBytes(StandardCharsets.UTF_8);
        for (int i = 0; i < bytes.length; i++) buf.setByte(i, bytes[i]);
        check(PosixFdOps.write(f.outFd(0), buf.addr(0L), bytes.length) == bytes.length,
            "write rip stdin pipe");
      } finally { buf.close(); }
      check(PosixFdOps.close(f.outFd(0)) == 0, "close rip stdin write end");
      NativeSegment rbuf = new NativeSegment(64L);
      StringBuilder got = new StringBuilder();
      try {
        long n;
        while ((n = PosixFdOps.read(f.outFd(1), rbuf.addr(0L), 64L)) > 0) {
          for (long i = 0; i < n; i++) got.append((char) rbuf.getByte(i));
        }
        check(n == 0, "internal pipe reached EOF");
      } finally { rbuf.close(); }
      check(got.toString().equals("rip-ok\n"), "rip pipe bytes, got '" + got + "'");
      check(DirectoryAndProcessOps.waitForProcess(h) == 0, "rip cat exit 0");
      check(PosixFdOps.close(f.outFd(1)) == 0, "close rip stdout read end");
    }
    // Negative: unknown flags bit 0x40 refuses EINVAL before any pipe
    // is created (regression: the legacy leg truncated/advised it
    // and spawned anyway). No fd number is recorded or published.
    try (Fixture f = new Fixture("/bin/sh", "-c", "true")) {
      java.util.Set<Integer> before = PosixFdTable.openRecordedFdsAtLeast3();
      long h = ripSpawn(f, -1L, -1L, -1L, 0x40L);
      check(h == DirectoryAndProcessOps.INVALID_HANDLE, "rip flags 0x40 refused, got " + h);
      check(DeviceErrno.get() == 22, "rip flags EINVAL, got " + DeviceErrno.get());
      check(f.failedPtr() != 0L && f.outFd(0) == -99, "rip flags failedDoing set, nothing published");
      check(PosixFdTable.openRecordedFdsAtLeast3().equals(before),
          "rip flags refusal created no recorded fd");
    }
    // Regression: a failed spawn (missing program) after explicit
    // pipe creation publishes nothing and leaks no parent end.
    try (Fixture f = new Fixture("/nonexistent-prog-process59-rip")) {
      java.util.Set<Integer> before = PosixFdTable.openRecordedFdsAtLeast3();
      long h = ripSpawn(f, -1L, -1L, -1L, 0L);
      check(h == DirectoryAndProcessOps.INVALID_HANDLE, "rip missing program refused, got " + h);
      check(f.failedPtr() != 0L && f.outFd(1) == -99, "rip failure failedDoing set, nothing published");
      check(ripFailure(f.failedPtr(), "RIP_FAIL_EXEC")
          .equals("exec"), "rip failedDoing names the exec step bare");
      java.util.Set<Integer> after = PosixFdTable.openRecordedFdsAtLeast3();
      check(after.equals(before),
          "rip failure leaked no parent pipe end: before=" + before + " after=" + after);
    }
    // Regression (failing-first on the shared-cell shape): empty argv
    // never reached an exec attempt, so it keeps the exact
    // pre-existing spawn-failure sentence instead of the bare "exec"
    // that the shared RIP_FAIL_SPAWN cell published for it. The pipe
    // and /dev/null-open failures share that same restored cell in
    // MallocOps; they need fd exhaustion to trigger and are not
    // forced here. errno is not pinned: this leg sets none on this
    // path, exactly as before.
    try (Fixture f = new Fixture()) {
      long h = ripSpawn(f, -1L, -1L, -1L, 0L);
      check(h == DirectoryAndProcessOps.INVALID_HANDLE, "rip empty argv refused, got " + h);
      check(f.failedPtr() != 0L && f.outFd(1) == -99, "rip empty argv failedDoing set, nothing published");
      check(ripFailure(f.failedPtr(), "RIP_FAIL_SPAWN")
          .equals("runInteractiveProcess: spawn failed"),
          "rip empty argv keeps its exact failure, not exec");
    }
  }
}
