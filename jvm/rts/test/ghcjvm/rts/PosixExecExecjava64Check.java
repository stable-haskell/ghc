// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;

/**
 * {@link PosixExecOps#execvpe} triad (slot execjava64): the pinned
 * {@code __hsunix_execvpe} leg over real libc FFM. Every downcall here
 * targets a guaranteed-absent program (an absent absolute path, or a
 * bare absent name searched in an absent {@code PATH} directory), so
 * the exec always fails {@code ENOENT} and no process replacement ever
 * happens in the test process. Malformed guest spans must refuse before
 * any syscall with the errno cell untouched.
 */
public final class PosixExecExecjava64Check {
  private PosixExecExecjava64Check() {}

  private static int passed, failed;
  private static NativeSegment seg;
  private static Addr argvArr, envArr, argvEmpty;
  private interface Case { void run() throws Throwable; }

  public static void main(String[] args) throws Throwable {
    seg = new NativeSegment(8192);
    try {
      run("regression.pure-profile-refuses", PosixExecExecjava64Check::pureRefuses);
      PosixExecOps.selectNativeProfile();
      run("regression.absent-slash-enoent", PosixExecExecjava64Check::absentSlash);
      run("positive.absent-bare-path-search", PosixExecExecjava64Check::absentBare);
      run("positive.empty-argv-einval", PosixExecExecjava64Check::emptyArgv);
      run("negative.null-path-refused", PosixExecExecjava64Check::nullPath);
      run("negative.pure-path-refused", PosixExecExecjava64Check::purePath);
      run("negative.unterminated-array-refused", PosixExecExecjava64Check::unterminatedArray);
      run("negative.unterminated-string-refused", PosixExecExecjava64Check::unterminatedString);
    } finally {
      seg.close();
    }
    System.out.println("posexec64 passed=" + passed + " failed=" + failed);
    if (failed != 0) System.exit(1);
  }
  private static void run(String n, Case b) {
    try { b.run(); passed++; System.out.println("ok " + n); }
    catch (Throwable t) { failed++; System.out.println("FAIL " + n + " :: " + t); }
  }
  private static void req(boolean c, String d) { if (!c) throw new AssertionError(d); }

  private static Addr put(long off, String s) {
    byte[] b = s.getBytes(StandardCharsets.UTF_8);
    for (int i = 0; i < b.length; i++) seg.setByte(off + i, b[i]);
    seg.setByte(off + b.length, (byte) 0);
    return seg.addr(off);
  }

  /** One-element argv/envp arrays at fixed offsets in the shared segment. */
  private static void buildArrays(String prog0, String envEntry) {
    Addr prog = put(512, prog0);
    Addr env = put(1024, envEntry);
    argvArr = seg.addr(2048);
    NativePointerStoreOps.writeAddrOff(argvArr, 0, prog);
    NativePointerStoreOps.writeAddrOff(argvArr, 1, Addr.nullAddr());
    envArr = seg.addr(3072);
    NativePointerStoreOps.writeAddrOff(envArr, 0, env);
    NativePointerStoreOps.writeAddrOff(envArr, 1, Addr.nullAddr());
    argvEmpty = seg.addr(4096);
    NativePointerStoreOps.writeAddrOff(argvEmpty, 0, Addr.nullAddr());
  }

  private static String expectRefused(Addr p, Addr a, Addr e) {
    try {
      PosixExecOps.execvpe(p, a, e);
    } catch (IllegalStateException ex) {
      return ex.getMessage();
    }
    throw new AssertionError("did not refuse");
  }
  private static void pureRefuses() {
    req(!PosixExecOps.isNativeProfile(), "native profile already selected");
    DeviceErrno.set(77);
    String msg = expectRefused(null, null, null);
    req(msg.startsWith("REFUSED:") && msg.contains("native profile"), "msg=" + msg);
    req(DeviceErrno.get() == 77, "errno touched: " + DeviceErrno.get());
  }
  private static void absentSlash() throws Throwable {
    Path absent = Files.createTempDirectory("posexec64").resolve("absent-execjava64-prog");
    buildArrays(absent.toString(), "PATH=/nonexistent-execjava64-dir");
    int rc = PosixExecOps.execvpe(put(64, absent.toString()), argvArr, envArr);
    req(rc == -1, "rc=" + rc);
    req(DeviceErrno.get() == 2, "errno=" + DeviceErrno.get()); // ENOENT
  }
  private static void absentBare() throws Throwable {
    Path absentDir = Files.createTempDirectory("posexec64").resolve("absent-dir");
    buildArrays("absent-execjava64-prog-bare", "PATH=" + absentDir);
    int rc = PosixExecOps.execvpe(put(64, "absent-execjava64-prog-bare"), argvArr, envArr);
    req(rc == -1, "rc=" + rc);
    req(DeviceErrno.get() == 2, "errno=" + DeviceErrno.get()); // ENOENT
  }
  private static void emptyArgv() throws Throwable {
    Path absent = Files.createTempDirectory("posexec64").resolve("absent-execjava64-prog");
    buildArrays("x", "PATH=/nonexistent-execjava64-dir");
    int rc = PosixExecOps.execvpe(put(64, absent.toString()), argvEmpty, envArr);
    req(rc == -1, "rc=" + rc);
    req(DeviceErrno.get() == DeviceErrno.EINVAL, "errno=" + DeviceErrno.get());
  }

  private static void nullPath() {
    buildArrays("absent-execjava64-prog", "PATH=/nonexistent-execjava64-dir");
    DeviceErrno.set(77);
    String msg = expectRefused(Addr.nullAddr(), argvArr, envArr);
    req(msg.startsWith("REFUSED:"), "msg=" + msg);
    req(DeviceErrno.get() == 77, "errno touched: " + DeviceErrno.get());
  }

  private static void purePath() {
    buildArrays("absent-execjava64-prog", "PATH=/nonexistent-execjava64-dir");
    DeviceErrno.set(77);
    String msg = expectRefused(Addr.pure(4096), argvArr, envArr);
    req(msg.startsWith("REFUSED:"), "msg=" + msg);
    req(DeviceErrno.get() == 77, "errno touched: " + DeviceErrno.get());
  }

  private static void unterminatedArray() {
    try (NativeSegment small = new NativeSegment(8)) {
      buildArrays("absent-execjava64-prog", "PATH=/nonexistent-execjava64-dir");
      NativePointerStoreOps.writeAddrOff(small.addr(0), 0, seg.addr(512));
      DeviceErrno.set(77);
      String msg = expectRefused(seg.addr(512), small.addr(0), envArr);
      req(msg.startsWith("REFUSED:") && msg.contains("terminator"), "msg=" + msg);
      req(DeviceErrno.get() == 77, "errno touched: " + DeviceErrno.get());
    }
  }

  private static void unterminatedString() {
    try (NativeSegment small = new NativeSegment(16)) {
      for (int i = 0; i < 16; i++) small.setByte(i, (byte) 'x');
      buildArrays("absent-execjava64-prog", "PATH=/nonexistent-execjava64-dir");
      DeviceErrno.set(77);
      String msg = expectRefused(small.addr(0), argvArr, envArr);
      req(msg.startsWith("REFUSED:") && msg.contains("NUL"), "msg=" + msg);
      req(DeviceErrno.get() == 77, "errno touched: " + DeviceErrno.get());
    }
  }
}
