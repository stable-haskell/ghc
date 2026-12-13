// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
/**
 * {@code execv}/{@code execvp}/{@code execve} triad (slot execmore66).
 * Every downcall targets an absent program or a non-executable file,
 * so no process replacement happens here. {@code execvp} honours the
 * guest {@link EnvOps} PATH (mode-0644 file answers {@code EACCES});
 * {@code execv}/{@code execve} never PATH-search (same setup: {@code ENOENT}).
 */
public final class PosixExecExecmore66Check {
  private PosixExecExecmore66Check() {}
  private static int passed, failed;
  private static NativeSegment seg;
  private static Addr argvArr, envArr, argvEmpty;
  private interface Case { void run() throws Throwable; }
  public static void main(String[] args) throws Throwable {
    seg = new NativeSegment(8192);
    try {
      run("regression.pure-profile-refuses", PosixExecExecmore66Check::pureRefuses);
      PosixExecOps.selectNativeProfile();
      run("positive.execve-absent-absolute-enoent", PosixExecExecmore66Check::execveAbsent);
      run("positive.execve-no-path-search", PosixExecExecmore66Check::execveNoSearch);
      run("positive.execv-absent-absolute-enoent", PosixExecExecmore66Check::execvAbsent);
      run("positive.execv-no-path-search", PosixExecExecmore66Check::execvNoSearch);
      run("positive.execvp-guest-path-eacces", PosixExecExecmore66Check::execvpGuestPath);
      run("positive.execvp-absent-bare-enoent", PosixExecExecmore66Check::execvpAbsent);
      run("positive.empty-argv-einval", PosixExecExecmore66Check::emptyArgv);
      run("negative.null-envp-execve-refused", PosixExecExecmore66Check::nullEnvp);
      run("negative.pure-path-execv-refused", PosixExecExecmore66Check::purePath);
      run("negative.null-argv-execvp-refused", PosixExecExecmore66Check::nullArgv);
    } finally { seg.close(); }
    System.out.println("posexec66 passed=" + passed + " failed=" + failed); if (failed != 0) System.exit(1);
  }
  private static void run(String n, Case b) {
    try { b.run(); passed++; System.out.println("ok " + n); } catch (Throwable t) { failed++; System.out.println("FAIL " + n + " :: " + t); }
  }
  private static void req(boolean c, String d) { if (!c) throw new AssertionError(d); }
  private static Addr put(long off, String s) {
    byte[] b = s.getBytes(StandardCharsets.UTF_8);
    for (int i = 0; i < b.length; i++) seg.setByte(off + i, b[i]);
    seg.setByte(off + b.length, (byte) 0);
    return seg.addr(off);
  }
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
  private static Path pathDirWithNonexec(String fileName) throws Throwable {
    Path dir = Files.createTempDirectory("posexec66");
    Path f = dir.resolve(fileName);
    Files.write(f, new byte[] {'x', '\n'});
    f.toFile().setExecutable(false, false);
    return dir;
  }
  private static void setGuestPath(Path dir) {
    req(EnvOps.putenv(put(6144, "PATH=" + dir)) == 0, "guest PATH putenv failed");
  }
  private static void pureRefuses() {
    req(!PosixExecOps.isNativeProfile(), "native profile already selected");
    DeviceErrno.set(77);
    try {
      PosixExecOps.execve(null, null, null);
      throw new AssertionError("did not refuse");
    } catch (IllegalStateException ex) {
      req(ex.getMessage().startsWith("REFUSED:")
          && ex.getMessage().contains("native profile"), "msg=" + ex.getMessage());
    }
    req(DeviceErrno.get() == 77, "errno touched: " + DeviceErrno.get());
  }
  private interface Call { int run(); }
  private static void expectEnoent(Call c) {
    int rc = c.run();
    req(rc == -1 && DeviceErrno.get() == 2, "rc=" + rc + " errno=" + DeviceErrno.get());
  }
  private static void execveAbsent() throws Throwable {
    String a = Files.createTempDirectory("posexec66").resolve("absent-execmore66-prog").toString();
    buildArrays(a, "PATH=/nonexistent-execmore66-dir");
    expectEnoent(() -> PosixExecOps.execve(put(64, a), argvArr, envArr));
  }
  private static void execveNoSearch() throws Throwable {
    buildArrays("prog66x", "PATH=" + pathDirWithNonexec("prog66x"));
    expectEnoent(() -> PosixExecOps.execve(put(64, "prog66x"), argvArr, envArr));
  }
  private static void execvAbsent() throws Throwable {
    String a = Files.createTempDirectory("posexec66").resolve("absent-execmore66-prog").toString();
    buildArrays(a, "X=1");
    expectEnoent(() -> PosixExecOps.execv(put(64, a), argvArr));
  }
  private static void execvNoSearch() throws Throwable {
    setGuestPath(pathDirWithNonexec("prog66x"));
    buildArrays("prog66x", "X=1");
    expectEnoent(() -> PosixExecOps.execv(put(64, "prog66x"), argvArr));
  }
  private static void execvpGuestPath() throws Throwable {
    Path dir = pathDirWithNonexec("prog66x");
    setGuestPath(dir);
    buildArrays("prog66x", "X=1");
    int rc = PosixExecOps.execvp(put(64, "prog66x"), argvArr);
    req(rc == -1, "rc=" + rc);
    req(DeviceErrno.get() == 13, "errno=" + DeviceErrno.get()); // EACCES via guest PATH
    req(argvArr.readAddrOff(0).token == 512, "argv[0] cell changed");
    req(seg.getByte(512) == (byte) 'p' && seg.getByte(518) == (byte) 'x'
        && seg.getByte(519) == (byte) 0, "argv[0] bytes changed");
  }
  private static void execvpAbsent() throws Throwable {
    Path absentDir = Files.createTempDirectory("posexec66").resolve("absent-dir");
    setGuestPath(absentDir);
    buildArrays("absent-execmore66-prog-bare", "X=1");
    int rc = PosixExecOps.execvp(put(64, "absent-execmore66-prog-bare"), argvArr);
    req(rc == -1 && DeviceErrno.get() == 2, "rc=" + rc + " errno=" + DeviceErrno.get());
  }
  private static void emptyArgv() {
    buildArrays("x", "X=1");
    int rc = PosixExecOps.execvp(put(64, "prog66x"), argvEmpty);
    req(rc == -1, "rc=" + rc);
    req(DeviceErrno.get() == DeviceErrno.EINVAL, "errno=" + DeviceErrno.get());
  }
  private static void expectRefused77(Call c) {
    DeviceErrno.set(77);
    try { c.run(); throw new AssertionError("did not refuse"); }
    catch (IllegalStateException ex) {
      req(ex.getMessage().startsWith("REFUSED:"), "msg=" + ex.getMessage());
    }
    req(DeviceErrno.get() == 77, "errno touched: " + DeviceErrno.get());
  }
  private static void nullEnvp() {
    buildArrays("absent-execmore66-prog", "X=1");
    expectRefused77(() -> PosixExecOps.execve(put(64, "absent-execmore66-prog"), argvArr, Addr.nullAddr()));
  }
  private static void purePath() {
    buildArrays("absent-execmore66-prog", "X=1");
    expectRefused77(() -> PosixExecOps.execv(Addr.pure(4096), argvArr));
  }
  private static void nullArgv() {
    buildArrays("absent-execmore66-prog", "X=1");
    expectRefused77(() -> PosixExecOps.execvp(put(64, "absent-execmore66-prog"), Addr.nullAddr()));
  }
}
