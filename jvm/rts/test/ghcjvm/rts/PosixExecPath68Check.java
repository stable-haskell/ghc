// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;

/**
 * PATH-semantics triad (slot execpath68) for {@link PosixExecOps}: the
 * bare-name search PATH is the guest-visible inherited PATH
 * ({@link EnvOps} overlay/tombstones over the host snapshot); the
 * explicit replacement {@code envp} controls the new environment only,
 * never the search. On Darwin, guest-unset PATH answers {@code ":" +
 * confstr(_CS_PATH)} for {@code execvpe} and the default path alone
 * for {@code execvp}. Every downcall targets a private temporary
 * non-executable file (EACCES) or an absent name (ENOENT), so no
 * successful image ever replaces this test process.
 */
public final class PosixExecPath68Check {
  private PosixExecPath68Check() {}
  private static int passed, failed;
  private static NativeSegment seg;
  private static Addr argvArr, envArr, argvEmpty;
  private static String hostPath;
  private interface Case { void run() throws Throwable; }
  public static void main(String[] args) throws Throwable {
    hostPath = System.getenv("PATH");
    seg = new NativeSegment(8200L + (hostPath == null ? 0 : hostPath.getBytes(StandardCharsets.UTF_8).length));
    try {
      run("regression.pure-profile-refuses", PosixExecPath68Check::pureRefuses);
      PosixFdOps.selectNativeProfile(); PosixExecOps.selectNativeProfile();
      run("regression.guest-path-beats-envp-path", PosixExecPath68Check::guestBeatsEnvp);
      run("regression.envp-path-not-searched", PosixExecPath68Check::envpNotSearched);
      run("positive.guest-path-when-envp-no-path", PosixExecPath68Check::guestWhenEnvpNoPath);
      run("regression.unset-path-execvpe-platform", PosixExecPath68Check::unsetExecvpeCwd);
      run("regression.unset-path-execvp-defpath-only", PosixExecPath68Check::unsetExecvpDefpath);
      run("positive.empty-argv-einval-preserved", PosixExecPath68Check::emptyArgv);
      run("negative.null-envp-refused", PosixExecPath68Check::nullEnvp);
    } finally { restoreGuestPath(); seg.close(); }
    System.out.println("posexec68 passed=" + passed + " failed=" + failed);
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
  private static void arrays(String prog0, String... envEntries) {
    argvArr = seg.addr(2048);
    NativePointerStoreOps.writeAddrOff(argvArr, 0, put(512, prog0));
    NativePointerStoreOps.writeAddrOff(argvArr, 1, Addr.nullAddr());
    envArr = seg.addr(3072);
    for (int i = 0; i < envEntries.length; i++)
      NativePointerStoreOps.writeAddrOff(envArr, i, put(1024 + 256L * i, envEntries[i]));
    NativePointerStoreOps.writeAddrOff(envArr, envEntries.length, Addr.nullAddr());
    argvEmpty = seg.addr(4096);
    NativePointerStoreOps.writeAddrOff(argvEmpty, 0, Addr.nullAddr());
  }
  private static Path dirWithNonexec(String fileName) throws Throwable {
    Path dir = Files.createTempDirectory("posexec68");
    Path f = dir.resolve(fileName);
    Files.write(f, new byte[] {'x', '\n'});
    f.toFile().setExecutable(false, false);
    return dir;
  }
  private static void setGuestPath(String v) { req(EnvOps.putenv(put(6144, "PATH=" + v)) == 0, "guest PATH putenv failed"); }
  private static void restoreGuestPath() {
    if (hostPath != null) EnvOps.putenv(put(8192, "PATH=" + hostPath));
    else EnvOps.unsetenv(put(6144, "PATH"));
  }
  private static String saveCwd() {
    Addr out = PosixCwdOps.getcwd(seg.addr(7000), 1000);
    req(!(out.profile() == Addr.Profile.PURE && out.token == 0), "getcwd null");
    StringBuilder sb = new StringBuilder();
    for (int i = 0; seg.getByte(7000 + i) != 0; i++) sb.append((char) seg.getByte(7000 + i));
    return sb.toString();
  }
  private static void chdirBack(String where) { req(PosixCwdOps.chdir(put(6144, where)) == 0, "chdir restore failed"); }
  private static void expectErrno(int rc, int errno) { req(rc == -1 && DeviceErrno.get() == errno, "rc=" + rc + " errno=" + DeviceErrno.get()); }
  private interface ExecCall { int run(); }
  private static void unsetPathInTempCwd(ExecCall c, int errno) throws Throwable {
    String saved = saveCwd();
    try {
      req(PosixCwdOps.chdir(put(6144, dirWithNonexec("prog68cwd").toString())) == 0, "chdir temp failed");
      req(EnvOps.unsetenv(put(6144, "PATH")) == 0, "guest PATH unsetenv failed");
      arrays("prog68cwd", "X=1");
      expectErrno(c.run(), errno);
    } finally { chdirBack(saved); restoreGuestPath(); }
  }
  private static void pureRefuses() {
    req(!PosixExecOps.isNativeProfile(), "native profile already selected");
    DeviceErrno.set(77);
    try {
      PosixExecOps.execvpe(null, null, null);
      throw new AssertionError("did not refuse");
    } catch (IllegalStateException ex) {
      req(ex.getMessage().startsWith("REFUSED:") && ex.getMessage().contains("native profile"), "msg=" + ex.getMessage());
    }
    req(DeviceErrno.get() == 77, "errno touched: " + DeviceErrno.get());
  }
  private static void guestBeatsEnvp() throws Throwable {
    Path absentDir = Files.createTempDirectory("posexec68").resolve("absent-dir");
    setGuestPath(dirWithNonexec("prog68x").toString());
    arrays("prog68x", "PATH=" + absentDir, "X=1");
    expectErrno(PosixExecOps.execvpe(put(64, "prog68x"), argvArr, envArr), 13); // EACCES via guest PATH
  }
  private static void envpNotSearched() throws Throwable {
    Path absentDir = Files.createTempDirectory("posexec68").resolve("absent-dir");
    setGuestPath(absentDir.toString());
    arrays("prog68x", "PATH=" + dirWithNonexec("prog68x"), "X=1");
    expectErrno(PosixExecOps.execvpe(put(64, "prog68x"), argvArr, envArr), 2); // ENOENT: envp PATH not searched
  }
  private static void guestWhenEnvpNoPath() throws Throwable {
    setGuestPath(dirWithNonexec("prog68x").toString());
    arrays("prog68x", "X=1");
    expectErrno(PosixExecOps.execvpe(put(64, "prog68x"), argvArr, envArr), 13); // EACCES via guest PATH
  }
  private static void unsetExecvpeCwd() throws Throwable {
    unsetPathInTempCwd(() -> PosixExecOps.execvpe(put(64, "prog68cwd"), argvArr, envArr),
        PosixLibcLookup.isDarwinOs(System.getProperty("os.name", "")) ? 13 : 2);
  }
  private static void unsetExecvpDefpath() throws Throwable {
    // ENOENT: native execvp unset form is the default path alone (no cwd element).
    unsetPathInTempCwd(() -> PosixExecOps.execvp(put(64, "prog68cwd"), argvArr), 2);
  }
  private static void emptyArgv() throws Throwable {
    setGuestPath(Files.createTempDirectory("posexec68").toString());
    arrays("prog68x", "X=1");
    int rc = PosixExecOps.execvpe(put(64, "prog68x"), argvEmpty, envArr);
    req(rc == -1 && DeviceErrno.get() == DeviceErrno.EINVAL, "rc=" + rc + " errno=" + DeviceErrno.get());
  }
  private static void nullEnvp() throws Throwable {
    setGuestPath(Files.createTempDirectory("posexec68").toString());
    arrays("prog68x", "X=1");
    DeviceErrno.set(77);
    try {
      PosixExecOps.execvpe(put(64, "prog68x"), argvArr, Addr.nullAddr());
      throw new AssertionError("did not refuse");
    } catch (IllegalStateException ex) {
      req(ex.getMessage().startsWith("REFUSED:"), "msg=" + ex.getMessage());
    }
    req(DeviceErrno.get() == 77, "errno touched: " + DeviceErrno.get());
  }
}
