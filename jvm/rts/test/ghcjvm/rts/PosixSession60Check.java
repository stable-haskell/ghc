// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.concurrent.TimeUnit;
/** PosixSessionOps triad (pgid60): regression = pinned setpgid/setsid
 * legs exist and refuse foreign targets instead of the old unsupported
 * refusal; positive = real setsid/setpgid in an isolated child JVM
 * (own process only, parent pgid verified unchanged); negative =
 * other-pid/negative-id/profile inputs fail closed, kernel EINVAL. */
public final class PosixSession60Check {
  private PosixSession60Check() {}
  private static void check(boolean ok, String msg) {
    if (!ok) throw new AssertionError("FAIL: " + msg);
  }
  private static void expectRefuse(String msg, Runnable body) {
    try {
      body.run();
    } catch (IllegalStateException e) {
      check(e.getMessage() != null && e.getMessage().contains("REFUSED"),
          msg + ": REFUSED expected");
      return;
    }
    throw new AssertionError("FAIL: " + msg + ": expected refusal, call succeeded");
  }
  public static void main(String[] args) throws Exception {
    PosixFdOps.selectNativeProfile();
    if (args.length > 0 && args[0].equals("probe")) {
      probe(Integer.parseInt(args[1]), Boolean.parseBoolean(args[2]));
      return;
    }
    // Hermetic seams (no session syscall in the host process).
    check(PosixSessionOps.profileFor("Mac OS X", "aarch64")
        .equals(PosixSessionOps.DARWIN64), "darwin profile");
    check(PosixSessionOps.profileFor("Linux", "x86_64")
        .equals(PosixSessionOps.LINUX64), "linux profile");
    expectRefuse("null profile", () -> PosixSessionOps.profileFor(null, "aarch64"));
    expectRefuse("non-LP64 profile", () -> PosixSessionOps.profileFor("Mac OS X", "i386"));
    check(PosixSessionOps.isOwnPid(0, 123) && PosixSessionOps.isOwnPid(123, 123),
        "own pid forms");
    check(!PosixSessionOps.isOwnPid(124, 123) && !PosixSessionOps.isOwnPid(-1, 123),
        "foreign pid forms");
    int parentPid = PosixPidOps.getpid();
    int parentPgid = PosixIdentityOps.getpgrp();
    Path out = Files.createTempFile("posixsession60-", ".log");
    try {
      String java = Path.of(System.getProperty("java.home"), "bin", "java").toString();
      for (boolean session : new boolean[] {true, false}) {
        Process child = new ProcessBuilder(java, "--enable-native-access=ALL-UNNAMED",
            "-Xmx96m","-XX:ActiveProcessorCount=1","-cp",
            System.getProperty("java.class.path"), "ghcjvm.rts.PosixSession60Check",
            "probe", Integer.toString(parentPid), Boolean.toString(session))
            .redirectErrorStream(true).redirectOutput(out.toFile()).start();
        check(child.waitFor(10, TimeUnit.SECONDS), "child probe finished");
        String log = Files.readString(out, StandardCharsets.UTF_8);
        check(child.exitValue() == 0, "child probe exit: " + log);
        check(log.contains("PROBE_PASS"), "child probe passed: " + log);
        check(!log.contains("CHILD_PID=" + parentPid + "\n")
            && !log.startsWith("CHILD_PID=" + parentPid + " "), "isolated child pid");
      }
    } finally {
      Files.deleteIfExists(out);
    }
    check(PosixPidOps.getpid() == parentPid, "parent pid unchanged");
    check(PosixIdentityOps.getpgrp() == parentPgid, "parent pgid unchanged");
    System.out.println("PosixSession60Check: PASS (regression + positive + negative)");
  }
  /** Runs only in the spawned child: mutates only this process. */
  private static void probe(int parentPid, boolean session) {
    int own = PosixPidOps.getpid();
    check(own != parentPid, "child is not the parent");
    int pgid0 = PosixIdentityOps.getpgrp();
    // Negative: foreign/negative targets refuse before any downcall.
    DeviceErrno.set(4242);
    expectRefuse("parent pid target", () -> PosixSessionOps.setpgid(parentPid, 0));
    expectRefuse("negative pid", () -> PosixSessionOps.setpgid(-1, 0));
    expectRefuse("negative pgid", () -> PosixSessionOps.setpgid(0, -1));
    expectRefuse("own pid, negative pgid", () -> PosixSessionOps.setpgid(own, -5));
    check(DeviceErrno.get() == 4242, "refusals preserve errno");
    check(PosixIdentityOps.getpgrp() == pgid0, "refusals do not mutate pgid");
    // POSIX forbids changing a session leader's process group. Test
    // the two success paths in separate, disposable children.
    if (session) {
      // Positive: real session creation for this process only.
      check(PosixSessionOps.setsid() == own, "setsid returns own pid");
      check(PosixIdentityOps.getpgrp() == own, "child leads its new session");
      check(DeviceErrno.get() == 4242, "setsid success preserves errno");
      check(PosixSessionOps.setpgid(0, 0) == -1 && DeviceErrno.get() == 1,
          "session leader setpgid must fail with EPERM");
    } else {
      check(PosixSessionOps.setpgid(0, 0) == 0, "setpgid(0,0)");
      check(PosixSessionOps.setpgid(own, 0) == 0, "setpgid(own,0)");
      check(PosixSessionOps.setpgid(0, own) == 0, "setpgid(0,own)");
      check(PosixSessionOps.setpgid(own, own) == 0, "setpgid(own,own)");
      check(PosixIdentityOps.getpgrp() == own, "pgid still own after setpgid forms");
      check(DeviceErrno.get() == 4242, "setpgid success preserves errno");
      // Kernel-judged negative: no such process group in this session.
      check(PosixSessionOps.setpgid(0, Integer.MAX_VALUE) == -1, "bogus pgid rc");
      check(DeviceErrno.get() == 1, "absent group should return EPERM, got " + DeviceErrno.get());
      check(PosixIdentityOps.getpgrp() == own, "failed setpgid does not mutate pgid");
    }
    System.out.println("CHILD_PID=" + own);
    System.out.println("PROBE_PASS");
  }
}
