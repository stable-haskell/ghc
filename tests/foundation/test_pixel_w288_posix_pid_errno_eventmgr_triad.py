#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w288-p03): POSIX pid/errno/event-manager edges.

Defects: PosixPidOps had getpid but no getppid leg; waitpidStatus
refused every pid<=0 (POSIX -1 = any child), swallowed the kernel
errno on -1 (stale cell read by throwErrnoIfMinus1), and returned -1
on interrupt with no EINTR published. DeviceErrno pinned EAGAIN only
(no EWOULDBLOCK alias, no ECHILD/ESRCH home, Darwin os.name missed).
EventManagerStore fd setters recorded any int verbatim incl. <-1
garbage the native -1-disabled sentinel contract excludes.
Regression: waitpidStatus(-1,WNOHANG) with no children == -1/ECHILD
(pre-fix: IllegalStateException); getppid() compiles. Positive:
getpid/getppid == live OS pids, child reap decodes exit 42 then
ECHILD, WNOHANG preserves errno, EAGAIN==EWOULDBLOCK platform pin.
Negative: bad waitpid options -> -1/EINVAL, out-of-int32 pid and
fd < -1 registrations refuse loudly with no store.
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"; SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
PROBE = r"""
package ghcjvm.rts;
public final class W288Probe {
  static int failures;
  static void ck(String n, boolean ok) { System.out.println((ok ? "ok " : "FAIL ") + n); if (!ok) failures++; }
  static boolean throwsIse(Runnable r) { try { r.run(); return false; } catch (IllegalStateException e) { return true; } }
  public static void main(String[] x) throws Exception {
    NativeBootstrap.selectNativeCritical(); NativeBootstrap.selectNativeAuxiliary();
    SignalTerminal.selectNativeProfile();
    System.out.println("PID=" + PosixPidOps.getpid());
    System.out.println("PPID=" + PosixPidOps.getppid());
    System.out.println("EAGAIN=" + DeviceErrno.EAGAIN + " WB=" + DeviceErrno.EWOULDBLOCK);
    ck("pos-errno-pins", DeviceErrno.EWOULDBLOCK == DeviceErrno.EAGAIN && DeviceErrno.ECHILD == 10
        && DeviceErrno.ESRCH == 3 && DeviceErrno.isEagainOrWouldBlock(DeviceErrno.EWOULDBLOCK)
        && !DeviceErrno.isEagainOrWouldBlock(DeviceErrno.EINTR));
    ck("reg-waitpid-any-echild", PosixPidOps.waitpidStatus(-1L, 1) == -1
        && DeviceErrno.get() == DeviceErrno.ECHILD);
    // posix_spawn children (production path): the JDK reaper claims
    // ProcessBuilder children, so our waitpid could only ever see ECHILD.
    long cpid = DirectoryAndProcessOps.getProcessPid(
        DirectoryAndProcessOps.spawnProcess(new String[]{"/bin/sh", "-c", "exit 42"}, null));
    int status = PosixPidOps.waitpidStatus(cpid, 0);
    ck("pos-waitpid-decode42", status >= 0 && PosixPidOps.decodeWaitStatus(status) == 42);
    ck("pos-waitpid-rereap-echild", PosixPidOps.waitpidStatus(cpid, 1) == -1
        && DeviceErrno.get() == DeviceErrno.ECHILD);
    long spid = DirectoryAndProcessOps.getProcessPid(
        DirectoryAndProcessOps.spawnProcess(new String[]{"sleep", "30"}, null));
    DeviceErrno.set(DeviceErrno.EDQUOT);
    boolean wnohang = PosixPidOps.waitpidStatus(spid, 1) == -2;
    ck("pos-wnohang-preserves-errno", wnohang && DeviceErrno.get() == DeviceErrno.EDQUOT);
    ck("pos-kill-reap-sigterm", PosixPidOps.kill(spid, 15L) == 0
        && PosixPidOps.decodeWaitStatus(PosixPidOps.waitpidStatus(spid, 0)) == -15);
    EventManagerStore.setIOManagerWakeupFd(7);
    EventManagerStore.setTimerManagerControlFd(0);
    EventManagerStore.setIOManagerControlFd(3);
    ck("pos-evtstore-fds", EventManagerStore.ioManagerWakeupFd() == 7
        && EventManagerStore.timerManagerControlFd() == 0 && EventManagerStore.ioManagerControlFd() == 3);
    EventManagerStore.setIOManagerWakeupFd(-1);
    ck("pos-evtstore-minus1", EventManagerStore.ioManagerWakeupFd() == -1);
    ck("neg-waitpid-options", PosixPidOps.waitpidStatus(-1L, 0x40) == -1
        && DeviceErrno.get() == DeviceErrno.EINVAL);
    ck("neg-waitpid-pid-range", throwsIse(() -> PosixPidOps.waitpidStatus(1L << 40, 1)));
    ck("neg-evtstore-fd", throwsIse(() -> EventManagerStore.setIOManagerWakeupFd(-2))
        && EventManagerStore.ioManagerWakeupFd() == -1
        && throwsIse(() -> EventManagerStore.setTimerManagerControlFd(Integer.MIN_VALUE)));
    ck("neg-decode-stopped", throwsIse(() -> PosixPidOps.decodeWaitStatus(0x7f | (9 << 8))));
    System.out.println("failures=" + failures); if (failures != 0) System.exit(1);
  }
}
"""
class W288Triad(unittest.TestCase):
    def test_probe_legs(self) -> None:
        if not shutil.which("javac") or not RTS.is_dir():
            raise unittest.SkipTest("needs javac and built rts")
        with tempfile.TemporaryDirectory(prefix="w288p03-", dir="/tmp") as td:
            src = Path(td) / "W288Probe.java"; src.write_text(PROBE, encoding="utf-8")
            classes = cached_javac(
                [SRC / "PosixPidOps.java", SRC / "DeviceErrno.java",
                 SRC / "EventManagerStore.java", src], classpath=[RTS])
            env = {k: v for k, v in __import__("os").environ.items()
                   if not any(s in k.upper() for s in ("TOKEN", "SECRET", "PASSWORD"))}
            proc = subprocess.Popen(
                [shutil.which("java"), "--enable-native-access=ALL-UNNAMED",
                 "-cp", f"{classes}:{RTS}", "ghcjvm.rts.W288Probe"],
                stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True, env=env)
            child_pid = proc.pid
            out, err = proc.communicate(timeout=180)
        self.assertEqual(proc.returncode, 0, out[-1500:] + err[-500:])
        lines = dict(line.split("=", 1) for line in out.splitlines()
                     if "=" in line and not line.startswith("EAGAIN="))
        eagain_line = next(l for l in out.splitlines() if l.startswith("EAGAIN="))
        lines["EAGAIN"], lines["WB"] = eagain_line[len("EAGAIN="):].split(" WB=")
        self.assertEqual(int(lines["PID"]), child_pid)
        self.assertEqual(int(lines["PPID"]), __import__("os").getpid(),
                         "getppid must be this test process")
        expect = 35 if sys.platform == "darwin" else 11
        self.assertEqual((int(lines["EAGAIN"]), int(lines["WB"])), (expect, expect))
        for leg in ("pos-errno-pins", "reg-waitpid-any-echild", "pos-waitpid-decode42",
                    "pos-waitpid-rereap-echild", "pos-wnohang-preserves-errno",
                    "pos-kill-reap-sigterm", "pos-evtstore-fds", "pos-evtstore-minus1",
                    "neg-waitpid-options", "neg-waitpid-pid-range", "neg-evtstore-fd",
                    "neg-decode-stopped"):
            self.assertIn(f"ok {leg}", out)
    def test_guards_present(self) -> None:
        for name, marks in (("PosixPidOps.java", ("getppid", "captureCallState", "ECHILD")),
                            ("DeviceErrno.java", ("EWOULDBLOCK", "isEagainOrWouldBlock")),
                            ("EventManagerStore.java", ("checkedFd",))):
            text = (SRC / name).read_text(encoding="utf-8")
            for m in marks:
                self.assertIn(m, text, f"{name} missing {m}")
if __name__ == "__main__":
    unittest.main()
