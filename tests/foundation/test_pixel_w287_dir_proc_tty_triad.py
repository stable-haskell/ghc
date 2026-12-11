#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w287-p03): Directory/Process + TTY parity.
Regression: no total WIFEXITED/WIFSIGNALED/WIFSTOPPED/WIFCONTINUED
primitives in DirectoryAndProcessOps (stopped statuses only threw via
PosixPidOps.decodeWaitStatus); unknown process handles answered -1 with
stale errno; isatty success could leak flush errno; terminalTarget
NPEd on null and missed /dev/console,/dev/vc/*; SavedTermiosStore kept
a nullAddr() object in-slot so has/clear semantics diverged from C NULL.
Positive: live exit42/KILL decode, running-poll errno preservation,
pipe stdout isatty=0/ENOTTY, termios round-trip with errno preserved.
Negative: out-of-range encodes, bad handles/fds, out-of-range termios
fds fail closed with EBADF/EINVAL and no silent state change."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"; SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
PROBE = r"""
package ghcjvm.rts;
public final class W287Probe {
  static int failures;
  static void ck(String n, boolean ok) { System.out.println((ok?"ok ":"FAIL ")+n); if(!ok) failures++; }
  static int waitCode(String[] a) { return DirectoryAndProcessOps.waitForProcess(DirectoryAndProcessOps.spawnProcess(a, null)); }
  public static void main(String[] x) throws Throwable {
    NativeBootstrap.selectNativeCritical(); NativeBootstrap.selectNativeAuxiliary(); SignalTerminal.selectNativeProfile();
    // Regression: total wait-status decoding (never throws).
    int exited = DirectoryAndProcessOps.encodeWaitStatusExited(42);
    int sigterm = DirectoryAndProcessOps.encodeWaitStatusSignaled(15, true);
    int stopped = 0x7f | (9 << 8);
    ck("reg-wif-decode", DirectoryAndProcessOps.wifExited(exited) && DirectoryAndProcessOps.wexitStatus(exited) == 42
        && !DirectoryAndProcessOps.wifSignaled(exited) && DirectoryAndProcessOps.decodeWaitStatus(exited) == 42
        && DirectoryAndProcessOps.wifSignaled(sigterm) && DirectoryAndProcessOps.wtermsig(sigterm) == 15
        && DirectoryAndProcessOps.decodeWaitStatus(sigterm) == -15
        && DirectoryAndProcessOps.encodeWaitStatusExited(143) != DirectoryAndProcessOps.encodeWaitStatusSignaled(15, false)
        && DirectoryAndProcessOps.decodeWaitStatus(DirectoryAndProcessOps.encodeWaitStatusExited(143)) == 143);
    ck("reg-wif-stopped-continued", DirectoryAndProcessOps.wifStopped(stopped) && DirectoryAndProcessOps.wstopsig(stopped) == 9
        && !DirectoryAndProcessOps.wifExited(stopped) && !DirectoryAndProcessOps.wifSignaled(stopped)
        && DirectoryAndProcessOps.wifContinued(0xffff) && !DirectoryAndProcessOps.wifStopped(0xffff)
        && DirectoryAndProcessOps.decodeWaitStatus(stopped) == -1 && DirectoryAndProcessOps.decodeWaitStatus(0xffff) == -1);
    ck("reg-unknown-handle-errno", unknownErrno());
    ck("neg-encode-range", DirectoryAndProcessOps.encodeWaitStatusExited(256) == -1
        && DirectoryAndProcessOps.encodeWaitStatusExited(-1) == -1
        && DirectoryAndProcessOps.encodeWaitStatusSignaled(0, false) == -1
        && DirectoryAndProcessOps.encodeWaitStatusSignaled(127, false) == -1
        && DirectoryAndProcessOps.encodeWaitStatusSignaled(64, true) == (64 | 0x80));
    ck("pos-live-exit-signal", waitCode(new String[]{"/bin/sh","-c","exit 42"}) == 42
        && waitCode(new String[]{"/bin/sh","-c","kill -KILL $$"}) == -9);
    { long h = DirectoryAndProcessOps.spawnProcess(new String[]{"sleep","30"}, null);
      DeviceErrno.set(DeviceErrno.EIO);
      boolean poll = DirectoryAndProcessOps.getProcessExitCode(h) == DirectoryAndProcessOps.PROCESS_RUNNING
          && DeviceErrno.get() == DeviceErrno.EIO && DirectoryAndProcessOps.processAlive(h) == 1;
      DirectoryAndProcessOps.terminateProcess(h);
      ck("pos-running-poll-errno", poll && DirectoryAndProcessOps.waitForProcess(h) == -15); }
    ck("pos-termios-roundtrip", termiosRoundtrip());
    ck("neg-termios-out-of-range", termiosNegative());
    ck("pos-tty-targets", DeviceTty.terminalTarget("/dev/pts/3") && DeviceTty.terminalTarget("/dev/ttys001")
        && DeviceTty.terminalTarget("/dev/ttyS0") && DeviceTty.terminalTarget("/dev/console")
        && DeviceTty.terminalTarget("/dev/vc/1") && !DeviceTty.terminalTarget("pipe:[7]")
        && !DeviceTty.terminalTarget("/dev/null") && !DeviceTty.terminalTarget("") && !DeviceTty.terminalTarget(null));
    ck("pos-isatty-pipe-enotty", DeviceTty.isatty(1L) == 0L && DeviceErrno.get() == DeviceErrno.ENOTTY);
    ck("neg-isatty-bad-fd", DeviceTty.isatty(99L) == 0L && DeviceErrno.get() == DeviceErrno.EBADF
        && DeviceTty.isatty(-1L) == 0L && DeviceErrno.get() == DeviceErrno.EBADF);
    ck("neg-bad-handles", negHandles());
    System.out.println("failures=" + failures); if (failures != 0) System.exit(1);
  }
  static boolean unknownErrno() {
    DeviceErrno.set(DeviceErrno.EIO);
    boolean ok = DirectoryAndProcessOps.getProcessExitCode(999999999L) == -1 && DeviceErrno.get() == DeviceErrno.EBADF;
    DeviceErrno.set(DeviceErrno.EIO);
    ok &= DirectoryAndProcessOps.waitForProcess(999999999L) == -1 && DeviceErrno.get() == DeviceErrno.EBADF;
    DeviceErrno.set(DeviceErrno.EIO);
    ok &= DirectoryAndProcessOps.terminateProcess(0L) == -1 && DeviceErrno.get() == DeviceErrno.EBADF;
    DeviceErrno.set(DeviceErrno.EIO);
    ok &= DirectoryAndProcessOps.processAlive(-5L) == -1 && DeviceErrno.get() == DeviceErrno.EBADF;
    return ok;
  }
  static boolean negHandles() {
    DeviceErrno.set(DeviceErrno.EIO);
    boolean ok = DirectoryAndProcessOps.getProcessPid(999999999L) == -1 && DeviceErrno.get() == DeviceErrno.EBADF;
    DeviceErrno.set(DeviceErrno.EIO);
    ok &= DirectoryAndProcessOps.getProcessGroupIDOf(999999999L) == -1 && DeviceErrno.get() == DeviceErrno.EBADF;
    DeviceErrno.set(DeviceErrno.EIO);
    ok &= DirectoryAndProcessOps.getProcessGroupIDOfPid(0L) == -1 && DeviceErrno.get() == DeviceErrno.EINVAL;
    return ok;
  }
  static boolean termiosRoundtrip() {
    SavedTermiosStore.resetQuiescent(); DeviceErrno.set(DeviceErrno.EIO);
    SavedTermiosStore.setSavedTermios(1L, Addr.pure(77L));
    boolean ok = SavedTermiosStore.hasSavedTermios(1L) && SavedTermiosStore.getSavedTermios(1L).token == 77L
        && DeviceErrno.get() == DeviceErrno.EIO;
    ok &= SavedTermiosStore.clearSavedTermios(1L) && !SavedTermiosStore.hasSavedTermios(1L)
        && SavedTermiosStore.getSavedTermios(1L) == Addr.nullAddr() && !SavedTermiosStore.clearSavedTermios(1L);
    SavedTermiosStore.setSavedTermios(0L, Addr.pure(5L));
    SavedTermiosStore.setSavedTermios(0L, Addr.nullAddr());
    ok &= !SavedTermiosStore.hasSavedTermios(0L) && SavedTermiosStore.getSavedTermios(0L) == Addr.nullAddr()
        && DeviceErrno.get() == DeviceErrno.EIO;
    SavedTermiosStore.resetQuiescent(); return ok;
  }
  static boolean termiosNegative() {
    SavedTermiosStore.resetQuiescent(); DeviceErrno.set(DeviceErrno.EIO);
    boolean ok = SavedTermiosStore.getSavedTermios(-1L) == Addr.nullAddr()
        && SavedTermiosStore.getSavedTermios(3L) == Addr.nullAddr()
        && SavedTermiosStore.getSavedTermios(Long.MAX_VALUE) == Addr.nullAddr()
        && !SavedTermiosStore.hasSavedTermios(99L) && !SavedTermiosStore.clearSavedTermios(99L);
    SavedTermiosStore.setSavedTermios(99L, Addr.pure(1L)); SavedTermiosStore.setSavedTermios(-2L, Addr.pure(1L));
    ok &= !SavedTermiosStore.hasSavedTermios(0L) && DeviceErrno.get() == DeviceErrno.EIO;
    SavedTermiosStore.resetQuiescent(); return ok;
  }
}
"""
class W287DirProcTtyTriad(unittest.TestCase):
    def test_probe_legs(self):
        if not shutil.which("javac") or not RTS.is_dir(): raise unittest.SkipTest("needs javac and built rts")
        with tempfile.TemporaryDirectory(prefix="w287-", dir="/tmp") as td:
            src = Path(td) / "W287Probe.java"; src.write_text(PROBE, encoding="utf-8")
            classes = cached_javac([src], classpath=[RTS])
            env = {k: v for k, v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN", "SECRET", "PASSWORD"))}
            out = subprocess.run([shutil.which("java"), "--enable-native-access=ALL-UNNAMED", "-cp", f"{classes}:{RTS}", "ghcjvm.rts.W287Probe"], capture_output=True, text=True, timeout=180, env=env)
        self.assertEqual(out.returncode, 0, out.stdout[-1200:] + out.stderr[-400:])
        for leg in ("reg-wif-decode", "reg-wif-stopped-continued", "reg-unknown-handle-errno", "pos-live-exit-signal", "pos-running-poll-errno", "pos-termios-roundtrip", "pos-tty-targets", "pos-isatty-pipe-enotty", "neg-encode-range", "neg-termios-out-of-range", "neg-isatty-bad-fd", "neg-bad-handles"):
            self.assertIn(f"ok {leg}", out.stdout)
    def test_guards_present(self):
        dop = (SRC / "DirectoryAndProcessOps.java").read_text(encoding="utf-8")
        tty = (SRC / "DeviceTty.java").read_text(encoding="utf-8")
        sto = (SRC / "SavedTermiosStore.java").read_text(encoding="utf-8")
        for m in ("wifExited", "wifSignaled", "wifStopped", "wifContinued", "decodeWaitStatus"): self.assertIn(m, dop)
        for m in ("terminalTarget", "/dev/console"): self.assertIn(m, tty)
        for m in ("hasSavedTermios", "clearSavedTermios"): self.assertIn(m, sto)
if __name__ == "__main__": unittest.main()
