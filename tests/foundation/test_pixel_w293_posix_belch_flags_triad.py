#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w293-p02): belch %p NULL + POSIX Darwin/Linux edges.

Regression: Darwin WCONTINUED is 16 (host <sys/wait.h>), not 8, so
waitpidStatus(-1,16) published EINVAL instead of reaching the kernel
(ECHILD with no children); "%.0p" of NULL printed "0x0" (C: "0x" on
Darwin); __hscore_s_islnk fell through to "unknown constant".
Positive: per-OS wait-option masks/names, WNOHANG ECHILD, %p width,
layoutFor Darwin/Linux arm64 aliases, O_SYNC/sizeof_stat tables.
Negative: bad wait bits -> EINVAL, out-of-int32 pid, "%q", FreeBSD/
riscv64 layouts and unknown flag symbols all refuse closed.
"""
from __future__ import annotations
import functools, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, resolve_javac  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"
SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
FILES = ["ErrorBelchOps.java", "PosixOpenFlags.java", "PosixPidOps.java",
         "PosixStatFieldsOps.java", "PosixTermOps.java"]
PROBE = r"""
package ghcjvm.rts;
import java.nio.charset.StandardCharsets;
import java.util.Arrays;
public final class W293Probe {
  static int fails = 0;
  static boolean darwin = System.getProperty("os.name", "").toLowerCase(java.util.Locale.ROOT).contains("mac")
      || System.getProperty("os.name", "").toLowerCase(java.util.Locale.ROOT).contains("darwin");
  static byte[] u(String s) { return s.getBytes(StandardCharsets.UTF_8); }
  static void ck(String n, boolean ok) { System.out.println((ok ? "PASS " : "FAIL ") + n); if (!ok) fails++; }
  static void eq(String n, byte[] got, String want) { ck(n, Arrays.equals(got, u(want))); }
  static boolean throwsType(Runnable r, Class<?> c, String needle) {
    try { r.run(); return false; }
    catch (Throwable t) { return c.isInstance(t) && t.getMessage() != null && t.getMessage().contains(needle); } }
  public static void main(String[] a) {
    int wcLiteral = darwin ? 16 : 8;
    ck("reg-wcont-kernel", PosixPidOps.waitpidStatus(-1L, wcLiteral) == -1 && DeviceErrno.get() == DeviceErrno.ECHILD);
    eq("reg-pctprecp0-null", ErrorBelchOps.expandFormat(u("%.0p"), 0L), darwin ? "0x" : "(nil)");
    ck("reg-islnk-selector", throwsType(() -> PosixOpenFlags.constantFor("Linux", "__hscore_s_islnk"),
        IllegalArgumentException.class, "predicate selector"));
    ck("pos-wcont-bits", PosixPidOps.waitOptionBitsFor("Mac OS X") == 19
        && PosixPidOps.waitOptionBitsFor("Darwin") == 19 && PosixPidOps.waitOptionBitsFor("Linux") == 11
        && PosixPidOps.WCONTINUED == wcLiteral && PosixPidOps.WNOHANG == 1 && PosixPidOps.getpid() > 0);
    ck("pos-wnohang-echild", PosixPidOps.waitpidStatus(-1L, 1) == -1 && DeviceErrno.get() == DeviceErrno.ECHILD);
    eq("pos-pct-null", ErrorBelchOps.expandFormat(u("%p"), 0L), darwin ? "0x0" : "(nil)");
    eq("pos-pct-width", ErrorBelchOps.expandFormat(u("%12p|"), 0xabcL), "       0xabc|");
    ck("pos-layouts", PosixTermOps.layoutNameFor("Linux", "arm64").equals("linux-aarch64")
        && PosixTermOps.layoutNameFor("Darwin", "arm64").equals("darwin64")
        && PosixTermOps.layoutNameFor("macOS", "x86_64").equals("darwin64")
        && PosixStatFieldsOps.layoutNameFor("Linux", "arm64").equals("linux-aarch64")
        && PosixStatFieldsOps.layoutNameFor("Linux", "aarch64").equals("linux-aarch64")
        && PosixTermOps.sigttou() == 22 && PosixTermOps.sizeofTermios() > 0);
    ck("pos-openflags", PosixOpenFlags.constantFor("Linux aarch64", "__hscore_sizeof_stat") == 128
        && PosixOpenFlags.constantFor("Mac OS X", "O_SYNC") == 128
        && PosixOpenFlags.constantFor("Linux", "O_SYNC") == 0x801000
        && PosixOpenFlags.constantFor("Linux", "__hscore_o_nonblock") == 0x800);
    ck("neg-wait-bits", PosixPidOps.waitpidStatus(-1L, 0x20) == -1 && DeviceErrno.get() == DeviceErrno.EINVAL);
    ck("neg-wait-pidrange", throwsType(() -> PosixPidOps.waitpidStatus(1L << 40, 1),
        IllegalStateException.class, "REFUSED:"));
    ck("neg-belch-q", throwsType(() -> ErrorBelchOps.expandFormat(u("%q"), Addr.pure(1)),
        IllegalStateException.class, "REFUSED:"));
    ck("neg-layouts", throwsType(() -> PosixTermOps.layoutFor("FreeBSD", "x86_64"),
        IllegalStateException.class, "REFUSED:") && throwsType(() -> PosixStatFieldsOps.layoutFor("Linux", "riscv64"),
        IllegalStateException.class, "REFUSED:"));
    ck("neg-openflags-bogus", throwsType(() -> PosixOpenFlags.constantFor("Linux", "__hscore_bogus"),
        IllegalArgumentException.class, "unknown constant"));
    if (fails > 0) { System.out.println("PROBE-FAILURES=" + fails); System.exit(1); }
    System.out.println("PROBE-OK");
  }
}
"""
@functools.lru_cache(maxsize=1)
def _probe() -> dict:
    out = {}
    with tempfile.TemporaryDirectory(prefix="w293p02-") as tmp:
        src = Path(tmp) / "W293Probe.java"; src.write_text(PROBE, encoding="utf-8")
        classes = cached_javac([SRC / f for f in FILES] + [src],
                               classpath=[RTS], javac_bin=resolve_javac())
        java = str(Path(resolve_javac()).parent / "java")
        run = subprocess.run([java, "--enable-native-access=ALL-UNNAMED",
                              "-cp", f"{classes}:{RTS}", "ghcjvm.rts.W293Probe"],
                             capture_output=True, timeout=120, check=False)
        assert run.returncode == 0, run.stdout[-1500:] + run.stderr[-1500:]
        for line in run.stdout.decode().splitlines():
            if line.startswith(("PASS ", "FAIL ")):
                out[line.split()[1]] = line.startswith("PASS")
    return out
class Triad(unittest.TestCase):
    def need(self, *names):
        out = _probe()
        for n in names: self.assertTrue(out.get(n), n)
    def test_regression(self):
        self.need("reg-wcont-kernel", "reg-pctprecp0-null", "reg-islnk-selector")
    def test_positive(self):
        self.need("pos-wcont-bits", "pos-wnohang-echild", "pos-pct-null",
                  "pos-pct-width", "pos-layouts", "pos-openflags")
    def test_negative(self):
        self.need("neg-wait-bits", "neg-wait-pidrange", "neg-belch-q",
                  "neg-layouts", "neg-openflags-bogus")
    def test_source_pins(self):
        term = (SRC / "PosixTermOps.java").read_text(encoding="utf-8")
        self.assertNotIn("frozen 5", term); self.assertNotIn("all 5 symbols", term)
        self.assertIn("WCONTINUED", (SRC / "PosixPidOps.java").read_text(encoding="utf-8"))
if __name__ == "__main__":
    unittest.main()
