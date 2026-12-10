#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w272-px3: errorBelch2 C-format support.

Regression (-2564): Pixel jobs REFUSED "%d" (bytes 2564) from
OrPatStrictness/DsStrict/CheckBoundsOK (exit 4). +: %s/%d/%i/%u/%lld/
%x/%X/%p over CString-numeric, PURE-token and wrapped/trailing-literal
formats emit cleanly. -: unknown/dangling/multi conversions, empty
format, null/Pure(%s)/unterminated and non-numeric numeric args refuse.
"""
from __future__ import annotations
import functools, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, resolve_javac  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "ErrorBelchOps.java"
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
PROBE = r"""
package ghcjvm.rts;
import java.nio.charset.StandardCharsets;
import java.util.Arrays;
public final class W272Px3Probe {
  static int fails = 0;
  static byte[] u(String s) { return s.getBytes(StandardCharsets.UTF_8); }
  static byte[] nul(String s) { byte[] b = u(s); return Arrays.copyOf(b, b.length + 1); }
  static Addr st(String s) { return Addr.staticBytes(nul(s)); }
  static void ck(String n, byte[] got, String want) {
    boolean ok = Arrays.equals(got, u(want));
    System.out.println((ok ? "PASS " : "FAIL ") + n + " got=" + new String(got, StandardCharsets.UTF_8));
    if (!ok) fails++; }
  static void rf(String n, Runnable r) {
    try { r.run(); System.out.println("FAIL " + n + " accepted"); fails++; }
    catch (IllegalStateException e) {
      boolean ok = e.getMessage() != null && e.getMessage().startsWith("REFUSED:");
      System.out.println((ok ? "PASS " : "FAIL ") + n); if (!ok) fails++; }
    catch (Throwable t) { System.out.println("FAIL " + n + " wrong " + t); fails++; } }
  public static void main(String[] a) {
    ck("pctd-cstring", ErrorBelchOps.expandFormat(u("%d"), st("42")), "42");
    ck("pctd-pure", ErrorBelchOps.expandFormat(u("%d"), Addr.pure(42)), "42");
    ck("pctlld-neg", ErrorBelchOps.expandFormat(u("%lld"), Addr.pure(-5000000000L)), "-5000000000");
    ck("pctu", ErrorBelchOps.expandFormat(u("%u"), Addr.pure(-1L)), "4294967295");
    ck("pctx", ErrorBelchOps.expandFormat(u("%x"), Addr.pure(255)), "ff");
    ck("pctX", ErrorBelchOps.expandFormat(u("%X"), Addr.pure(255)), "FF");
    ck("pctp", ErrorBelchOps.expandFormat(u("%p"), Addr.pure(0xabcL)), "0xabc");
    ck("pcts-raw", ErrorBelchOps.expandFormat(u("%s"), st("100% %d")), "100% %d");
    ck("wrapped", ErrorBelchOps.expandFormat(u("x%sz"), st("m")), "xmz");
    ck("trailing-lf", ErrorBelchOps.expandFormat(u("%s\n"), st("hi")), "hi\n");
    ck("pct-literal", ErrorBelchOps.expandFormat(u("%% %s"), st("m")), "% m");
    ck("literal-only", ErrorBelchOps.expandFormat(u("plain"), st("")), "plain");
    rf("unknown-q", () -> ErrorBelchOps.expandFormat(u("%q"), st("m")));
    rf("dangling-pct", () -> ErrorBelchOps.expandFormat(u("%"), st("m")));
    rf("doubled", () -> ErrorBelchOps.expandFormat(u("%s%s"), st("m")));
    rf("empty", () -> ErrorBelchOps.expandFormat(new byte[0], st("m")));
    rf("pctd-nonnumeric", () -> ErrorBelchOps.expandFormat(u("%d"), st("m")));
    rf("pctd-null", () -> ErrorBelchOps.expandFormat(u("%d"), null));
    rf("pcts-pure", () -> ErrorBelchOps.expandFormat(u("%s"), Addr.pure(3)));
    rf("pcts-unterm", () -> ErrorBelchOps.expandFormat(u("%s"), Addr.staticBytes(u("abc"))));
    rf("pcts-null", () -> ErrorBelchOps.expandFormat(u("%s"), null));
    // End-to-end emission (null fiber: no prefix) asserted by the driver.
    ErrorBelchOps.errorBelch2(null, st("%d"), st("42"));
    ErrorBelchOps.errorBelch2(null, st("%s\n"), st("hi"));
    if (fails > 0) { System.out.println("PROBE-FAILURES=" + fails); System.exit(1); }
    System.out.println("PROBE-OK");
  }
}
"""

@functools.lru_cache(maxsize=1)
def _probe() -> dict:
    out = {}
    with tempfile.TemporaryDirectory(prefix="w272px3-") as tmp:
        src = Path(tmp) / "W272Px3Probe.java"; src.write_text(PROBE, encoding="utf-8")
        classes = cached_javac([SRC, src], classpath=[RTS_CLASSES], javac_bin=resolve_javac())
        java = str(Path(resolve_javac()).parent / "java")
        run = subprocess.run([java, "--enable-native-access=ALL-UNNAMED",
                              "-cp", f"{classes}:{RTS_CLASSES}",
                              "ghcjvm.rts.W272Px3Probe"],
                             capture_output=True, timeout=120, check=False)
        assert run.returncode == 0, run.stdout[-1500:] + run.stderr[-1500:]
        out["__stderr__"] = run.stderr
        for line in run.stdout.decode().splitlines():
            if line.startswith(("PASS ", "FAIL ")):
                out[line.split()[1]] = line.startswith("PASS")
    return out

class Triad(unittest.TestCase):
    def need(self, *names):
        out = _probe()
        for n in names: self.assertTrue(out.get(n), n)
    def test_regression(self):
        self.assertEqual(_probe()["__stderr__"], b"42\nhi\n\n")
        self.need("pctd-cstring", "pctd-pure", "pctlld-neg")
    def test_positive(self):
        self.need("pctu", "pctx", "pctX", "pctp", "pcts-raw", "wrapped",
                  "trailing-lf", "pct-literal", "literal-only")
    def test_negative(self):
        self.need("unknown-q", "dangling-pct", "doubled", "empty",
                  "pctd-nonnumeric", "pctd-null", "pcts-pure", "pcts-unterm", "pcts-null")
    def test_source_pins(self):
        text = SRC.read_text(encoding="utf-8")
        for sig in ("expandFormat", "numericArg", "%lld", "unsupported format"):
            self.assertIn(sig, text, sig)

if __name__ == "__main__":
    unittest.main()
