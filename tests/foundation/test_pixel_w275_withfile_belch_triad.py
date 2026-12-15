#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w275-s3d: withFile bracket/binary/EOF + belch formats.

Regression: ErrorBelchOps.expandFormat REFUSED every C format carrying
width/flags/precision ("%5d", "%02x", "%-5s", "%+d", "%#x", "%.3s") and
"%x" over negative decimal CString text -- the rc=3 Pixel refusal class.
+: width/flags/precision render per C; withBinaryFile roundtrip, empty
EOF, and bracket close-on-unwind (primary preserved, handle released)
hold. -: unknown width specs, dangling "%5", oversize width, doubled
conversions, non-numeric "%d", invoke-after-close, missing-file open
all fail closed.
"""
from __future__ import annotations
import functools, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, resolve_javac  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
SRCS = [RTS / n for n in ("WithFileIoOps.java", "ErrorBelchOps.java", "HsHandle.java")]
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
PROBE = r"""
package ghcjvm.rts;
import java.nio.charset.StandardCharsets;
import java.nio.file.*;
import java.util.*;
public final class W275S3dProbe {
  static final class PCode extends Code {
    final Info self = Info.block(this, 0, Abi.FUNCTION, "w275-pc", 0, 0, 0, 0);
    public int run(int l, Fiber f) { return Abi.RETURN; }
    public Info info(int l) { return self; } }
  static int fails = 0;
  static byte[] u(String s) { return s.getBytes(StandardCharsets.UTF_8); }
  static byte[] nul(String s) { byte[] b = u(s); return Arrays.copyOf(b, b.length + 1); }
  static Addr st(String s) { return Addr.staticBytes(nul(s)); }
  static void ck(String n, boolean ok) {
    System.out.println((ok ? "PASS " : "FAIL ") + n); if (!ok) fails++; }
  static void eq(String n, byte[] got, String want) {
    boolean ok = Arrays.equals(got, u(want));
    System.out.println((ok ? "PASS " : "FAIL ") + n + " got=[" + new String(got, StandardCharsets.UTF_8) + "]");
    if (!ok) fails++; }
  static void rf(String n, Runnable r) {
    try { r.run(); System.out.println("FAIL " + n + " accepted"); fails++; }
    catch (IllegalStateException e) {
      boolean ok = e.getMessage() != null && e.getMessage().startsWith("REFUSED:");
      System.out.println((ok ? "PASS " : "FAIL ") + n); if (!ok) fails++; }
    catch (Throwable t) { System.out.println("FAIL " + n + " wrong " + t); fails++; } }
  public static void main(String[] a) throws Exception {
    eq("w5d", ErrorBelchOps.expandFormat(u("%5d"), Addr.pure(42)), "   42");
    eq("w04x", ErrorBelchOps.expandFormat(u("%04x"), Addr.pure(255)), "00ff");
    eq("wleft-s", ErrorBelchOps.expandFormat(u("%-5s"), st("m")), "m    ");
    eq("plus-d", ErrorBelchOps.expandFormat(u("%+d"), Addr.pure(42)), "+42");
    eq("space-d", ErrorBelchOps.expandFormat(u("% d"), Addr.pure(42)), " 42");
    eq("hash-x", ErrorBelchOps.expandFormat(u("%#x"), Addr.pure(255)), "0xff");
    eq("prec-s", ErrorBelchOps.expandFormat(u("%.3s"), st("abcdef")), "abc");
    eq("wprec-d", ErrorBelchOps.expandFormat(u("%5.3d"), Addr.pure(42)), "  042");
    eq("x-negtext", ErrorBelchOps.expandFormat(u("%x"), Addr.staticBytes(nul("-1"))), "ffffffff");
    eq("plain-still", ErrorBelchOps.expandFormat(u("x%sz"), st("m")), "xmz");
    rf("w5q", () -> ErrorBelchOps.expandFormat(u("%5q"), Addr.pure(1)));
    rf("dangle-w", () -> ErrorBelchOps.expandFormat(u("%5"), Addr.pure(1)));
    rf("huge-w", () -> ErrorBelchOps.expandFormat(u("%99999d"), Addr.pure(1)));
    rf("doubled", () -> ErrorBelchOps.expandFormat(u("%5d%5d"), Addr.pure(1)));
    rf("pctd-text", () -> ErrorBelchOps.expandFormat(u("%5d"), st("m")));
    Path dir = Files.createTempDirectory("w275s3d");
    String bin = dir.resolve("b.bin").toString();
    byte[] all = new byte[256]; for (int i = 0; i < 256; i++) all[i] = (byte) i;
    WithFileIoOps.withBinaryFile(bin, "WriteMode", h -> { WithFileIoOps.writeAll(h, all); return null; });
    ck("bin-roundtrip", Arrays.equals(all, WithFileIoOps.withBinaryFile(bin, "ReadMode", h -> WithFileIoOps.readAll(h))));
    String empty = dir.resolve("e.txt").toString(); Files.writeString(Path.of(empty), "");
    ck("eof-empty", WithFileIoOps.withFile(empty, "ReadMode", h -> WithFileIoOps.isEof(h)));
    RuntimeException boom = new RuntimeException("boom");
    try { WithFileIoOps.withFile(empty, "ReadMode", h -> { throw boom; }); ck("unwind", false); }
    catch (RuntimeException e) { ck("unwind-primary", e == boom && WithFileIoOps.openHandleCountForTests() == 0); }
    boolean[] ran = {false};
    try { WithFileIoOps.withBinaryFile(dir.resolve("no").toString(), "ReadMode", h -> { ran[0] = true; return null; }); ck("open-fail", false); }
    catch (WithFileIoOps.IoError e) { ck("open-fail-neg", e.operation().equals("withBinaryFile") && e.errno() == 2 && !ran[0]); }
    PCode pc = new PCode();
    HsHandle hh = HsHandle.export(Pap.ofN(Info.block(pc, 0, Abi.PAP, "w275", 0, 0, 0, 0),
        pc.self, new long[0], new Object[0], new byte[0], 1));
    hh.close(); hh.close();
    try { hh.invoke(); ck("invoke-after-close", false); }
    catch (IllegalStateException e) { ck("invoke-after-close", true); }
    ErrorBelchOps.debugBelch2(null, st("%5d"), Addr.pure(42));
    if (fails > 0) { System.out.println("PROBE-FAILURES=" + fails); System.exit(1); }
    System.out.println("PROBE-OK");
  }
}
"""

@functools.lru_cache(maxsize=1)
def _probe() -> dict:
    out = {}
    with tempfile.TemporaryDirectory(prefix="w275s3d-") as tmp:
        src = Path(tmp) / "W275S3dProbe.java"; src.write_text(PROBE, encoding="utf-8")
        classes = cached_javac([*SRCS, src], classpath=[RTS_CLASSES], javac_bin=resolve_javac())
        java = str(Path(resolve_javac()).parent / "java")
        run = subprocess.run([java, "--enable-native-access=ALL-UNNAMED",
                              "-cp", f"{classes}:{RTS_CLASSES}", "ghcjvm.rts.W275S3dProbe"],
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
        # debugBelch is verbatim (rtsDebugMsgFn: no added LF), per w299.
        self.assertEqual(_probe()["__stderr__"], b"   42")
        self.need("w5d", "w04x", "x-negtext")
    def test_positive(self):
        self.need("wleft-s", "plus-d", "space-d", "hash-x", "prec-s", "wprec-d",
                  "plain-still", "bin-roundtrip", "eof-empty", "unwind-primary")
    def test_negative(self):
        self.need("w5q", "dangle-w", "huge-w", "doubled", "pctd-text",
                  "open-fail-neg", "invoke-after-close")
    def test_source_pins(self):
        text = (RTS / "ErrorBelchOps.java").read_text(encoding="utf-8")
        for sig in ("expandFormat", "formatNumeric", "unsupported format"):
            self.assertIn(sig, text, sig)

if __name__ == "__main__":
    unittest.main()
