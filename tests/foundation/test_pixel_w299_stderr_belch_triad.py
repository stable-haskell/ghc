#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w299: stderr belch single-newline parity.

Regression: trace001-style stderr doubled every newline
(``one\\n\\nfish\\n\\n``). Native GHC 9.14 ground truth: ``errorBelch``
routes to ``rtsErrorMsgFn`` (prog prefix + formatted text + one LF),
while ``debugBelch`` routes to ``rtsDebugMsgFn`` (formatted text
verbatim: no prefix, no added LF); ``Trace.traceIO`` passes format
``"%s\\n"`` so native trace stderr is exactly ``one\\nfish\\n``.
+: debug legs emit verbatim, error leg keeps prefix+LF, ``debugErrLn``
and raw fd-2 writes add exactly their own bytes. -: bad formats, null
messages, and null format strings refuse before emitting anything.
"""
from __future__ import annotations
import functools, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, resolve_javac  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
SRCS = [RTS / n for n in ("ErrorBelchOps.java", "RtsErrorAndMonadOps.java")]
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
PROBE = r"""
package ghcjvm.rts;
import java.nio.charset.StandardCharsets;
import java.util.Arrays;
public final class W299Probe {
  static int fails = 0;
  static byte[] nul(String s) { byte[] b = s.getBytes(StandardCharsets.UTF_8);
    return Arrays.copyOf(b, b.length + 1); }
  static Addr st(String s) { return Addr.staticBytes(nul(s)); }
  static void ck(String n, boolean ok) {
    System.out.println((ok ? "PASS " : "FAIL ") + n); if (!ok) fails++; }
  static void rf(String n, Runnable r) {
    try { r.run(); ck(n, false); }
    catch (IllegalStateException e) { ck(n, String.valueOf(e.getMessage()).startsWith("REFUSED:")); }
    catch (Throwable t) { ck(n, t instanceof NullPointerException); } }
  public static void main(String[] a) {
    Scheduler s = new Scheduler(1); s.programName = "prog";
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false); f.scheduler = s;
    ErrorBelchOps.debugBelch2(f, st("%s\n"), st("one"));
    ErrorBelchOps.debugBelch2(f, st("%s\n"), st("fish"));
    ErrorBelchOps.debugBelch2(null, st("%5d"), Addr.pure(42));
    ErrorBelchOps.errorBelch2(f, st("%s"), st("oops"));
    ErrorBelchOps.errorBelch2(null, st("%s\n"), st("hi"));
    RtsErrorAndMonadOps.debugBelch("%s\n", "str");
    ErrorBelchOps.debugErrLn(nul("dbg"));
    RtsErrorAndMonadOps.debugErrLn(nul("raw"));
    DeviceWrite.write(2L, Addr.staticBytes("fd2\n\n\0".getBytes(StandardCharsets.UTF_8)), 5L);
    rf("neg-badfmt", () -> ErrorBelchOps.debugBelch2(f, st("%q"), st("x")));
    rf("neg-nullmsg", () -> ErrorBelchOps.errorBelch2(f, st("%s"), null));
    rf("neg-nullfmt", () -> RtsErrorAndMonadOps.debugBelch(null, "x"));
    rf("neg-nullerrln", () -> ErrorBelchOps.debugErrLn(null));
    if (fails > 0) { System.out.println("PROBE-FAILURES=" + fails); System.exit(1); }
    System.out.println("PROBE-OK");
  }
}
"""
EXPECTED_STDERR = b"one\nfish\n   42prog: oops\nhi\n\nstr\ndbg\nraw\nfd2\n\n"

@functools.lru_cache(maxsize=1)
def _probe() -> dict:
    out = {}
    with tempfile.TemporaryDirectory(prefix="w299-") as tmp:
        src = Path(tmp) / "W299Probe.java"; src.write_text(PROBE, encoding="utf-8")
        classes = cached_javac([*SRCS, src], classpath=[RTS_CLASSES],
                               javac_bin=resolve_javac())
        java = str(Path(resolve_javac()).parent / "java")
        run = subprocess.run([java, "--enable-native-access=ALL-UNNAMED",
                              "-cp", f"{classes}:{RTS_CLASSES}",
                              "ghcjvm.rts.W299Probe"],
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
        # trace001 shape: single LF per trace, no prog prefix, no blank lines.
        self.assertTrue(_probe()["__stderr__"].startswith(b"one\nfish\n"))
        self.assertEqual(_probe()["__stderr__"], EXPECTED_STDERR)
    def test_positive(self):
        self.assertEqual(_probe()["__stderr__"], EXPECTED_STDERR)
    def test_negative(self):
        self.need("neg-badfmt", "neg-nullmsg", "neg-nullfmt", "neg-nullerrln")
    @unittest.skipUnless(shutil.which("ghc"), "native ghc oracle unavailable")
    def test_native_trace_parity(self):
        with tempfile.TemporaryDirectory(prefix="w299nat-") as tmp:
            hs = Path(tmp) / "T.hs"
            hs.write_text("module Main where\nimport Debug.Trace\n"
                          "import Control.Exception (evaluate)\n"
                          "main :: IO ()\nmain = do\n"
                          "  evaluate (trace \"one\" (1::Int)) >>= print\n"
                          "  evaluate (trace \"fish\" (2::Int)) >>= print\n",
                          encoding="utf-8")
            exe = Path(tmp) / "t"
            subprocess.run(["ghc", "-O0", str(hs), "-o", str(exe)],
                           capture_output=True, timeout=300, check=True)
            run = subprocess.run([str(exe)], capture_output=True, timeout=60, check=True)
            self.assertEqual(run.stderr, b"one\nfish\n")
            # Java debug leg bytes for the same calls match native exactly.
            self.assertTrue(_probe()["__stderr__"].startswith(run.stderr))

if __name__ == "__main__":
    unittest.main()
