#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: invokeForeign debugBelch2 leg byte parity (astra15).

Regression: the generic FFI dispatch leg for ``debugBelch2`` in
``MallocOps.invokeForeign`` re-implemented the format with
``fmt.replace("%s", msg)`` over UTF-8-decoded strings printed via
``System.err``. That diverges from the pinned C leg
(``rts/RtsMessages.c`` ``rtsDebugMsgFn``: formatted text verbatim, raw
bytes, which W299 pinned for ``ErrorBelchOps.debugBelch2`` after the
trace001/cgrun025 ``prog: msg\\n\\n`` failures): width/precision
formats, ``%%``, literal-only formats, and non-UTF-8 message bytes come
out wrong, bad formats silently emit the message, and a short arg list
silently drops the call. Native ``Trace.traceIO`` passes ``"%s\\n"`` so
the plain trace shape happened to pass; every other C format did not.
+: the dispatch leg emits exactly the ``ErrorBelchOps`` bytes for
``%s``, ``%.3s``, ``%5s``, ``%% %s``, literal-only, raw-byte, and
numeric arguments. -: unknown/multi conversions, short arg lists, and
non-Addr carriers refuse loudly before emitting anything.

The dsrun005/dsrun008 family (absolute ``/nix/store/...`` backtrace
paths) is NOT this leg: those SrcLocs are baked into the boot-archive
ghc-internal modules at compile time, so no RTS emission fix applies.
"""
from __future__ import annotations
import functools, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, resolve_javac  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
SRCS = [RTS / n for n in ("MallocOps.java", "ErrorBelchOps.java")]
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
PROBE = r"""
package ghcjvm.rts;
import java.nio.charset.StandardCharsets;
import java.util.Arrays;
public final class W299FfiBelchProbe {
  static int fails = 0;
  static byte[] nul(String s) { byte[] b = s.getBytes(StandardCharsets.UTF_8);
    return Arrays.copyOf(b, b.length + 1); }
  static Addr st(String s) { return Addr.staticBytes(nul(s)); }
  static void belch(Object fmt, Object msg) {
    MallocOps.invokeForeign("debugBelch2", "addr,addr->void", new Object[] {fmt, msg});
  }
  static void ck(String n, boolean ok) {
    System.out.println((ok ? "PASS " : "FAIL ") + n); if (!ok) fails++; }
  static void rf(String n, Runnable r) {
    try { r.run(); ck(n, false); }
    catch (IllegalStateException e) { ck(n, String.valueOf(e.getMessage()).startsWith("REFUSED:")); }
    catch (Throwable t) { ck(n, false); } }
  public static void main(String[] a) {
    belch(st("%s\n"), st("one"));
    belch(st("%s\n"), st("fish"));
    belch(st("%.3s\n"), st("abcdef"));
    belch(st("%5s\n"), st("x"));
    belch(st("%% %s\n"), st("m"));
    belch(st("plain\n"), st("unused"));
    belch(st("%s\n"), Addr.staticBytes(new byte[] {(byte) 0xE9, 0}));
    belch(st("%5d\n"), Addr.pure(42));
    rf("neg-badfmt", () -> belch(st("%q\n"), st("x")));
    rf("neg-multi", () -> belch(st("%s %s\n"), st("x")));
    rf("neg-shortargs", () -> MallocOps.invokeForeign("debugBelch2", "addr,addr->void",
        new Object[] {st("%s\n")}));
    rf("neg-stringargs", () -> belch("fmt", "msg"));
    rf("neg-nullmsg", () -> belch(st("%s\n"), null));
    if (fails > 0) { System.out.println("PROBE-FAILURES=" + fails); System.exit(1); }
    System.out.println("PROBE-OK");
  }
}
"""
EXPECTED_STDERR = b"one\nfish\nabc\n    x\n% m\nplain\n\xe9\n   42\n"

@functools.lru_cache(maxsize=1)
def _probe() -> dict:
    out = {}
    with tempfile.TemporaryDirectory(prefix="w299ffi-") as tmp:
        src = Path(tmp) / "W299FfiBelchProbe.java"; src.write_text(PROBE, encoding="utf-8")
        classes = cached_javac([*SRCS, src], classpath=[RTS_CLASSES],
                               javac_bin=resolve_javac())
        java = str(Path(resolve_javac()).parent / "java")
        run = subprocess.run([java, "--enable-native-access=ALL-UNNAMED",
                              "-cp", f"{classes}:{RTS_CLASSES}",
                              "ghcjvm.rts.W299FfiBelchProbe"],
                             capture_output=True, timeout=120, check=False)
        out["__rc__"] = run.returncode
        out["__stderr__"] = run.stderr
        for line in run.stdout.decode(errors="replace").splitlines():
            if line.startswith(("PASS ", "FAIL ")):
                out[line.split()[1]] = line.startswith("PASS")
    return out

class Triad(unittest.TestCase):
    def need(self, *names):
        out = _probe()
        for n in names: self.assertTrue(out.get(n), n)
    def test_regression(self):
        # trace001/cgrun025 shape through the dispatch leg: verbatim, one LF.
        self.assertEqual(_probe()["__rc__"], 0, _probe()["__stderr__"])
        self.assertTrue(_probe()["__stderr__"].startswith(b"one\nfish\n"))
        self.assertEqual(_probe()["__stderr__"], EXPECTED_STDERR)
    def test_positive(self):
        self.assertEqual(_probe()["__stderr__"], EXPECTED_STDERR)
    def test_negative(self):
        self.need("neg-badfmt", "neg-multi", "neg-shortargs", "neg-stringargs", "neg-nullmsg")

if __name__ == "__main__":
    unittest.main()
