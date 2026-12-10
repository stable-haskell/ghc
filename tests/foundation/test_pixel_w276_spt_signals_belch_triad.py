#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w276-s3d: SPT keys + masked raise + belch edges.

Regression: StableTable had no deterministic hs_spt_key_count/hs_spt_lookup
backing (only MallocOps' unordered map); PosixSignalOps had no mask-safe
raise (a raw raise could leak a blocked mask); ErrorBelchOps REFUSED %c/%o.
+: sorted stable SPT keys, first-wins, count/lookup; raiseMasked delivers
an ignored scratch signal and restores the exact prior mask; %c/%o render
per C with width/flags/precision. -: null SPT referent, SIGKILL/SIGSTOP/
out-of-range raise, pure-profile raise, octal text "8", non-numeric %c,
oversize precision all fail closed.
"""
from __future__ import annotations
import functools, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, resolve_javac  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
SRCS = [RTS / n for n in ("StableTable.java", "PosixSignalOps.java", "ErrorBelchOps.java")]
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
POSI_LIB = next(iter(sorted(ROOT.glob(".build/**/libposixsignal.*"))), None)
PROBE = r"""
package ghcjvm.rts;
import java.nio.charset.StandardCharsets;
import java.util.*;
public final class W276S3dProbe {
  static int fails = 0;
  static byte[] u(String s) { return s.getBytes(StandardCharsets.UTF_8); }
  static Addr st(String s) { byte[] b = u(s); return Addr.staticBytes(Arrays.copyOf(b, b.length + 1)); }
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
  public static void main(String[] a) {
    boolean mac = System.getProperty("os.name", "").startsWith("Mac");
    int usr1 = mac ? 30 : 10, stop = mac ? 17 : 19;
    StableTable t = new StableTable();
    t.registerStaticPtr(2, 1, "b"); t.registerStaticPtr(1, 9, "a");
    t.registerStaticPtr(1, 3, "c"); t.registerStaticPtr(2, 1, "dup");
    ck("spt-count", t.sptKeyCount() == 3);
    ck("spt-first-wins", "b".equals(t.sptLookup(2, 1)));
    ck("spt-hit", "a".equals(t.sptLookup(1, 9)) && "c".equals(t.sptLookup(1, 3)));
    ck("spt-miss-null", t.sptLookup(9, 9) == null);
    List<long[]> ks = t.sptKeysSorted();
    ck("spt-sorted", ks.size() == 3 && ks.get(0)[0] == 1 && ks.get(0)[1] == 3
        && ks.get(1)[1] == 9 && ks.get(2)[0] == 2 && ks.get(2)[1] == 1);
    ck("spt-sorted-stable", t.sptKeysSorted().get(0)[1] == 3);
    rf("spt-null-refused", () -> t.registerStaticPtr(5, 5, null));
    rf("raise-kill-refused", () -> PosixSignalOps.checkRaiseable(9));
    rf("raise-stop-refused", () -> PosixSignalOps.checkRaiseable(stop));
    rf("raise-zero-refused", () -> PosixSignalOps.checkRaiseable(0));
    rf("raise-huge-refused", () -> PosixSignalOps.checkRaiseable(100000));
    PosixSignalOps.checkRaiseable(usr1);
    rf("raise-pure-refused", () -> PosixSignalOps.raiseMasked(usr1));
    eq("belch-regr-w5d", ErrorBelchOps.expandFormat(u("%5d"), Addr.pure(42)), "   42");
    eq("belch-c", ErrorBelchOps.expandFormat(u("%c"), Addr.pure(97)), "a");
    eq("belch-w5c", ErrorBelchOps.expandFormat(u("%5c"), Addr.pure(97)), "    a");
    eq("belch-left-c", ErrorBelchOps.expandFormat(u("%-5c"), Addr.pure(97)), "a    ");
    ck("belch-c-raw-byte", ErrorBelchOps.expandFormat(u("%c"), Addr.pure(200)).length == 1
        && ErrorBelchOps.expandFormat(u("%c"), Addr.pure(200))[0] == (byte) 200);
    eq("belch-o", ErrorBelchOps.expandFormat(u("%o"), Addr.pure(8)), "10");
    eq("belch-hash-o", ErrorBelchOps.expandFormat(u("%#o"), Addr.pure(8)), "010");
    eq("belch-hash-o0", ErrorBelchOps.expandFormat(u("%#o"), Addr.pure(0)), "0");
    eq("belch-prec-o", ErrorBelchOps.expandFormat(u("%.3o"), Addr.pure(8)), "010");
    eq("belch-lo", ErrorBelchOps.expandFormat(u("%lo"), Addr.pure(8)), "10");
    rf("belch-o-text8", () -> ErrorBelchOps.expandFormat(u("%o"), st("8")));
    rf("belch-c-text", () -> ErrorBelchOps.expandFormat(u("%c"), st("xy")));
    rf("belch-huge-prec", () -> ErrorBelchOps.expandFormat(u("%.99999s"), st("m")));
    rf("belch-doubled-c", () -> ErrorBelchOps.expandFormat(u("%c%c"), Addr.pure(1)));
    if (System.getProperty("ghcjvm.posi.lib", "").isEmpty()) {
      System.out.println("SKIP native-raise-mask (no libposixsignal)");
    } else {
      PosixSignalOps.selectNativeProfile(); PosixTermOps.selectNativeProfile();
      int prior = PosixSignalOps.install(usr1, SignalHandlerStore.STG_SIG_IGN);
      byte[] before = PosixSignalOps.maskSnapshot();
      int rc = PosixSignalOps.raiseMasked(usr1);
      byte[] after = PosixSignalOps.maskSnapshot();
      ck("raise-native-rc", prior != SignalHandlerStore.STG_SIG_ERR && rc == 0);
      ck("raise-mask-restored", Arrays.equals(before, after));
      PosixSignalOps.install(usr1, SignalHandlerStore.STG_SIG_DFL);
    }
    if (fails > 0) { System.out.println("PROBE-FAILURES=" + fails); System.exit(1); }
    System.out.println("PROBE-OK");
  }
}
"""
@functools.lru_cache(maxsize=1)
def _probe() -> dict:
    out = {}
    with tempfile.TemporaryDirectory(prefix="w276s3d-") as tmp:
        src = Path(tmp) / "W276S3dProbe.java"; src.write_text(PROBE, encoding="utf-8")
        classes = cached_javac([*SRCS, src], classpath=[RTS_CLASSES], javac_bin=resolve_javac())
        java = str(Path(resolve_javac()).parent / "java")
        args = [java, "--enable-native-access=ALL-UNNAMED"]
        if POSI_LIB is not None:
            args.append(f"-Dghcjvm.posi.lib={POSI_LIB}")
        args += ["-cp", f"{classes}:{RTS_CLASSES}", "ghcjvm.rts.W276S3dProbe"]
        run = subprocess.run(args, capture_output=True, timeout=120, check=False)
        assert run.returncode == 0, run.stdout[-1500:] + run.stderr[-1500:]
        for line in run.stdout.decode().splitlines():
            if line.startswith(("PASS ", "FAIL ")):
                out[line.split()[1]] = line.startswith("PASS")
    return out
class Triad(unittest.TestCase):
    def need(self, *names):
        out = _probe()
        for n in names: self.assertTrue(out.get(n), n)
    def test_regression(self): self.need("belch-regr-w5d", "spt-count", "spt-hit")
    def test_positive(self):
        self.need("spt-first-wins", "spt-sorted", "spt-sorted-stable", "belch-c",
                  "belch-w5c", "belch-left-c", "belch-c-raw-byte", "belch-o",
                  "belch-hash-o", "belch-hash-o0", "belch-prec-o", "belch-lo")
        if POSI_LIB is not None: self.need("raise-native-rc", "raise-mask-restored")
    def test_negative(self):
        self.need("spt-null-refused", "spt-miss-null", "raise-kill-refused",
                  "raise-stop-refused", "raise-zero-refused", "raise-huge-refused",
                  "raise-pure-refused", "belch-o-text8", "belch-c-text",
                  "belch-huge-prec", "belch-doubled-c")
    def test_source_pins(self):
        for fn, sig in (("StableTable.java", "sptKeysSorted"),
                        ("PosixSignalOps.java", "raiseMasked"),
                        ("ErrorBelchOps.java", "FMT_FIELD_MAX")):
            self.assertIn(sig, (RTS / fn).read_text(encoding="utf-8"), fn)
if __name__ == "__main__":
    unittest.main()
