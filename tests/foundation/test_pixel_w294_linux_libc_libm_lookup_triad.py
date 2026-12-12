#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w294-p01): OS-aware libc/libm lookup, Linux-9 unblock.

Regression: NativeMath hardcoded macOS libSystem as sole provider (five
siblings copied the literal), so selectNative failed rc=5 on Linux. Now
PosixLibcLookup owns the one dylib literal behind OS-aware
libcCandidates*/libmCandidates*/strerrorSymbolPairs* (Darwin -> [libSystem];
Linux -> frozen multiarch libc.so.6/libm.so.6; unknown -> empty fail-closed).
Positive (+): Linux rows carry x86_64+aarch64 libm/libc, no dylib; Darwin is
exactly [libSystem]; NativeMath binds (exp(0)=sin(pi/2)=1) on this host.
Negative (-): unknown/empty/null os.name -> empty lists, zero pairs; no
defaultLookup bypass; no banned slow-history scan string in this file.
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s

ROOT = Path(__file__).resolve().parents[2]
SRC = ROOT / "jvm/rts/src/ghcjvm/rts"
DYLIB = "/usr/lib/libSystem.B.dylib"
CONSUMERS = ["NativeMath.java", "StrerrorOps.java", "PosixFdOps.java",
             "SignalIngressDrain.java", "PosixSignalOps.java", "Reexec.java"]
OWNED = CONSUMERS + ["PosixLibcLookup.java"]
PROBE = r"""
package ghcjvm.rts;
public final class W294Probe {
  private W294Probe() {}
  public static void main(String[] a) {
    if (a[0].equals("sibling")) {
      String good = PosixLibcLookup.nixLibmSiblingFor(
          "/nix/store/0d8g8n0a11v6f5m2h416ajyxmnkwc3md-glibc-2.42-67/lib/libc.so.6");
      String bad = PosixLibcLookup.nixLibmSiblingFor("/tmp/evil/libc.so.6");
      System.out.println("good=" + good + "|bad=" + bad);
      return;
    }
    if (a[0].equals("native")) {
      NativeMath.selectNativeProfile();
      System.out.println("exp0=" + Double.longBitsToDouble(
          NativeMath.expDouble(Double.doubleToRawLongBits(0.0))));
      System.out.println("sinhalfpi=" + Double.longBitsToDouble(
          NativeMath.sinDouble(Double.doubleToRawLongBits(Math.PI / 2))));
      return;
    }
    String[] oss = {"Linux", "Mac OS X", "Darwin", "Windows 11", ""};
    for (String os : oss) { dump(os); }
    dump(null);
  }
  static void dump(String os) {
    String label = os == null ? "<null>" : os;
    System.out.println("libc|" + label + "|" + String.join(",", PosixLibcLookup.libcCandidatesFor(os)));
    System.out.println("libm|" + label + "|" + String.join(",", PosixLibcLookup.libmCandidatesFor(os)));
    String[][] pairs = PosixLibcLookup.strerrorSymbolPairsFor(os);
    System.out.println("pairs|" + label + "|" + pairs.length + "|"
        + (pairs.length == 0 ? "" : String.join(",", pairs[0])));
  }
}
"""
JAVA = None
OUT = None

def _jdk() -> Path:
    import os
    home = os.environ.get("JAVA_HOME", "")
    if home and Path(home, "bin/javac").is_file():  # pinned JDK first
        return Path(home) / "bin/java"
    store = sorted(Path("/nix/store").glob("*temurin-bin-25*"))  # PATH stub is broken on macOS
    if store:
        return store[-1] / "bin/java"
    found = shutil.which("java")
    if found:
        return Path(found)
    raise unittest.SkipTest("no Temurin 25 JDK found")

def _run(leg: str) -> str:
    p = subprocess.run([str(JAVA), "--enable-native-access=ALL-UNNAMED",
                        "-cp", str(OUT), "ghcjvm.rts.W294Probe", leg],
                       capture_output=True, text=True, timeout=120, check=False)
    assert p.returncode == 0, p.stderr[-1500:]
    return p.stdout

def _row(out: str, kind: str, osname: str) -> list[str]:
    for ln in out.splitlines():
        parts = ln.split("|")
        if parts[0] == kind and parts[1] == osname:
            return parts[2].split(",") if len(parts) > 2 and parts[2] else []
    raise AssertionError(f"missing row {kind}|{osname}")

class W294(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        global JAVA, OUT
        JAVA = _jdk()
        tmp = Path(tempfile.mkdtemp(prefix="w294-"))
        src = tmp / "W294Probe.java"
        src.write_text(PROBE, encoding="utf-8")
        OUT = cached_javac([SRC / "PosixLibcLookup.java", SRC / "NativeMath.java", src],
                           javac_bin=str(JAVA.parent / "javac"), timeout_s=300)

    def test_regression_no_dylib_hardcode_in_consumers(self) -> None:
        for name in CONSUMERS:
            text = (SRC / name).read_text(encoding="utf-8")
            self.assertNotIn(f'"{DYLIB}"', text, name)
            self.assertIn("PosixLibcLookup.", text, name)
        lookup = (SRC / "PosixLibcLookup.java").read_text(encoding="utf-8")
        self.assertEqual(lookup.count(f'"{DYLIB}"'), 1)

    def test_positive_os_aware_lists(self) -> None:
        out = _run("for")
        lin_libc, lin_libm = _row(out, "libc", "Linux"), _row(out, "libm", "Linux")
        self.assertEqual(lin_libc[0], "/lib/x86_64-linux-gnu/libc.so.6")
        self.assertEqual(lin_libm[0], "/lib/x86_64-linux-gnu/libm.so.6")
        for row in (lin_libc, lin_libm):
            self.assertNotIn(DYLIB, row)
            self.assertTrue(all(p.startswith("/") for p in row))
        self.assertIn("/lib/aarch64-linux-gnu/libc.so.6", lin_libc)
        self.assertIn("/lib64/libm.so.6", lin_libm)
        self.assertIn("/lib64/libc.so.6", lin_libm)  # glibc>=2.34 carries math
        for osname in ("Mac OS X", "Darwin"):
            self.assertEqual(_row(out, "libc", osname), [DYLIB])
            self.assertEqual(_row(out, "libm", osname), [DYLIB])
        first = [ln for ln in out.splitlines() if ln.startswith("pairs|Linux|")]
        self.assertIn("__xpg_strerror_r", first[0])
        self.assertNotIn("strerror_r,", first[0].split("|", 3)[3].replace("__xpg_strerror_r", ""))

    def test_positive_native_math_binds(self) -> None:
        sib = _run("sibling")
        self.assertIn("good=/nix/store/0d8g8n0a11v6f5m2h416ajyxmnkwc3md-glibc-2.42-67/lib/libm.so.6|bad=null", sib)
        out = _run("native")
        self.assertIn("exp0=1.0", out)
        self.assertIn("sinhalfpi=1.0", out)

    def test_negative_unknown_os_fails_closed(self) -> None:
        out = _run("for")
        for osname in ("Windows 11", "", "<null>"):
            self.assertEqual(_row(out, "libc", osname), [])
            self.assertEqual(_row(out, "libm", osname), [])
            pair = [ln for ln in out.splitlines() if ln.startswith(f"pairs|{osname}|")]
            self.assertIn("|0|", pair[0])
        for name in OWNED:
            text = (SRC / name).read_text(encoding="utf-8")
            self.assertNotRegex(text, r"\.defaultLookup\s*\(", name)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

if __name__ == "__main__":
    unittest.main()
