# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the w292 NoFib blockers (fannkuch + raytrace).

Regression: (1) fannkuch-redux final-carry ``moveArray p (p+1) 10`` over a
10-byte alloca threw "copyAddrToAddr# src range"; native memmove reads the
allocation's alignment slack (never consumed). (2) ben-raytrace via primitive
contents on plain ``newByteArray`` threw "REFUSED: mutableByteArrayContents#
on unpinned"; real GHC returns the payload Addr unconditionally.

Fix: AddrCopyOps admits a src end inside the owner's physical envelope,
zero-filling the pad tail (dst stays logical-bounded); ``mutableContents``
pins on demand under the Pin monitor after the frozen refusal, so the Addr
aliases canonical storage and pinning never precedes that refusal.
(+) exact in-bounds/overlap copies, pinned-at-birth and freeze-after-pin
contents aliasing. (-) src past envelope, dst overrun, past-end zero-length
base, frozen mutable contents (refuses, stays unpinned).
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
PROBE_JAVA = r'''
import ghcjvm.rts.*;
import java.util.*;
public final class W292Probe {
  static final List<String> FAILURES = new ArrayList<>();
  static void check(boolean c, String n) {
    System.out.println((c ? "ok w292: " : "FAIL w292: ") + n);
    if (!c) FAILURES.add(n);
  }
  static boolean refused(Runnable r) {
    try { r.run(); return false; } catch (Throwable t) { return true; }
  }
  public static void main(String[] args) {
    try (NativeSegment seg = new NativeSegment(10)) { // fannkuch src [1,11)
      for (int i = 0; i < 10; i++) seg.setByte(i, (byte) (i + 1));
      AddrCopyOps.copy(seg.addr(1), seg.addr(0), 10L);
      check(seg.getByte(0) == 2 && seg.getByte(8) == 10 && seg.getByte(9) == 0,
          "regression-fannkuch-src-pad");
    } catch (Throwable t) { check(false, "regression-fannkuch-src-pad"); }
    try { // raytrace: contents on plain unpinned newByteArray
      ByteArray ba = new ByteArray(16);
      ByteArrayOps.mutableByteArrayContents(ba).writeInt8Off(0, (byte) 65);
      check(ba.readInt8(0) == 65 && ba.isPinned(), "regression-raytrace-pin-on-demand");
    } catch (Throwable t) { check(false, "regression-raytrace-pin-on-demand"); }
    try (NativeSegment a = new NativeSegment(8); NativeSegment b = new NativeSegment(8)) {
      for (int i = 0; i < 8; i++) { a.setByte(i, (byte) (i + 1)); b.setByte(i, (byte) 0); }
      AddrCopyOps.copy(a.addr(0), b.addr(0), 8L);
      AddrCopyOps.copy(b.addr(0), b.addr(2), 6L); // overlap memmove
      check(b.getByte(0) == 1 && b.getByte(2) == 1 && b.getByte(7) == 6, "positive-copy-exact");
    }
    try {
      ByteArray pinned = new ByteArray(8, true);
      ByteArrayOps.mutableByteArrayContents(pinned).writeInt8Off(1, (byte) 66);
      ByteArray ba = new ByteArray(8);
      ByteArrayOps.mutableByteArrayContents(ba).writeInt8Off(0, (byte) 67);
      Addr fa = ByteArrayOps.byteArrayContents(ba.freeze());
      check(pinned.readInt8(1) == 66 && fa.readInt8Off(0) == 67, "positive-contents-aliasing");
    } catch (Throwable t) { check(false, "positive-contents-aliasing"); }
    try (NativeSegment seg = new NativeSegment(8)) {
      Addr p = seg.addr(0);
      check(refused(() -> AddrCopyOps.copy(p.plus(6), p, 4L)), "negative-src-past-envelope");
      check(refused(() -> AddrCopyOps.copy(p.plus(9), p, 0L)), "negative-zero-len-past-end");
    }
    try (NativeSegment seg = new NativeSegment(10)) {
      Addr p = seg.addr(0);
      check(refused(() -> AddrCopyOps.copy(p.plus(1), p, 11L)), "negative-dst-overrun");
      check(refused(() -> AddrCopyOps.copy(p, p, 13L)), "negative-src-past-envelope-10");
    }
    ByteArray ba = new ByteArray(8);
    boolean r = refused(() -> ByteArrayOps.mutableByteArrayContents(ba.freeze()));
    check(r && !ba.isPinned(), "negative-frozen-mutable-contents");
    System.out.println(FAILURES.isEmpty() ? "W292 PROBE PASS" : "W292 PROBE FAIL");
    if (!FAILURES.isEmpty()) System.exit(1);
  }
}
'''

def _java_bin() -> str:
    home = os.environ.get("JAVA_HOME", "").strip()
    if home and Path(home, "bin", "java").is_file():
        return str(Path(home, "bin", "java"))
    for cand in sorted(Path("/nix/store").glob("*-temurin-bin-25*")):
        if (cand / "bin" / "java").is_file():
            return str(cand / "bin" / "java")
    found = shutil.which("java")
    if not found:
        raise unittest.SkipTest("no java available")
    return found

_CACHE: dict[str, str] = {}

def _run_probe() -> str:
    if "out" in _CACHE:
        return _CACHE["out"]
    if not (RTS_CLASSES / "ghcjvm" / "rts" / "JarMain.class").is_file():
        raise unittest.SkipTest("built RTS classes unavailable; run make rts-build-fast")
    with tempfile.TemporaryDirectory(prefix="w292-probe-") as td:
        src = Path(td) / "W292Probe.java"
        src.write_text(PROBE_JAVA, encoding="utf-8")
        classes = cached_javac([src], classpath=[RTS_CLASSES])
        cp = os.pathsep.join([str(classes), str(RTS_CLASSES)])
        proc = subprocess.run([_java_bin(), "--enable-native-access=ALL-UNNAMED",
                               "-cp", cp, "W292Probe"], stdout=subprocess.PIPE,
                              stderr=subprocess.PIPE, text=True, timeout=180,
                              check=False, cwd=str(ROOT))
        if proc.returncode != 0:
            raise AssertionError(f"w292 probe rc={proc.returncode}:\n"
                                 f"{(proc.stdout + proc.stderr)[-4000:]}")
    _CACHE["out"] = proc.stdout
    return proc.stdout

class TriadTests(unittest.TestCase):
    def _expect(self, *tokens: str) -> None:
        out = _run_probe()
        for token in tokens:
            self.assertIn(f"ok w292: {token}", out)
    def test_regression(self) -> None:
        self._expect("regression-fannkuch-src-pad",
                     "regression-raytrace-pin-on-demand")
        self.assertIn("W292 PROBE PASS", _run_probe())
    def test_positive(self) -> None:
        self._expect("positive-copy-exact", "positive-contents-aliasing")
    def test_negative(self) -> None:
        self._expect("negative-src-past-envelope", "negative-zero-len-past-end",
                     "negative-dst-overrun", "negative-src-past-envelope-10",
                     "negative-frozen-mutable-contents")

if __name__ == "__main__":
    unittest.main()
