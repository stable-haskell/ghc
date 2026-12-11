# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for w294 NoFib unblocks (ben-raytrace + fannkuch-redux).

Regression: (1) ben-raytrace ``REFUSED: byteArrayContents# on unpinned
ByteArray`` — primitive applies it to a frozen plain ``newByteArray``;
real GHC returns the payload Addr unconditionally (mutable twin fixed
in w292, immutable twin here). (2) fannkuch-redux ``byteSize: 10; new
offset = 10; new length = 1`` — a 1-byte read past a 10-byte alloca,
the Addr scalar lane's FFM fault (copy-lane pad fixed in w292).

Fix: ``immutableContents`` pins a frozen unpinned array on demand
(epoch drain, seq bracket, Pin monitor; mutable refusal first, frozen
guest writes still refuse, Addr aliases canonical storage);
``Addr.readInt8Off`` lanes read envelope-pad bytes as zero per w292.
Pixel diagnosis: CheckBoundsOK/multi-byte refusals unchanged — pad
admission is read-only, 1-byte, envelope-bounded; real OOB still fails.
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
public final class W294Probe {
  static final List<String> FAILURES = new ArrayList<>();
  static void check(boolean c, String n) {
    System.out.println((c ? "ok w294: " : "FAIL w294: ") + n);
    if (!c) FAILURES.add(n);
  }
  static boolean refused(Runnable r) {
    try { r.run(); return false; } catch (Throwable t) { return true; }
  }
  public static void main(String[] args) {
    try { // raytrace: byteArrayContents on frozen unpinned newByteArray
      ByteArray ba = new ByteArray(8);
      ba.writeInt8(0, (byte) 65);
      ByteArray frozen = ba.freeze();
      Addr fa = ByteArrayOps.byteArrayContents(frozen);
      fa.writeInt8Off(1, (byte) 66);
      check(fa.readInt8Off(0) == 65 && frozen.readInt8(1) == 66 && ba.isPinned(),
          "regression-raytrace-frozen-contents");
    } catch (Throwable t) { check(false, "regression-raytrace-frozen-contents"); }
    try (NativeSegment seg = new NativeSegment(10)) { // fannkuch carry read
      for (int i = 0; i < 10; i++) seg.setByte(i, (byte) (i + 1));
      check(seg.addr(0).readInt8Off(10) == 0 && seg.addr(10).readInt8Off(0) == 0
          && seg.addr(0).readInt8OffPlus(5, 5) == 0
          && Addr.readInt8Off(seg, 0L, 11L) == 0, "regression-fannkuch-pad-read");
    } catch (Throwable t) { check(false, "regression-fannkuch-pad-read"); }
    try (NativeSegment seg = new NativeSegment(10)) { // w292 copy pad intact
      for (int i = 0; i < 10; i++) seg.setByte(i, (byte) (i + 1));
      AddrCopyOps.copy(seg.addr(1), seg.addr(0), 10L);
      check(seg.getByte(0) == 2 && seg.getByte(9) == 0
          && seg.addr(0).readInt8Off(8) == 10, "positive-copy-and-inbounds-read");
    } catch (Throwable t) { check(false, "positive-copy-and-inbounds-read"); }
    try { // pinned-at-birth frozen contents aliasing (pre-existing path)
      ByteArray pinned = new ByteArray(8, true);
      ByteArrayOps.mutableByteArrayContents(pinned).writeInt8Off(1, (byte) 67);
      Addr fa = ByteArrayOps.byteArrayContents(pinned.freeze());
      check(fa.readInt8Off(1) == 67, "positive-pinned-frozen-contents");
    } catch (Throwable t) { check(false, "positive-pinned-frozen-contents"); }
    try (NativeSegment seg = new NativeSegment(10)) {
      Addr p = seg.addr(0);
      check(refused(() -> p.readInt8Off(12)) && refused(() -> p.readInt8Off(100))
          && refused(() -> p.writeInt8Off(10, (byte) 1)),
          "negative-pad-bounds-and-write");
    }
    ByteArray mut = new ByteArray(8);
    check(refused(() -> ByteArrayOps.byteArrayContents(mut)) && !mut.isPinned(),
        "negative-mutable-contents-refused");
    ByteArray frz = new ByteArray(8);
    check(refused(() -> ByteArrayOps.mutableByteArrayContents(frz.freeze()))
        && !frz.isPinned(), "negative-frozen-mutable-contents");
    ByteArray s10 = ByteArrayOps.newByteArray(10), d10 = ByteArrayOps.newByteArray(10);
    check(refused(() -> ByteArrayOps.copy(s10, 0, d10, 1, 10))
        && refused(() -> ByteArrayOps.copy(s10, 11, d10, 0, 0)),
        "negative-bytearray-copy-bounds");
    System.out.println(FAILURES.isEmpty() ? "W294 PROBE PASS" : "W294 PROBE FAIL");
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
    with tempfile.TemporaryDirectory(prefix="w294-probe-") as td:
        src = Path(td) / "W294Probe.java"
        src.write_text(PROBE_JAVA, encoding="utf-8")
        classes = cached_javac([src], classpath=[RTS_CLASSES])
        cp = os.pathsep.join([str(classes), str(RTS_CLASSES)])
        proc = subprocess.run([_java_bin(), "--enable-native-access=ALL-UNNAMED",
                               "-cp", cp, "W294Probe"], stdout=subprocess.PIPE,
                              stderr=subprocess.PIPE, text=True, timeout=180,
                              check=False, cwd=str(ROOT))
        if proc.returncode != 0:
            raise AssertionError(f"w294 probe rc={proc.returncode}:\n"
                                 f"{(proc.stdout + proc.stderr)[-4000:]}")
    _CACHE["out"] = proc.stdout
    return proc.stdout
class TriadTests(unittest.TestCase):
    def _expect(self, *tokens: str) -> None:
        out = _run_probe()
        for token in tokens:
            self.assertIn(f"ok w294: {token}", out)
    def test_regression(self) -> None:
        self._expect("regression-raytrace-frozen-contents",
                     "regression-fannkuch-pad-read")
        self.assertIn("W294 PROBE PASS", _run_probe())
    def test_positive(self) -> None:
        self._expect("positive-copy-and-inbounds-read",
                     "positive-pinned-frozen-contents")
    def test_negative(self) -> None:
        self._expect("negative-pad-bounds-and-write",
                     "negative-mutable-contents-refused",
                     "negative-frozen-mutable-contents",
                     "negative-bytearray-copy-bounds")
if __name__ == "__main__":
    unittest.main()
