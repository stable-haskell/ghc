#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 (w277fix316): pure-profile numeric StablePtr# carrier triad.

Regression: pure-profile (allowUserFfi unset) lifted writes and
deRef/equal/free accepted Addr.pure(live-id)/Long(live-id) by word.
Positive (+): genuine object works pure; word-lane checks preserved
under explicit allowUserFfi=true only, restored in finally.
Negative (-): pure numeric carriers refuse even for a live id, refused
frees/writes leave carrier and registered cell intact, unknowns refuse.
Exact failing shape: pure-write-addr-live (pre-fix FAIL no-throw).
"""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SRC = ROOT / "jvm/rts/src"
TIMEOUT = 600
PROBE = r"""
package ghcjvm.rts;
public final class W277Fix316Probe {
  static int fails = 0;
  static void check(String n, boolean c, String d) {
    System.out.println((c ? "PASS " : "FAIL ") + n + " " + d); if (!c) fails++;
  }
  static void refuses(String n, Runnable r) {
    try { r.run(); check(n, false, "no-throw"); }
    catch (IllegalStateException e) { check(n, true, "refused"); }
  }
  public static void main(String[] x) {
    ByteArray mba = ByteArrayOps.newByteArray(16);
    Object sp = StablePtrOps.make(mba); long id = ((StableTable.StablePtr) sp).id;
    ByteArray pinned = ByteArrayOps.newPinnedByteArray(16);
    String prev = System.getProperty("ghcjvm.allowUserFfi");
    try {
      System.clearProperty("ghcjvm.allowUserFfi");
      check("positive.genuine-deref", StablePtrOps.deRef(sp) == mba, "genuine pure deref");
      check("positive.genuine-eq", StablePtrOps.equal(sp, sp) == 1L, "genuine pure eq");
      StablePtrCells.writeWord8ArrayAsStablePtr(pinned, 0, sp);
      check("positive.genuine-cell", StablePtrCells.readWord8ArrayAsStablePtr(pinned, 0) == sp, "genuine pure cell");
      refuses("regression.pure-write-addr-live", () -> StablePtrCells.writeWord8ArrayAsStablePtr(pinned, 0, Addr.pure(id)));
      refuses("regression.pure-write-long-live", () -> StablePtrCells.writeWord8ArrayAsStablePtr(pinned, 0, Long.valueOf(id)));
      check("regression.cell-not-destroyed", StablePtrCells.readWord8ArrayAsStablePtr(pinned, 0) == sp
          && StablePtrOps.deRef(sp) == mba, "registered carrier intact after refused writes");
      refuses("negative.pure-deref-addr", () -> StablePtrOps.deRef(Addr.pure(id)));
      refuses("negative.pure-deref-long", () -> StablePtrOps.deRef(Long.valueOf(id)));
      refuses("negative.pure-eq-addr", () -> StablePtrOps.equal(Addr.pure(id), sp));
      refuses("negative.pure-eq-long", () -> StablePtrOps.equal(sp, Long.valueOf(id)));
      refuses("negative.pure-free-addr", () -> StablePtrOps.free(Addr.pure(id)));
      refuses("negative.pure-free-long", () -> StablePtrOps.free(Long.valueOf(id)));
      check("negative.carrier-still-live", StablePtrOps.deRef(sp) == mba, "refused pure frees destroy nothing");
      refuses("negative.unknown-addr", () -> StablePtrOps.deRef(Addr.pure(1L << 40)));
      refuses("negative.unknown-long", () -> StablePtrOps.deRef(Long.valueOf(1L << 40)));
      refuses("negative.unknown-cell-write", () -> StablePtrCells.writeWord8ArrayAsStablePtr(pinned, 0, Addr.pure(1L << 40)));
      String before = System.getProperty("ghcjvm.allowUserFfi");
      try {
        System.setProperty("ghcjvm.allowUserFfi", "true");
        check("positive.ffi-deref", StablePtrOps.deRef(Addr.pure(id)) == mba && StablePtrOps.deRef(Long.valueOf(id)) == mba, "ffi wordlane deref");
        check("positive.ffi-eq", StablePtrOps.equal(Addr.pure(id), sp) == 1L && StablePtrOps.equal(Long.valueOf(id), Addr.pure(id)) == 1L, "ffi wordlane eq");
        // Raw FFI stores cannot overwrite a registered pure cell.
        refuses("negative.ffi-protected-cell", () -> StablePtrCells.writeWord8ArrayAsStablePtr(pinned, 0, Addr.pure(id)));
        ByteArray words = ByteArrayOps.newPinnedByteArray(16);
        StablePtrCells.writeWord8ArrayAsStablePtr(words, 0, Addr.pure(id));
        refuses("negative.ffi-nonword", () -> StablePtrCells.writeWord8ArrayAsStablePtr(words, 8, Long.valueOf(id)));
        StablePtrCells.writeWord8ArrayAsStablePtr(words, 8, sp);
        check("positive.ffi-cells", StablePtrCells.readWord8ArrayAsStablePtr(words, 0) == sp
            && StablePtrCells.readWord8ArrayAsStablePtr(words, 8) == sp, "ffi wordlane cells");
        StablePtrOps.free(Addr.pure(id));
        refuses("positive.ffi-free-stale", () -> StablePtrOps.deRef(sp));
      } finally {
        if (before == null) System.clearProperty("ghcjvm.allowUserFfi");
        else System.setProperty("ghcjvm.allowUserFfi", before);
      }
      check("positive.ffi-restored", before == null ? System.getProperty("ghcjvm.allowUserFfi") == null
          : before.equals(System.getProperty("ghcjvm.allowUserFfi")), "restored in finally");
    } finally {
      if (prev == null) System.clearProperty("ghcjvm.allowUserFfi");
      else System.setProperty("ghcjvm.allowUserFfi", prev);
    }
    System.out.println(fails == 0 ? "W277FIX316_OK" : "FAILURES=" + fails);
    if (fails > 0) System.exit(1);
  }
}
"""


def find_tool(name: str) -> str:
    cands: list[str] = []
    if os.environ.get("JAVA_HOME"):
        cands.append(os.path.join(os.environ["JAVA_HOME"], "bin", name))
    cands += sorted(glob.glob(f"/nix/store/*temurin-bin-25*/bin/{name}"))
    cands.append(shutil.which(name) or "")
    return next((c for c in cands if c and Path(c).is_file()), "")


def run(cmd: list[str], cwd: Path) -> subprocess.CompletedProcess[str]:
    if sys.platform == "darwin" and Path(cmd[0]).name == "java":
        policy = ("(version 1)(allow default)(deny network*)(deny file-write*)"
                  f'(allow file-write* (subpath "{cwd.resolve()}") (literal "/dev/null"))'
                  '(deny file-read* (subpath "/Users"))')
        cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=TIMEOUT)


class W277Fix316Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.java, cls.javac = find_tool("java"), find_tool("javac")
        assert cls.java, "java (Temurin 25) not found"
        assert cls.javac, "javac (Temurin 25) not found"
        cls.tmp = tempfile.TemporaryDirectory(prefix="w277fix316-")
        cls.addClassCleanup(cls.tmp.cleanup)
        cls.work = Path(cls.tmp.name)
        probe_dir = cls.work / "src" / "ghcjvm" / "rts"
        probe_dir.mkdir(parents=True)
        probe = probe_dir / "W277Fix316Probe.java"
        probe.write_text(PROBE, encoding="utf-8")
        cls.classes = cls.work / "classes"
        cls.classes.mkdir()
        proc = run([cls.javac, "-d", str(cls.classes), "-sourcepath", str(SRC), str(probe)], cls.work)
        assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
        cls.empty_cwd = cls.work / "empty-cwd"
        cls.empty_cwd.mkdir()
        cls.proc = run([cls.java, "--enable-native-access=ALL-UNNAMED", "-XX:-UsePerfData",
                        "-XX:ActiveProcessorCount=2", "-Xmx512m", "-Xverify:all",
                        "-cp", str(cls.classes), "ghcjvm.rts.W277Fix316Probe"], cls.empty_cwd)
        cls.out = cls.proc.stdout + cls.proc.stderr

    def test_regression_pure_live_id_writes_refuse_intact(self) -> None:
        self.assertEqual(self.proc.returncode, 0, self.out[-3000:])
        for label in ("regression.pure-write-addr-live", "regression.pure-write-long-live",
                      "regression.cell-not-destroyed"):
            self.assertIn(f"PASS {label}", self.out)
        self.assertNotIn("FAIL ", self.out)

    def test_positive_genuine_pure_and_ffi_wordlane(self) -> None:
        for label in ("positive.genuine-deref", "positive.genuine-eq", "positive.genuine-cell",
                      "positive.ffi-deref", "positive.ffi-eq", "positive.ffi-cells",
                      "positive.ffi-free-stale", "positive.ffi-restored"):
            self.assertIn(f"PASS {label}", self.out)
        self.assertIn("W277FIX316_OK", self.out)

    def test_negative_pure_numeric_and_unknown_refusals(self) -> None:
        for label in ("negative.pure-deref-addr", "negative.pure-deref-long",
                      "negative.pure-eq-addr", "negative.pure-eq-long",
                      "negative.pure-free-addr", "negative.pure-free-long",
                      "negative.carrier-still-live", "negative.unknown-addr",
                      "negative.unknown-long", "negative.unknown-cell-write"):
            self.assertIn(f"PASS {label}", self.out)


if __name__ == "__main__":
    unittest.main()
