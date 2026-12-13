#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""pxmock103 triad for pixel_bootstrap_fixture (shared Goal 0037 contract).

(+): stage_env makes a matched exe/libdir + linked sources; make_stub
produces the production layout at the real BUILD_ROOT/PREFIX paths from
actual argv (leading PYTHON= first) incl. PRODUCTION_BOOT_CAPTURE docs.
(-): the wrapped body's own diagnostics/exit status survive verbatim.
Regression: repeated install-demo runs (fresh prefixes, and a repeat on
the same prefix) never wedge on symlink/dir collisions.
"""
from __future__ import annotations
import shutil, stat, subprocess, sys, tempfile, unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
from pixel_bootstrap_fixture import make_stub, stage_env


def write_exe(path: Path, body: str) -> None:
    path.write_text(body, encoding="utf-8")
    path.chmod(path.stat().st_mode | stat.S_IXUSR)


class PixelBootstrapFixturePxmock103Test(unittest.TestCase):
    def setUp(self) -> None:
        self.tmp = Path(tempfile.mkdtemp(prefix="pxmock103-"))
        self.addCleanup(shutil.rmtree, self.tmp, True)
        self.repo = self.tmp / "repo"
        self.repo.mkdir()
        self.env: dict = {}
        stage_env(self.tmp, self.repo, self.env)
        self.exe, self.lib = Path(self.env["EXE_GHC"]), Path(self.env["GHC_LIBDIR"])

    def _make(self, body: str) -> Path:
        m = self.tmp / "make"
        write_exe(m, make_stub(body))
        return m

    def _run(self, make: Path, *args: str) -> subprocess.CompletedProcess:
        return subprocess.run([str(make), "PYTHON=/usr/bin/python3", *args],
                              cwd=str(self.repo), capture_output=True,
                              text=True, timeout=60)

    def test_positive_stage_env_and_production_outputs(self) -> None:
        out = subprocess.run([str(self.exe), "--print-libdir"],
                             capture_output=True, text=True, timeout=60)
        self.assertEqual(out.stdout.strip(), str(self.lib))
        self.assertTrue((self.lib / "settings").stat().st_size > 0)
        self.assertTrue((self.lib / "package.conf.d" / "base.conf").is_file())
        for rel in ("native-hs/Stub.hs", "frontend/app/GhcJvm/Frontend/Driver.hs",
                    "frontend/src/GhcJvm/Frontend/Json.hs",
                    "frontend/src/GhcJvm/Frontend/Export.hs",
                    "frontend/src/GhcJvm/Frontend/GhcCompatAdapter.hs"):
            self.assertTrue((self.repo / rel).is_file(), rel)
        self.assertNotIn("GHC_JVM_EXE_GHC", self.env)
        build, inst, cap = self.tmp / "b", self.tmp / "i1", self.tmp / "cap"
        make = self._make("#!/bin/sh\necho orig-body-ran\nexit 0\n")
        p = self._run(make, "prepare-boot-archive-data", f"BUILD_ROOT={build}",
                      f"EXE_GHC={self.exe}", f"GHC_LIBDIR={self.lib}",
                      f"PRODUCTION_BOOT_CAPTURE={cap}")
        self.assertEqual(p.returncode, 0, p.stderr)
        self.assertIn("orig-body-ran", p.stdout)
        self.assertTrue((build / "boot-archive/boot-archive.jar").stat().st_size > 0)
        self.assertIn("producer=production-boot-jar",
                      (build / "boot-archive/producer-evidence.txt").read_text())
        self.assertTrue((build / "boot-archive/production-boot-producer-receipt.sha256").is_file())
        self.assertTrue((cap / "docs/X.jstg.json").stat().st_size > 0)
        self.assertFalse((cap / "docs/GHC.Internal.Prim.Panic.jstg.json").exists())
        self.assertTrue((cap / "GHC.Internal.Prim.Panic.jstg.json").stat().st_size > 0)
        p = self._run(make, "install-demo", f"BUILD_ROOT={build}", f"PREFIX={inst}",
                      f"EXE_GHC={self.exe}", f"GHC_LIBDIR={self.lib}",
                      f"GHC_JVM_PRODUCTION_BOOT_JAR={build}/boot-archive/boot-archive.jar")
        self.assertEqual(p.returncode, 0, p.stderr)
        root = inst / "libexec/ghc-jvm"
        self.assertEqual((inst / "bin/ghc").read_bytes(), self.exe.read_bytes())
        self.assertTrue((inst / "bin/ghc").stat().st_mode & stat.S_IXUSR)
        self.assertEqual((inst / "bin/jvm-unknown-java25-ghc").resolve(),
                         (inst / "bin/ghc").resolve())
        self.assertTrue((root / "lib/settings").stat().st_size > 0)
        self.assertEqual((root / "boot.jar").read_bytes(),
                         (build / "boot-archive/boot-archive.jar").read_bytes())
        for rel in ("rts-classes/ghcjvm/rts/JarMain.class",
                    "deps/bcprov-jdk18on-1.83.jar", "nativedir/native.json",
                    "licenses/LICENSE"):
            self.assertTrue((root / rel).stat().st_size > 0, rel)

    def test_regression_repeated_install_demo_no_collision(self) -> None:
        make = self._make("#!/bin/sh\nexit 0\n")
        jar = self.tmp / "b/boot-archive/boot-archive.jar"
        jar.parent.mkdir(parents=True); jar.write_text("jar\n")
        for name in ("i1", "i2"):
            inst = self.tmp / name
            p = self._run(make, "install-demo", f"PREFIX={inst}",
                          f"EXE_GHC={self.exe}", f"GHC_LIBDIR={self.lib}",
                          f"GHC_JVM_PRODUCTION_BOOT_JAR={jar}")
            self.assertEqual(p.returncode, 0, p.stderr)
            self.assertTrue((inst / "bin/ghc").is_file(), name)
        again = self._run(make, "install-demo", f"PREFIX={self.tmp / 'i1'}",
                          f"EXE_GHC={self.exe}", f"GHC_LIBDIR={self.lib}",
                          f"GHC_JVM_PRODUCTION_BOOT_JAR={jar}")
        self.assertEqual(again.returncode, 0, again.stderr)

    def test_negative_wrapped_body_diagnostics_preserved(self) -> None:
        make = self._make("#!/bin/sh\necho orig-diagnostic >&2\nexit 7\n")
        cap = self.tmp / "cap-neg"
        p = self._run(make, "prepare-boot-archive-data",
                      f"BUILD_ROOT={self.tmp / 'b'}",
                      f"PRODUCTION_BOOT_CAPTURE={cap}")
        self.assertEqual(p.returncode, 7)
        self.assertIn("orig-diagnostic", p.stderr)
        self.assertTrue((cap / "docs/X.jstg.json").stat().st_size > 0)


if __name__ == "__main__":
    unittest.main()
