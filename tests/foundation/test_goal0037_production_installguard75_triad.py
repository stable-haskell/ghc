#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 installguard75 triad for scripts/install_unified.sh.

Regression: a PREFIX reaching the repository (or a self-copy target)
through a symlinked parent was accepted by the old lexical-only
guards. Positive: fresh and existing-prefix installs from explicit
assets land the exact layout and keep unrelated files. Negative:
collisions and symlinked installed components refuse fail-closed,
originals retained, no partial tree and no staging leftovers.
All writes stay inside temporary directories.
"""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/install_unified.sh"
BCPROV_NAME = "bcprov-jdk18on-1.83.jar"
# Real pinned bcprov bytes (installer now refuses any other digest):
# env override, else the repo-relative pinned deps location.
BCPROV_PINNED = Path(os.environ.get(
    "G37_BCPROV_JAR", ROOT / ".build/deps/bcprov-jdk18on-1.83.jar"))

def make_assets(base: Path) -> dict:
    exe = base / "fake-ghc"
    exe.write_bytes(b"#!/bin/sh\necho fake-ghc\n"); exe.chmod(0o755)
    libdir = base / "libdir"; (libdir / "package.conf.d").mkdir(parents=True)
    (libdir / "package.conf.d/base.conf").write_text("name: base\n")
    (libdir / "settings").write_text("fake settings\n")
    rts = base / "rts"; (rts / "ghcjvm/rts").mkdir(parents=True)
    (rts / "ghcjvm/rts/JarMain.class").write_bytes(b"fake-class\n")
    bcprov = base / BCPROV_NAME; bcprov.write_bytes(BCPROV_PINNED.read_bytes())
    native = base / "native"; native.mkdir()
    (native / "native.json").write_text("{}\n")
    licenses = base / "licenses"; licenses.mkdir()
    (licenses / "LICENSE.txt").write_text("fake license\n")
    boot = base / "boot.jar"; boot.write_bytes(b"fake-boot-jar\n")
    return {"EXE_GHC": str(exe), "GHC_LIBDIR": str(libdir),
            "GHC_JVM_GHC_LIBDIR": str(libdir),
            "GHC_JVM_PRODUCTION_BOOT_JAR": str(boot),
            "GHC_JVM_RTS_CLASSES": str(rts), "GHC_JVM_BCPROV_JAR": str(bcprov),
            "GHC_JVM_NATIVE_DIR": str(native),
            "GHC_JVM_LICENSES_DIR": str(licenses)}

class InstallGuard75(unittest.TestCase):
    def setUp(self):
        self.tmp = Path(tempfile.mkdtemp(prefix="g37-installguard75-"))
        self.addCleanup(shutil.rmtree, self.tmp, True)
        self.assets = make_assets(self.tmp)
        self.root = self.tmp / "project/repo"
        self.script = self.root / "scripts/install_unified.sh"
        self.script.parent.mkdir(parents=True)
        shutil.copy2(SCRIPT, self.script)
    def run_install(self, prefix, **over):
        env = {k: v for k, v in os.environ.items()
               if k not in ("BUILD_ROOT",) and not k.startswith("GHC_JVM_")
               and k not in ("EXE_GHC", "GHC_LIBDIR")}
        env.update(self.assets, **over, PREFIX=str(prefix))
        return subprocess.run(["bash", str(self.script)], cwd=str(self.root), env=env,
                              capture_output=True, text=True, timeout=120)
    def assert_layout(self, prefix: Path):
        libexec = prefix / "libexec/ghc-jvm"
        self.assertEqual((prefix / "bin/ghc").read_bytes(),
                         Path(self.assets["EXE_GHC"]).read_bytes())
        self.assertTrue(os.access(prefix / "bin/ghc", os.X_OK))
        self.assertEqual((libexec / "lib/settings").read_text(), "fake settings\n")
        self.assertEqual((libexec / "boot.jar").read_bytes(), b"fake-boot-jar\n")
        self.assertTrue((libexec / "rts-classes/ghcjvm/rts/JarMain.class").is_file())
        self.assertEqual((libexec / f"deps/{BCPROV_NAME}").read_bytes(),
                         BCPROV_PINNED.read_bytes())
        self.assertTrue((libexec / "nativedir/native.json").is_file())
        self.assertTrue((libexec / "licenses/LICENSE.txt").is_file())
    def test_regression_empty_db_must_not_publish_unusable_compiler(self):
        db = Path(self.assets["GHC_LIBDIR"]) / "package.conf.d"
        (db / "base.conf").unlink()
        prefix = self.tmp / "empty-db"
        refused = self.run_install(prefix)
        self.assertNotEqual(refused.returncode, 0)
        self.assertIn("package.conf.d", refused.stderr)
        self.assertFalse(prefix.exists())
        db.rmdir()
        missing = self.run_install(prefix)
        self.assertNotEqual(missing.returncode, 0)
        self.assertIn("package.conf.d", missing.stderr)
        self.assertFalse(prefix.exists())

    def test_positive_fresh_and_existing_prefix(self):
        fresh = self.tmp / "fresh prefix"
        res = self.run_install(fresh)
        self.assertEqual(res.returncode, 0, res.stderr)
        self.assert_layout(fresh)
        existing = self.tmp / "existing"; existing.mkdir()
        (existing / "keep.txt").write_text("unrelated\n")
        res = self.run_install(existing)
        self.assertEqual(res.returncode, 0, res.stderr)
        self.assert_layout(existing)
        self.assertEqual((existing / "keep.txt").read_text(), "unrelated\n")
    def test_regression_symlinked_parent_into_repo_refused(self):
        alias = self.tmp / "alias"; alias.symlink_to(self.root, target_is_directory=True)
        res = self.run_install(alias / "sub75install")
        self.assertNotEqual(res.returncode, 0)
        self.assertIn("repository", res.stderr)
        self.assertFalse((self.root / "sub75install").exists())
        parent_link = self.tmp / "parentlink"
        parent_link.symlink_to(self.root.parent, target_is_directory=True)
        res = self.run_install(parent_link)
        self.assertNotEqual(res.returncode, 0)
        self.assertIn("repository", res.stderr)
    def test_regression_selfcopy_via_symlinked_parent_refused(self):
        real = self.tmp / "realp"; (real / "bin").mkdir(parents=True)
        exe = real / "bin/ghc"; exe.write_bytes(b"#!/bin/sh\n"); exe.chmod(0o755)
        linkparent = self.tmp / "linkparent"
        linkparent.symlink_to(self.tmp, target_is_directory=True)
        res = self.run_install(linkparent / "realp", EXE_GHC=str(exe))
        self.assertNotEqual(res.returncode, 0)
        self.assertIn("self-copy", res.stderr)
        self.assertEqual(exe.read_bytes(), b"#!/bin/sh\n")
    def test_negative_collision_preserves_sentinel_no_partial(self):
        prefix = self.tmp / "collide"; (prefix / "bin").mkdir(parents=True)
        sentinel = prefix / "bin/ghc"; sentinel.write_text("sentinel\n")
        res = self.run_install(prefix)
        self.assertNotEqual(res.returncode, 0)
        self.assertIn("collision", res.stderr)
        self.assertEqual(sentinel.read_text(), "sentinel\n")
        self.assertFalse((prefix / "libexec").exists())
    def test_negative_symlink_component_and_failed_fresh_leave_nothing(self):
        elsewhere = self.tmp / "elsewhere"; elsewhere.mkdir()
        prefix = self.tmp / "linkprefix"; prefix.mkdir()
        (prefix / "bin").symlink_to(elsewhere, target_is_directory=True)
        res = self.run_install(prefix)
        self.assertNotEqual(res.returncode, 0)
        self.assertIn("symlink", res.stderr)
        self.assertEqual(list(elsewhere.iterdir()), [])
        badboot = self.tmp / "empty-boot.jar"; badboot.write_bytes(b"")
        fresh = self.tmp / "never-created"
        res = self.run_install(fresh, GHC_JVM_PRODUCTION_BOOT_JAR=str(badboot))
        self.assertNotEqual(res.returncode, 0)
        self.assertFalse(fresh.exists())
        leftovers = [p.name for p in self.tmp.iterdir()
                     if p.name.startswith(".goal0037-install.")]
        self.assertEqual(leftovers, [])

if __name__ == "__main__":
    unittest.main()
