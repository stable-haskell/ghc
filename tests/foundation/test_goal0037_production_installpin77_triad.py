#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 installpin77 triad for scripts/install_unified.sh.

Regression (-): explicitly supplied bcprov bytes whose SHA-256 is not
the pinned bcprov 1.83 digest (fake fixture bytes, or the real jar
with one byte flipped) must be refused before anything is published:
fresh PREFIX stays absent, an existing PREFIX keeps its unrelated
files and gains no libexec tree, and no staging leftovers remain.
Positive (+): the real pinned bcprov jar installs byte-identically
under libexec/ghc-jvm/deps/. Writes stay inside temporary dirs.
"""
from __future__ import annotations
import hashlib, os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/install_unified.sh"
BCPROV_NAME = "bcprov-jdk18on-1.83.jar"
PINNED_SHA256 = "82cf3a2af766c3bc874f6d36b9f20a8b99a8f09762dc776e8a227a45d8daaafb"
# Real pinned bytes: env override, else repo-relative pinned deps path.
BCPROV_PINNED = Path(os.environ.get(
    "G37_BCPROV_JAR", ROOT / ".build/deps/bcprov-jdk18on-1.83.jar"))

def make_assets(base: Path, bcprov_bytes: bytes) -> dict:
    base.mkdir(parents=True, exist_ok=True)
    exe = base / "fake-ghc"
    exe.write_bytes(b"#!/bin/sh\necho fake-ghc\n"); exe.chmod(0o755)
    libdir = base / "libdir"; (libdir / "package.conf.d").mkdir(parents=True)
    (libdir / "package.conf.d/base.conf").write_text("name: base\n")
    (libdir / "settings").write_text("fake settings\n")
    rts = base / "rts"; (rts / "ghcjvm/rts").mkdir(parents=True)
    (rts / "ghcjvm/rts/JarMain.class").write_bytes(b"fake-class\n")
    bcprov = base / BCPROV_NAME; bcprov.write_bytes(bcprov_bytes)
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

class InstallPin77(unittest.TestCase):
    def setUp(self):
        self.tmp = Path(tempfile.mkdtemp(prefix="g37-installpin77-"))
        self.addCleanup(shutil.rmtree, self.tmp, True)
        self.root = self.tmp / "project/repo"
        self.script = self.root / "scripts/install_unified.sh"
        self.script.parent.mkdir(parents=True)
        shutil.copy2(SCRIPT, self.script)
        self.pinned_bytes = BCPROV_PINNED.read_bytes()
        self.assertEqual(hashlib.sha256(self.pinned_bytes).hexdigest(),
                         PINNED_SHA256)
    def run_install(self, prefix: Path, assets: dict):
        env = {k: v for k, v in os.environ.items()
               if k not in ("BUILD_ROOT", "G37_BCPROV_JAR")
               and not k.startswith("GHC_JVM_")
               and k not in ("EXE_GHC", "GHC_LIBDIR")}
        env.update(assets, PREFIX=str(prefix))
        return subprocess.run(["bash", str(self.script)], cwd=str(self.root),
                              env=env, capture_output=True, text=True,
                              timeout=120)
    def leftovers(self):
        return [p.name for p in self.tmp.rglob("*")
                if p.name.startswith(".goal0037-install.")]
    def test_positive_pinned_bcprov_installs(self):
        assets = make_assets(self.tmp / "good", self.pinned_bytes)
        prefix = self.tmp / "fresh prefix"
        res = self.run_install(prefix, assets)
        self.assertEqual(res.returncode, 0, res.stderr)
        installed = prefix / f"libexec/ghc-jvm/deps/{BCPROV_NAME}"
        self.assertEqual(installed.read_bytes(), self.pinned_bytes)
        self.assertEqual(hashlib.sha256(installed.read_bytes()).hexdigest(),
                         PINNED_SHA256)
        self.assertEqual(self.leftovers(), [])
    def test_regression_wrong_bcprov_refused_nothing_published(self):
        assets = make_assets(self.tmp / "bad", b"fake-bcprov\n")
        fresh = self.tmp / "never created"
        res = self.run_install(fresh, assets)
        self.assertNotEqual(res.returncode, 0)
        self.assertIn("pinned bcprov 1.83", res.stderr)
        self.assertFalse(fresh.exists())
        self.assertEqual(self.leftovers(), [])
    def test_negative_byte_flipped_and_existing_prefix_retained(self):
        flipped = bytearray(self.pinned_bytes); flipped[-1] ^= 0xFF
        assets = make_assets(self.tmp / "flipped", bytes(flipped))
        existing = self.tmp / "existing"; existing.mkdir()
        (existing / "keep.txt").write_text("unrelated\n")
        res = self.run_install(existing, assets)
        self.assertNotEqual(res.returncode, 0)
        self.assertIn("pinned bcprov 1.83", res.stderr)
        self.assertEqual((existing / "keep.txt").read_text(), "unrelated\n")
        self.assertFalse((existing / "libexec").exists())
        self.assertFalse((existing / "bin").exists())
        self.assertEqual(self.leftovers(), [])

if __name__ == "__main__":
    unittest.main()
