#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 nofibstage46 triad: nofib.sh exe-ghc production preflight.

Regression: nofib.sh exported only exe+boot jar; the four
JvmProductionJarInputs vars were unset, so every compile failed late
inside the Haskell packager. Positive (+): a complete
production-stage/ tree (prepare_production_assets.sh layout) is
discovered and printed; explicit paths are preserved verbatim.
Negative (-): incomplete/invalid sets and stale exe/boot artifacts
refuse early on actual runs; dry-run and explicit legacy unchanged.
Behavioural only: drives scripts/nofib.sh as a subprocess.
"""
from __future__ import annotations
import os, subprocess, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = str(ROOT / "scripts" / "nofib.sh")
PK_VARS = ("GHC_JVM_RTS_CLASSES", "GHC_JVM_BCPROV_JAR", "GHC_JVM_NATIVE_DIR", "GHC_JVM_LICENSES_DIR")
STRIP = PK_VARS + ("GHC_JVM_USE_EXE_GHC", "GHC_JVM_BACKEND_DRIVER", "GHC_JVM_EXE",
                   "GHC_JVM_EXE_GHC", "GHC_JVM_PRODUCTION_BOOT_JAR")


def put(p: Path, data: bytes) -> None:
    p.parent.mkdir(parents=True, exist_ok=True)
    p.write_bytes(data)


def make_assets(base: Path) -> dict:
    """Create one valid asset at each production location under base."""
    put(base / "rts/ghcjvm/rts/JarMain.class", b"\xca\xfe\xba\xbe\x00-v")
    put(base / "bcprov-jdk18on-1.83.jar", b"PK\x03\x04fake-bcprov")
    put(base / "nativedir/native.json", b"{}\n")
    put(base / "licenses/LICENSE", b"fake license\n")
    return {"GHC_JVM_RTS_CLASSES": str(base / "rts"),
            "GHC_JVM_BCPROV_JAR": str(base / "bcprov-jdk18on-1.83.jar"),
            "GHC_JVM_NATIVE_DIR": str(base / "nativedir"),
            "GHC_JVM_LICENSES_DIR": str(base / "licenses")}


def make_stage(build_root: Path) -> dict:
    """Create a complete production-stage tree; return its env paths."""
    s = build_root / "production-stage"
    put(s / "rts-classes/ghcjvm/rts/JarMain.class", b"\xca\xfe\xba\xbe\x00-v")
    put(s / "deps/bcprov-jdk18on-1.83.jar", b"PK\x03\x04fake-bcprov")
    put(s / "nativedir/native.json", b"{}\n")
    put(s / "licenses/LICENSE", b"fake license\n")
    return {"GHC_JVM_RTS_CLASSES": str(s / "rts-classes"),
            "GHC_JVM_BCPROV_JAR": str(s / "deps/bcprov-jdk18on-1.83.jar"),
            "GHC_JVM_NATIVE_DIR": str(s / "nativedir"),
            "GHC_JVM_LICENSES_DIR": str(s / "licenses")}


class NofibStage46Test(unittest.TestCase):
    def setUp(self):
        if not Path("/bin/bash").exists():
            self.skipTest("bash unavailable")
        self.tmp = tempfile.TemporaryDirectory(prefix="nofibstage46-")
        self.addCleanup(self.tmp.cleanup)
        self.work = Path(self.tmp.name)
        self.build = self.work / ".build"
        self.build.mkdir(parents=True)
        self.rev = subprocess.run(
            ["git", "rev-parse", "HEAD"], cwd=ROOT, capture_output=True,
            text=True, check=True, timeout=15).stdout.strip()
        self.exe = self.work / "ghc"
        self.exe.write_text("#!/bin/sh\n"); self.exe.chmod(0o755)
        self.boot = self.work / "production-boot.jar"
        self.boot.write_bytes(b"PK\x03\x04boot")

    def run_sh(self, extra_env=None, extra_args=(), dry=True):
        env = {k: v for k, v in os.environ.items() if k not in STRIP}
        env.update({"GHC_JVM_EXE": str(self.exe),
                    "GHC_JVM_PRODUCTION_BOOT_JAR": str(self.boot),
                    "ENTRYPOINT_BUILD_ROOT": str(self.build)})
        if extra_env:
            env.update(extra_env)
        argv = ["bash", SCRIPT, f"temurin-jar@{self.rev}", "fast",
                "--allow-dirty", "--allow-no-git", *extra_args]
        if dry:
            argv.append("--dry-run")
        return subprocess.run(argv, cwd=ROOT, env=env, capture_output=True,
                              text=True, timeout=60)

    def test_positive_stage_discovery_and_explicit_preserved(self):
        stage_env = make_stage(self.build)
        prod = self.run_sh()
        self.assertEqual(prod.returncode, 0, prod.stderr[-500:])
        self.assertIn("--use-exe-ghc", prod.stdout)
        for var, path in stage_env.items():
            self.assertIn(f"{var}={path}", prod.stdout)
        explicit = make_assets(self.work / "explicit")
        mixed = self.run_sh({**explicit,
                             "GHC_JVM_RTS_CLASSES": explicit["GHC_JVM_RTS_CLASSES"]})
        self.assertEqual(mixed.returncode, 0, mixed.stderr[-500:])
        for var, path in explicit.items():
            self.assertIn(f"{var}={path}", mixed.stdout)

    def test_positive_dry_run_incomplete_and_legacy_preserved(self):
        # Dry-run never refuses on the asset set (pre-existing contract).
        prod = self.run_sh()
        self.assertEqual(prod.returncode, 0, prod.stderr[-500:])
        self.assertIn("BACKEND_DRIVER=exe-ghc", prod.stdout)
        receipt = self.build / "boot-archive" / "validation-receipt.json"
        receipt.parent.mkdir(parents=True)
        receipt.write_text('{"commit":"' + self.rev + '"}\n')
        legacy = self.run_sh(extra_args=("--legacy-java-compiler",))
        self.assertEqual(legacy.returncode, 0, legacy.stderr[-500:])
        self.assertIn("--legacy-java-compiler", legacy.stdout)
        self.assertIn("BACKEND_DRIVER=java-compiler", legacy.stdout)

    def test_regression_actual_run_refuses_incomplete_set_early(self):
        valid = make_assets(self.work / "valid")
        valid["GHC_JVM_BCPROV_JAR"] = str(self.work / "absent-bcprov.jar")
        res = self.run_sh(valid, dry=False)
        self.assertNotEqual(res.returncode, 0)
        self.assertIn("incomplete exe-ghc production asset set", res.stderr)
        self.assertIn("GHC_JVM_BCPROV_JAR", res.stderr)

    def test_negative_explicit_invalid_never_substituted(self):
        make_stage(self.build)
        bogus = str(self.work / "bogus-rts")
        dry = self.run_sh({"GHC_JVM_RTS_CLASSES": bogus})
        self.assertEqual(dry.returncode, 0, dry.stderr[-500:])
        self.assertIn(f"GHC_JVM_RTS_CLASSES={bogus}", dry.stdout)
        valid = make_assets(self.work / "valid")
        valid["GHC_JVM_RTS_CLASSES"] = bogus
        res = self.run_sh(valid, dry=False)
        self.assertNotEqual(res.returncode, 0)
        self.assertIn("GHC_JVM_RTS_CLASSES", res.stderr)

    def test_negative_stale_boot_and_exe_refused_on_actual(self):
        valid = make_assets(self.work / "valid")
        old = 946684800  # 2000-01-01, predates any jvm/rts/src commit
        os.utime(self.boot, (old, old))
        res = self.run_sh(valid, dry=False)
        self.assertNotEqual(res.returncode, 0)
        self.assertIn("stale production boot jar", res.stderr)
        self.boot.write_bytes(b"PK\x03\x04boot")
        os.utime(self.exe, (old, old))
        res = self.run_sh(valid, dry=False)
        self.assertNotEqual(res.returncode, 0)
        self.assertIn("stale stage1 exe:ghc", res.stderr)


if __name__ == "__main__":
    unittest.main()
