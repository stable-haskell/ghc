#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 assets45 triad for scripts/prepare_production_assets.sh.

Fixture-only (fake RTS/bcprov/native/pinned-GHC trees, temp build root).
Regression: no atomic, hash-verified staging path independent of the
legacy Java compiler existed, so partial/stale assets could be consumed.
(+): staging publishes the four exported dirs hash-verified; the RTS leg
uses only javac with the pinned provider. (-): bcprov mismatch,
missing JarMain/license, unknown flags fail closed, print no env, and
preserve any previously published stage byte-for-byte.
"""
from __future__ import annotations

import hashlib, os, platform, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts" / "prepare_production_assets.sh"
def sha256(p: Path) -> str:
    return hashlib.sha256(p.read_bytes()).hexdigest()
def native_key_file() -> tuple[str, str]:
    h = (platform.system(), platform.machine())
    m = {("Darwin", "arm64"): ("darwin64", "libposixsignal.dylib"),
         ("Darwin", "aarch64"): ("darwin64", "libposixsignal.dylib"),
         ("Darwin", "x86_64"): ("darwin64", "libposixsignal.dylib"),
         ("Linux", "x86_64"): ("linux-x86_64", "libposixsignal.so"),
         ("Linux", "amd64"): ("linux-x86_64", "libposixsignal.so"),
         ("Linux", "aarch64"): ("linux-aarch64", "libposixsignal.so"),
         ("Linux", "arm64"): ("linux-aarch64", "libposixsignal.so")}
    if h not in m: raise unittest.SkipTest(f"unsupported host {h}")
    return m[h]
SYMBOLS = ("posi_abi_version", "posi_install_with_nocldstop", "posi_restore",
           "posi_describe", "posi_mask_snapshot", "posi_lost_eagain", "posi_lost_error")
def write_fake_nm(path: Path) -> None:
    # Test-only nm: fixture libraries are bytes, not real objects, so the
    # production symbol gate must see the required exports via PATH.
    pre = "_" if platform.system() == "Darwin" else ""
    body = "".join(f'printf "0000000000000000 T {pre}{s}\\n"\n' for s in SYMBOLS)
    path.write_text("#!/bin/sh\n" + body); path.chmod(0o755)
def tree_snapshot(d: Path) -> dict[str, str]:
    return {str(p.relative_to(d)): sha256(p) for p in sorted(d.rglob("*")) if p.is_file()}
class Fixture:
    def __init__(self, tc: unittest.TestCase) -> None:
        self.tmp = Path(tempfile.mkdtemp(prefix="prod-assets45-"))
        tc.addCleanup(lambda: __import__("shutil").rmtree(self.tmp, ignore_errors=True))
        self.build_root = self.tmp / "build"
        self.build_root.mkdir(parents=True)
        self.rts = self.tmp / "rts-src"
        (self.rts / "ghcjvm" / "rts").mkdir(parents=True)
        (self.rts / "ghcjvm" / "rts" / "JarMain.class").write_bytes(b"jar-main-fixture")
        (self.rts / "ghcjvm" / "rts" / "Code.class").write_bytes(b"code-fixture")
        self.bcprov = self.tmp / "bcprov-fixture.jar"
        self.bcprov.write_bytes(b"bcprov-fixture-bytes")
        self.bcprov_sha = sha256(self.bcprov)
        key, fname = native_key_file()
        self.native = self.tmp / "native-src" / key / fname
        self.native.parent.mkdir(parents=True)
        self.native.write_bytes(b"native-fixture-bytes")
        self.pinned = self.tmp / "ghc-pinned-src"
        for rel in ("LICENSE", "libraries/base/LICENSE", "libraries/ghc-internal/LICENSE",
                    "libraries/ghc-prim/LICENSE", "libraries/ghc-bignum/LICENSE"):
            p = self.pinned / rel
            p.parent.mkdir(parents=True, exist_ok=True)
            p.write_text(f"fixture license {rel}\n")
        self.bin = self.tmp / "fakebin-nm"; self.bin.mkdir()
        write_fake_nm(self.bin / "nm")

    def run(self, extra=(), env=None) -> subprocess.CompletedProcess:
        args = ["bash", str(SCRIPT), "--build-root", str(self.build_root),
                "--bcprov-jar", str(self.bcprov), "--bcprov-sha256", self.bcprov_sha,
                "--native-asset", str(self.native), "--ghc-pinned-src", str(self.pinned),
                *extra]
        merged = {**os.environ, **(env or {})}
        merged["PATH"] = f"{self.bin}:{merged.get('PATH', os.environ['PATH'])}"
        return subprocess.run(args, capture_output=True, text=True,
                              env=merged, timeout=60)

    @property
    def stage(self) -> Path:
        return self.build_root / "production-stage"


class TestProductionAssets45Triad(unittest.TestCase):
    def test_regression_build_root_line_boundaries(self) -> None:
        fx = Fixture(self)
        fx.build_root = fx.tmp / "normal path"
        self.assertEqual(fx.run(extra=("--rts-classes", str(fx.rts))).returncode, 0)
        for separator in ("\n", "\r"):
            fx.build_root = fx.tmp / ("bad" + separator + "root")
            res = fx.run(extra=("--rts-classes", str(fx.rts)))
            self.assertNotEqual(res.returncode, 0)
            self.assertIn("contains a newline", res.stderr)
            self.assertFalse(fx.build_root.exists())

    def test_positive_stage_and_env(self) -> None:
        fx = Fixture(self)
        r = fx.run(extra=("--rts-classes", str(fx.rts)))
        self.assertEqual(r.returncode, 0, r.stderr)
        lines = r.stdout.strip().splitlines()
        self.assertEqual(len(lines), 4, r.stdout)
        env = dict(line.removeprefix("export ").split("=", 1) for line in lines)
        for name in ("GHC_JVM_RTS_CLASSES", "GHC_JVM_BCPROV_JAR",
                     "GHC_JVM_NATIVE_DIR", "GHC_JVM_LICENSES_DIR"):
            self.assertIn(name, env)
            self.assertTrue(env[name].strip("'").startswith(str(fx.build_root)), env[name])
        rts = Path(env["GHC_JVM_RTS_CLASSES"].strip("'"))
        self.assertTrue((rts / "ghcjvm/rts/JarMain.class").is_file())
        self.assertEqual(sha256(Path(env["GHC_JVM_BCPROV_JAR"].strip("'"))), sha256(fx.bcprov))
        ndir = Path(env["GHC_JVM_NATIVE_DIR"].strip("'"))
        meta = (ndir / "native.json").read_text()
        self.assertIn(f'"sha256":"{sha256(fx.native)}"', meta)
        self.assertIn('"role":"signal"', meta)
        lic = Path(env["GHC_JVM_LICENSES_DIR"].strip("'"))
        for rel in ("ghcjvm/LICENSE", "bcprov-jdk18on-1.83/LICENSE.txt", "ghc-9.14/LICENSE",
                    "ghc-9.14/libraries/base/LICENSE", "ghc-9.14/libraries/ghc-internal/LICENSE",
                    "ghc-9.14/libraries/ghc-prim/LICENSE", "ghc-9.14/libraries/ghc-bignum/LICENSE",
                    "README.md"):
            self.assertTrue((lic / rel).stat().st_size > 0, rel)
        self.assertIn(f"bcprov_sha256={sha256(fx.bcprov)}",
                      (fx.stage / "production-assets.txt").read_text())
        self.assertFalse((fx.build_root / "demo-stage").exists())

    def test_positive_cold_rts_without_python(self) -> None:
        fx = Fixture(self)
        fx.bcprov = Path(os.environ.get("G37_BCPROV_JAR", ROOT / ".build/deps/bcprov-jdk18on-1.83.jar"))
        fx.bcprov_sha = sha256(fx.bcprov)
        marker = fx.tmp / "forbidden"
        for cmd in ("make", "python", "python3"):
            tool = fx.bin / cmd
            tool.write_text(f'#!/bin/sh\ntouch "{marker}"\nexit 41\n')
            tool.chmod(0o755)
        log = fx.tmp / "javac-argv.log"
        javac = fx.bin / "javac"
        javac.write_text(
            '#!/bin/sh\nset -eu\nprintf "%s\\n" "$@" >> "$LOG"\n'
            'while [ "$1" != -d ]; do shift; done\n'
            'mkdir -p "$2/ghcjvm/rts"\n'
            'printf built-jar-main > "$2/ghcjvm/rts/JarMain.class"\n'
            'printf built-code > "$2/ghcjvm/rts/Code.class"\n')
        javac.chmod(0o755)
        r = fx.run(env={"JAVA_HOME": "", "LOG": str(log)})
        self.assertEqual(r.returncode, 0, r.stderr)
        argv = log.read_text()
        self.assertIn("/jvm/rts/src/ghcjvm/rts/JarMain.java", argv)
        self.assertNotIn("/jvm/compiler/", argv)
        self.assertFalse(marker.exists())
        staged = fx.stage / "rts-classes/ghcjvm/rts/JarMain.class"
        self.assertEqual(staged.read_bytes(), b"built-jar-main")

    def test_negative_bcprov_hash_and_unknown_flag_preserve_stage(self) -> None:
        fx = Fixture(self)
        self.assertEqual(fx.run(extra=("--rts-classes", str(fx.rts))).returncode, 0)
        before = tree_snapshot(fx.stage)
        fx.bcprov.write_bytes(b"tampered")
        r = fx.run(extra=("--rts-classes", str(fx.rts)))
        self.assertNotEqual(r.returncode, 0)
        self.assertNotIn("export GHC_JVM_", r.stdout)
        self.assertEqual(tree_snapshot(fx.stage), before)
        r = fx.run(extra=("--rts-classes", str(fx.rts), "--bogus-flag"))
        self.assertNotEqual(r.returncode, 0)
        self.assertEqual(tree_snapshot(fx.stage), before)

    def test_negative_missing_jarmain_and_license_preserve_stage(self) -> None:
        fx = Fixture(self)
        self.assertEqual(fx.run(extra=("--rts-classes", str(fx.rts))).returncode, 0)
        before = tree_snapshot(fx.stage)
        (fx.rts / "ghcjvm/rts/JarMain.class").unlink()
        r = fx.run(extra=("--rts-classes", str(fx.rts)))
        self.assertNotEqual(r.returncode, 0, r.stdout)
        self.assertEqual(tree_snapshot(fx.stage), before)
        (fx.rts / "ghcjvm/rts/JarMain.class").write_bytes(b"jar-main-fixture")
        (fx.pinned / "libraries/base/LICENSE").unlink()
        r = fx.run(extra=("--rts-classes", str(fx.rts)))
        self.assertNotEqual(r.returncode, 0, r.stdout)
        self.assertEqual(tree_snapshot(fx.stage), before)


if __name__ == "__main__":
    unittest.main()
