#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 nativeabi81 triad for the libposixsignal symbol gate in
scripts/prepare_production_assets.sh. Regression: a stale, hash-valid
libposixsignal missing posi_install_with_nocldstop passed staging and
seven applications failed at PosixSignalOps binding. (+) a supplied
library exporting every PosixSignalOps symbol stages hash-verified.
(-): supplied or rebuilt libraries missing any required symbol, and
nm failure, fail closed with no exports and the prior stage preserved.
Regression (transient false negative): under pipefail, feeding the
symbol list via `printf | grep -qx` made grep's early exit SIGPIPE the
producer (141), reported as a missing symbol on a valid library.
FAKE_NM_FILLER=N appends N extra posi_* exports after the required
symbols: the early grep match then reliably raced the large producer,
failing valid staging before the fix and passing after it.
Fixture libraries are bytes; a test-only fake nm on PATH reports the
exported names (FAKE_NM_MISSING omits one, FAKE_NM_FAIL=1 exits 1)."""
from __future__ import annotations

import hashlib, os, platform, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts" / "prepare_production_assets.sh"
SYMBOLS = ("posi_abi_version", "posi_install_with_nocldstop", "posi_restore",
           "posi_describe", "posi_mask_snapshot", "posi_lost_eagain", "posi_lost_error")
PAYLOAD = b"builder-native-bytes"
def sha256(p: Path) -> str:
    return hashlib.sha256(p.read_bytes()).hexdigest()
def native_key_file() -> tuple[str, str]:
    h = (platform.system(), platform.machine())
    m = {("Darwin", "arm64"): ("darwin64", "libposixsignal.dylib"),
         ("Darwin", "aarch64"): ("darwin64", "libposixsignal.dylib"),
         ("Darwin", "x86_64"): ("darwin64", "libposixsignal.dylib"),
         ("Darwin", "amd64"): ("darwin64", "libposixsignal.dylib"),
         ("Linux", "x86_64"): ("linux-x86_64", "libposixsignal.so"),
         ("Linux", "amd64"): ("linux-x86_64", "libposixsignal.so"),
         ("Linux", "aarch64"): ("linux-aarch64", "libposixsignal.so"),
         ("Linux", "arm64"): ("linux-aarch64", "libposixsignal.so")}
    if h not in m: raise unittest.SkipTest(f"unsupported host {h}")
    return m[h]
def write_fake_nm(path: Path) -> None:
    pre = "_" if platform.system() == "Darwin" else ""
    syms = " ".join(SYMBOLS)
    path.write_text(
        "#!/bin/sh\n"
        "if [ -n \"${FAKE_NM_FAIL:-}\" ]; then echo fake-nm-boom >&2; exit 1; fi\n"
        f"for s in {syms}; do\n"
        "  [ \"$s\" = \"${FAKE_NM_MISSING:-}\" ] && continue\n"
        f"  printf '0000000000000000 T {pre}%s\\n' \"$s\"\n"
        "done\n"
        "n=0\n"
        "while [ \"$n\" -lt \"${FAKE_NM_FILLER:-0}\" ]; do\n"
        f"  printf '0000000000000000 T {pre}posi_filler_%s\\n' \"$n\"\n"
        "  n=$((n+1))\n"
        "done\n")
    path.chmod(0o755)
def write_builder(path: Path, key: str, fname: str) -> None:
    path.write_text(
        "#!/bin/sh\nset -eu\nOUT=\"\"\n"
        "while [ $# -gt 0 ]; do case \"$1\" in --out) OUT=\"$2\"; shift 2 ;; *) exit 2 ;; esac; done\n"
        f"DEST=\"$OUT/native/{key}/{fname}\"\n"
        "mkdir -p \"$(dirname \"$DEST\")\"\n"
        f"printf %s '{PAYLOAD.decode()}' > \"$DEST\"\n"
        "if command -v shasum >/dev/null 2>&1; then SHA=$(shasum -a 256 \"$DEST\" | cut -d' ' -f1); "
        "else SHA=$(sha256sum \"$DEST\" | cut -d' ' -f1); fi\n"
        "echo \"ASSET path=$DEST sha256=$SHA\"\n")
def tree_snapshot(d: Path) -> dict[str, str]:
    return {str(p.relative_to(d)): sha256(p) for p in sorted(d.rglob("*")) if p.is_file()}
class Fixture:
    def __init__(self, tc: unittest.TestCase) -> None:
        self.tmp = Path(tempfile.mkdtemp(prefix="prod-nativeabi81-"))
        tc.addCleanup(lambda: shutil.rmtree(self.tmp, ignore_errors=True))
        self.build_root = self.tmp / "build"; self.build_root.mkdir(parents=True)
        self.rts = self.tmp / "rts-src"; (self.rts / "ghcjvm" / "rts").mkdir(parents=True)
        (self.rts / "ghcjvm" / "rts" / "JarMain.class").write_bytes(b"jar-main-fixture")
        self.bcprov = self.tmp / "bcprov-fixture.jar"
        self.bcprov.write_bytes(b"bcprov-fixture-bytes"); self.bcprov_sha = sha256(self.bcprov)
        self.key, self.fname = native_key_file()
        self.native = self.tmp / "native-src" / self.key / self.fname
        self.native.parent.mkdir(parents=True); self.native.write_bytes(b"native-fixture-bytes")
        self.pinned = self.tmp / "ghc-pinned-src"
        for rel in ("LICENSE", "libraries/base/LICENSE", "libraries/ghc-internal/LICENSE",
                    "libraries/ghc-prim/LICENSE", "libraries/ghc-bignum/LICENSE"):
            p = self.pinned / rel; p.parent.mkdir(parents=True, exist_ok=True)
            p.write_text(f"fixture license {rel}\n")
        self.bin = self.tmp / "fakebin-nm"; self.bin.mkdir(); write_fake_nm(self.bin / "nm")
        self.builder_path = self.tmp / "builder.sh"; write_builder(self.builder_path, self.key, self.fname)
    def run(self, extra=(), env=None, native_flag=True) -> subprocess.CompletedProcess:
        args = ["bash", str(SCRIPT), "--build-root", str(self.build_root),
                "--bcprov-jar", str(self.bcprov), "--bcprov-sha256", self.bcprov_sha,
                "--ghc-pinned-src", str(self.pinned)]
        if native_flag: args += ["--native-asset", str(self.native)]
        merged = {**os.environ, **(env or {})}
        merged["PATH"] = f"{self.bin}:{merged.get('PATH', os.environ['PATH'])}"
        return subprocess.run([*args, *extra], capture_output=True, text=True,
                              env=merged, timeout=60)
    @property
    def stage(self) -> Path:
        return self.build_root / "production-stage"
    def leftovers(self) -> list:
        return list(self.build_root.glob(".production-stage-*"))


class TestProductionNativeAbi81Triad(unittest.TestCase):
    def test_regression_supplied_stale_missing_nocldstop(self) -> None:
        fx = Fixture(self)
        self.assertEqual(fx.run(extra=("--rts-classes", str(fx.rts))).returncode, 0)
        before = tree_snapshot(fx.stage)
        r = fx.run(extra=("--rts-classes", str(fx.rts)),
                   env={"FAKE_NM_MISSING": "posi_install_with_nocldstop"})
        self.assertNotEqual(r.returncode, 0)
        self.assertIn("missing required exported symbol posi_install_with_nocldstop", r.stderr)
        self.assertNotIn("export GHC_JVM_", r.stdout)
        self.assertEqual(tree_snapshot(fx.stage), before); self.assertEqual(fx.leftovers(), [])

    def test_positive_supplied_all_symbols_stage(self) -> None:
        fx = Fixture(self)
        r = fx.run(extra=("--rts-classes", str(fx.rts)))
        self.assertEqual(r.returncode, 0, r.stderr)
        staged = fx.stage / "nativedir" / "native" / fx.key / fx.fname
        self.assertEqual(staged.read_bytes(), b"native-fixture-bytes")
        self.assertIn(f'"sha256":"{sha256(fx.native)}"', (fx.stage / "nativedir/native.json").read_text())
        self.assertIn("GHC_JVM_NATIVE_DIR=", r.stdout); self.assertEqual(fx.leftovers(), [])

    def test_negative_rebuilt_missing_symbol_preserves_stage(self) -> None:
        fx = Fixture(self)
        self.assertEqual(fx.run(extra=("--rts-classes", str(fx.rts))).returncode, 0)
        before = tree_snapshot(fx.stage)
        r = fx.run(extra=("--rts-classes", str(fx.rts), "--native-builder", str(fx.builder_path)),
                   env={"FAKE_NM_MISSING": "posi_mask_snapshot"}, native_flag=False)
        self.assertNotEqual(r.returncode, 0)
        self.assertIn("missing required exported symbol posi_mask_snapshot", r.stderr)
        self.assertNotIn("export GHC_JVM_", r.stdout)
        self.assertEqual(tree_snapshot(fx.stage), before); self.assertEqual(fx.leftovers(), [])

    def test_regression_many_exports_early_match_stages(self) -> None:
        fx = Fixture(self)
        for _ in range(5):
            r = fx.run(extra=("--rts-classes", str(fx.rts)),
                       env={"FAKE_NM_FILLER": "20000"})
            self.assertEqual(r.returncode, 0, r.stderr)
            self.assertIn("GHC_JVM_NATIVE_DIR=", r.stdout)

    def test_negative_many_exports_missing_symbol_fails_closed(self) -> None:
        fx = Fixture(self)
        self.assertEqual(fx.run(extra=("--rts-classes", str(fx.rts))).returncode, 0)
        before = tree_snapshot(fx.stage)
        r = fx.run(extra=("--rts-classes", str(fx.rts)),
                   env={"FAKE_NM_FILLER": "20000",
                        "FAKE_NM_MISSING": "posi_install_with_nocldstop"})
        self.assertNotEqual(r.returncode, 0)
        self.assertIn("missing required exported symbol posi_install_with_nocldstop", r.stderr)
        self.assertNotIn("export GHC_JVM_", r.stdout)
        self.assertEqual(tree_snapshot(fx.stage), before); self.assertEqual(fx.leftovers(), [])

    def test_negative_nm_failure_fails_closed(self) -> None:
        fx = Fixture(self)
        r = fx.run(extra=("--rts-classes", str(fx.rts)), env={"FAKE_NM_FAIL": "1"})
        self.assertNotEqual(r.returncode, 0)
        self.assertIn("nm -", r.stderr); self.assertNotIn("export GHC_JVM_", r.stdout)
        self.assertFalse(fx.stage.exists()); self.assertEqual(fx.leftovers(), [])


if __name__ == "__main__":
    unittest.main()
