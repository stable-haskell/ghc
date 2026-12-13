#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 assetlint46 triad for scripts/prepare_production_assets.sh.
Fixture-only (fake trees + fake builder mirroring the real `--out DIR` /
`ASSET path=... sha256=...` CLI). Regression: ASSET paths truncated at the
first space; empty option values fell back to defaults/build legs.
(+): spaced-root builder leg, pinned env, quote-safe sourced exports.
(-): empty values / bad builder output / newline env fail closed, prior
stage preserved, no staging leftovers, no exports printed."""
from __future__ import annotations

import hashlib, os, platform, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts" / "prepare_production_assets.sh"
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
def write_builder(path: Path, mode: str, key: str, fname: str) -> None:
    path.write_text(
        "#!/bin/sh\nset -eu\nOUT=\"\"\n"
        "while [ $# -gt 0 ]; do case \"$1\" in --out) OUT=\"$2\"; shift 2 ;; *) exit 2 ;; esac; done\n"
        "[ -n \"$OUT\" ] || exit 2\n"
        f"if [ \"{mode}\" = fail ]; then echo builder-boom >&2; exit 3; fi\n"
        f"DEST=\"$OUT/native/{key}/{fname}\"\n"
        "mkdir -p \"$(dirname \"$DEST\")\"\n"
        f"printf %s '{PAYLOAD.decode()}' > \"$DEST\"\n"
        "if command -v shasum >/dev/null 2>&1; then SHA=$(shasum -a 256 \"$DEST\" | cut -d' ' -f1); "
        "else SHA=$(sha256sum \"$DEST\" | cut -d' ' -f1); fi\n"
        f"if [ \"{mode}\" = badsha ]; then echo \"ASSET path=$DEST sha256=xyz\"; "
        f"elif [ \"{mode}\" = nosha ]; then echo \"ASSET path=$DEST\"; "
        "else echo \"ASSET path=$DEST sha256=$SHA\"; fi\n")
class Fixture:
    def __init__(self, tc: unittest.TestCase) -> None:
        self.tmp = Path(tempfile.mkdtemp(prefix="prod-assetlint46-"))
        tc.addCleanup(lambda: shutil.rmtree(self.tmp, ignore_errors=True))
        self.build_root = self.tmp / "build"
        self.build_root.mkdir(parents=True)
        self.rts = self.tmp / "rts-src"
        (self.rts / "ghcjvm" / "rts").mkdir(parents=True)
        (self.rts / "ghcjvm" / "rts" / "JarMain.class").write_bytes(b"jar-main-fixture")
        self.bcprov = self.tmp / "bcprov-fixture.jar"
        self.bcprov.write_bytes(b"bcprov-fixture-bytes"); self.bcprov_sha = sha256(self.bcprov)
        self.key, self.fname = native_key_file()
        self.native = self.tmp / "native-src" / self.key / self.fname
        self.native.parent.mkdir(parents=True); self.native.write_bytes(b"native-fixture-bytes")
        self.pinned = self.tmp / "ghc-pinned-src"
        for rel in ("LICENSE", "libraries/base/LICENSE", "libraries/ghc-internal/LICENSE",
                    "libraries/ghc-prim/LICENSE", "libraries/ghc-bignum/LICENSE"):
            p = self.pinned / rel
            p.parent.mkdir(parents=True, exist_ok=True)
            p.write_text(f"fixture license {rel}\n")
        self.bin = self.tmp / "fakebin-nm"; self.bin.mkdir()
        write_fake_nm(self.bin / "nm")
    def builder(self, mode: str = "good") -> Path:
        b = self.tmp / f"builder-{mode}.sh"; write_builder(b, mode, self.key, self.fname); return b
    def run(self, extra=(), env=None, pinned_flag=True, native_flag=True) -> subprocess.CompletedProcess:
        args = ["bash", str(SCRIPT), "--build-root", str(self.build_root),
                "--bcprov-jar", str(self.bcprov), "--bcprov-sha256", self.bcprov_sha]
        if native_flag: args += ["--native-asset", str(self.native)]
        if pinned_flag: args += ["--ghc-pinned-src", str(self.pinned)]
        merged = {**os.environ, **(env or {})}
        merged["PATH"] = f"{self.bin}:{merged.get('PATH', os.environ['PATH'])}"
        return subprocess.run([*args, *extra], capture_output=True, text=True,
                              env=merged, timeout=60)
    @property
    def stage(self) -> Path:
        return self.build_root / "production-stage"
    def leftovers(self) -> list:
        return list(self.build_root.glob(".production-stage-*"))


class TestProductionAssetlint46Triad(unittest.TestCase):
    def test_regression_builder_leg_path_with_spaces(self) -> None:
        fx = Fixture(self)
        fx.build_root = fx.tmp / "normal path build"; fx.build_root.mkdir(parents=True)
        r = fx.run(extra=("--rts-classes", str(fx.rts), "--native-builder", str(fx.builder())),
                   native_flag=False)
        self.assertEqual(r.returncode, 0, r.stderr)
        staged = fx.stage / "nativedir" / "native" / fx.key / fx.fname
        self.assertEqual(staged.read_bytes(), PAYLOAD)
        self.assertIn(f'"sha256":"{sha256(staged)}"', (fx.stage / "nativedir/native.json").read_text()); self.assertEqual(fx.leftovers(), [])

    def test_positive_builder_and_pinned_env(self) -> None:
        fx = Fixture(self)
        r = fx.run(extra=("--rts-classes", str(fx.rts), "--native-builder", str(fx.builder())),
                   env={"GHC_PINNED_SRC": str(fx.pinned)}, pinned_flag=False, native_flag=False)
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertEqual((fx.stage / "nativedir/native" / fx.key / fx.fname).read_bytes(), PAYLOAD)
        self.assertIn("GHC_JVM_RTS_CLASSES=", r.stdout)

    def test_positive_quote_safe_exports_when_sourced(self) -> None:
        fx = Fixture(self)
        fx.build_root = fx.tmp / "o'brien $(touch pwned) `touch pwned2` build"; fx.build_root.mkdir(parents=True)
        r = fx.run(extra=("--rts-classes", str(fx.rts)))
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertEqual(len(r.stdout.strip().splitlines()), 4, r.stdout)
        out = fx.tmp / "exports.sh"; out.write_text(r.stdout)
        src = subprocess.run(
            ["bash", "-c", '. "$1"; printf "%s\n%s\n" "$GHC_JVM_RTS_CLASSES" "$GHC_JVM_NATIVE_DIR"', "_", str(out)],
            cwd=fx.tmp, capture_output=True, text=True, timeout=60)
        self.assertEqual(src.returncode, 0, src.stderr)
        self.assertEqual(src.stdout.splitlines(),
                         [str(fx.stage / "rts-classes"), str(fx.stage / "nativedir")])
        self.assertFalse((fx.tmp / "pwned").exists()); self.assertFalse((fx.tmp / "pwned2").exists())

    def test_regression_empty_option_values_fail_closed(self) -> None:
        fx = Fixture(self)
        self.assertEqual(fx.run(extra=("--rts-classes", str(fx.rts))).returncode, 0)
        before = tree_snapshot(fx.stage)
        for bad in (["--native-asset="], ["--ghc-pinned-src="], ["--rts-classes="],
                    ["--bcprov-jar="], ["--native-builder="], ["--build-root", ""]):
            r = fx.run(extra=("--rts-classes", str(fx.rts), *bad))
            self.assertNotEqual(r.returncode, 0, bad)
            self.assertNotIn("export GHC_JVM_", r.stdout)
            self.assertEqual(tree_snapshot(fx.stage), before, bad)
        self.assertEqual(fx.leftovers(), [])

    def test_negative_builder_failures_preserve_stage(self) -> None:
        fx = Fixture(self)
        self.assertEqual(fx.run(extra=("--rts-classes", str(fx.rts))).returncode, 0)
        before = tree_snapshot(fx.stage)
        for mode in ("fail", "badsha", "nosha"):
            r = fx.run(extra=("--rts-classes", str(fx.rts), "--native-builder", str(fx.builder(mode))),
                       native_flag=False)
            self.assertNotEqual(r.returncode, 0, mode)
            self.assertNotIn("export GHC_JVM_", r.stdout)
            self.assertEqual(tree_snapshot(fx.stage), before, mode)
            self.assertEqual(fx.leftovers(), [], mode)

    def test_negative_pinned_env_newline(self) -> None:
        fx = Fixture(self)
        r = fx.run(extra=("--rts-classes", str(fx.rts)),
                   env={"GHC_PINNED_SRC": "bad\npath"}, pinned_flag=False)
        self.assertNotEqual(r.returncode, 0); self.assertIn("contains a newline", r.stderr); self.assertFalse(fx.stage.exists())

if __name__ == "__main__":
    unittest.main()
