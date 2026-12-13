#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 install246 triad: detached '<jar>.producer-sha256' sidecar.
Regression: direct production_boot_jar.sh runs published only the jar.
Positive (+): direct run publishes jar + regular sidecar with exactly
ghc-jvm-link=3 / exe_sha256 / jar_sha256 (LF); install_unified.sh
validates a supplied sidecar and carries it byte-identical beside the
installed boot.jar; explicit --no-producer-sha256 (Makefile CAND route
only) emits none. Negative (-): stale/symlink sidecar, exe changed
mid-build, tampered/CR/extra-line/wrong-hash sidecars, and installed
sidecar collision fail closed with no clobber; a legacy supplied boot
jar without a sidecar installs with no proof fabricated."""
from __future__ import annotations
import hashlib, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
PROD, INSTALL = ROOT / "scripts/production_boot_jar.sh", ROOT / "scripts/install_unified.sh"
PINNED = (ROOT / "scripts/production_boot_modules.txt").read_text().splitlines()
PANIC = "GHC.Internal.Prim.Panic.jstg.json"
PANIC_OK = '{"version":"2.3-draft","module":{"name":"GHC.Internal.Prim.Panic"}}\n'
DOC, PIN = '{"version":"2.3-draft"}\n', "82cf3a2af766c3bc874f6d36b9f20a8b99a8f09762dc776e8a227a45d8daaafb"
FAKE_OK = "#!" + sys.executable + "\n" + r"""
from pathlib import Path
import sys, zipfile
out = Path(sys.argv[sys.argv.index("-o") + 1])
with zipfile.ZipFile(out, "w") as jar:
    for arg in sys.argv[1:]:
        if arg.endswith(".jstg.json"):
            owner = Path(arg).name.removesuffix(".jstg.json").replace(".", "/")
            for s in (".class", ".link.json"): jar.writestr("hs/ghc-internal/" + owner + s, b"fixture")
"""
FAKE_MUTATE = FAKE_OK + "\nPath(__file__).open('ab').write(b'# mutated\\n')\n"
def sha_b(b: bytes) -> str: return hashlib.sha256(b).hexdigest()
def side_b(exe_b: bytes, jar_b: bytes) -> bytes:
    return f"ghc-jvm-link=3\nexe_sha256={sha_b(exe_b)}\njar_sha256={sha_b(jar_b)}\n".encode()
def wf(p: Path, data, mode=None):
    p.parent.mkdir(parents=True, exist_ok=True); p.write_bytes(data if isinstance(data, bytes) else data.encode())
    if mode: p.chmod(mode)
class Prod246(unittest.TestCase):
    def setUp(self):
        self.assertEqual(len(PINNED), 207)
        tmp = tempfile.TemporaryDirectory(prefix="install246-"); self.addCleanup(tmp.cleanup); self.dir = Path(tmp.name)
        self.docs = self.dir / "docs"; self.docs.mkdir()
        for m in PINNED: (self.docs / f"{m}.jstg.json").write_text(DOC)
        self.panic = self.dir / PANIC; self.panic.write_text(PANIC_OK)
        self.exe, self.out = self.dir / "fake-ghc", self.dir / "boot.jar"
        self.side = Path(str(self.out) + ".producer-sha256")
    def run_prod(self, args=(), fake=FAKE_OK):
        self.exe.write_text(fake); self.exe.chmod(0o755)
        env = dict(os.environ, GHC_JVM_EXE_GHC=str(self.exe), GHC_JVM_BOOT_DOCS_DIR=str(self.docs),
                   GHC_JVM_PANIC_DOC=str(self.panic), PRODUCTION_BOOT_TIMEOUT="60")
        env.pop("GHC_JVM_SANDBOX_PROFILE", None)
        return subprocess.run(["bash", str(PROD), "--out", str(self.out), *args], cwd=self.dir, env=env,
                              capture_output=True, text=True, timeout=60)
    def test_positive_direct_sidecar_exact(self):
        r = self.run_prod(); self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        self.assertTrue(self.side.is_file() and not self.side.is_symlink())
        self.assertEqual(self.side.read_bytes(), side_b(self.exe.read_bytes(), self.out.read_bytes()))
        self.assertIn("production-boot: ", r.stdout)
    def test_positive_optout_no_sidecar(self):
        r = self.run_prod(("--no-producer-sha256",)); self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        self.assertTrue(self.out.is_file()); self.assertFalse(self.side.exists())
    def test_regression_optout_cannot_attach_stale_proof(self):
        for kind in ("old", "dangling"):
            with self.subTest(kind=kind):
                if kind == "old":
                    self.side.write_bytes(b"previous producer")
                else:
                    self.side.symlink_to(self.dir / "missing")
                result = self.run_prod(("--no-producer-sha256",))
                self.assertNotEqual(result.returncode, 0)
                self.assertIn("producer sidecar", result.stderr)
                self.assertFalse(self.out.exists())
                if kind == "old":
                    self.assertEqual(self.side.read_bytes(), b"previous producer")
                else:
                    self.assertTrue(self.side.is_symlink())
                self.side.unlink()
    def test_negative_stale_and_symlink_sidecar_refused(self):
        self.side.write_text("stale\n"); r = self.run_prod()
        self.assertNotEqual(r.returncode, 0); self.assertEqual(self.side.read_text(), "stale\n"); self.assertFalse(self.out.exists())
        victim = self.dir / "victim"; victim.write_text("keep\n"); self.side.unlink(); self.side.symlink_to(victim)
        r = self.run_prod(); self.assertNotEqual(r.returncode, 0); self.assertEqual(victim.read_text(), "keep\n"); self.assertFalse(self.out.exists())
    def test_negative_exe_changed_midbuild(self):
        r = self.run_prod(fake=FAKE_MUTATE); self.assertNotEqual(r.returncode, 0, r.stdout + r.stderr)
        self.assertIn("changed during", r.stderr); self.assertFalse(self.out.exists()); self.assertFalse(self.side.exists())
    def test_make_cand_route_explicit_optout_wiring(self):
        seg = (ROOT / "Makefile").read_text().split("prepare-boot-archive-data:", 1)[1].split("\n\n")[0]
        self.assertIn("PRODUCTION_BOOT_NO_PRODUCER_SIDECAR=1", seg)
        boot = (ROOT / "mk/goal0037-boot.mk").read_text()
        self.assertIn("--no-producer-sha256", boot); self.assertIn('case "$$PRODUCTION_BOOT_NO_PRODUCER_SIDECAR"', boot)
class Install246(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="install246i-"); self.addCleanup(tmp.cleanup); self.dir = Path(tmp.name)
        self.exe, self.exe_b = self.dir / "exe", b"fake-exe\n"; wf(self.exe, self.exe_b, 0o755)
        wf(self.dir / "libdir/settings", "x\n"); wf(self.dir / "libdir/package.conf.d/pkg.conf", "x\n")
        wf(self.dir / "rts/ghcjvm/rts/JarMain.class", "x\n"); wf(self.dir / "native/native.json", "{}\n")
        wf(self.dir / "licenses/LICENSE", "x\n"); wf(self.dir / "bcprov.jar", b"fake-bcprov\n")
        self.assets = (self.dir / "rts", self.dir / "bcprov.jar", self.dir / "native", self.dir / "licenses")
        real = shutil.which("shasum") or shutil.which("sha256sum"); self.assertTrue(real, "need shasum/sha256sum")
        if shutil.which("shasum"): delegate = f'exec "{real}" "$@"'
        else: delegate = "while [ $# -gt 0 ]; do case $1 in -a) shift 2;; *) break;; esac; done\n" f'exec "{real}" "$@"'
        wf(self.dir / "bin/shasum", "#!/bin/sh\nfor a in \"$@\"; do case \"$a\" in "
           f"*bcprov*) echo \"{PIN}  $a\"; exit 0;; esac; done\n{delegate}\n", 0o755)
        self.boot, self.boot_b = self.dir / "boot/boot.jar", b"fake-boot-jar\n"; wf(self.boot, self.boot_b)
        self.side = Path(str(self.boot) + ".producer-sha256")
    def run_install(self, prefix: Path):
        rts, bc, nat, lic = self.assets
        env = dict(os.environ, PREFIX=str(prefix), EXE_GHC=str(self.exe), GHC_LIBDIR=str(self.dir / "libdir"),
                   GHC_JVM_PRODUCTION_BOOT_JAR=str(self.boot), GHC_JVM_RTS_CLASSES=str(rts),
                   GHC_JVM_BCPROV_JAR=str(bc), GHC_JVM_NATIVE_DIR=str(nat), GHC_JVM_LICENSES_DIR=str(lic),
                   PATH=str(self.dir / "bin") + os.pathsep + os.environ["PATH"])
        for k in ("GHC_JVM_GHC_LIBDIR", "GHC_JVM_EXE_GHC", "BUILD_ROOT"): env.pop(k, None)
        return subprocess.run(["bash", str(INSTALL)], cwd=self.dir, env=env, capture_output=True, text=True, timeout=60)
    @staticmethod
    def iside(prefix: Path) -> Path: return prefix / "libexec/ghc-jvm/boot.jar.producer-sha256"
    def test_positive_valid_sidecar_carried_unchanged(self):
        want = side_b(self.exe_b, self.boot_b); self.side.write_bytes(want); prefix = self.dir / "p1"
        r = self.run_install(prefix); self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        got = self.iside(prefix); self.assertTrue(got.is_file() and not got.is_symlink())
        self.assertEqual(got.read_bytes(), want)
        self.assertEqual((prefix / "libexec/ghc-jvm/boot.jar").read_bytes(), self.boot_b)
    def test_legacy_no_sidecar_not_fabricated(self):
        prefix = self.dir / "p2"; r = self.run_install(prefix); self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        self.assertTrue((prefix / "libexec/ghc-jvm/boot.jar").is_file()); self.assertFalse(self.iside(prefix).exists())
    def test_negative_tampered_sidecars_refuse_no_prefix(self):
        good = side_b(self.exe_b, self.boot_b)
        cases = [good.replace(sha_b(self.boot_b).encode(), b"0" * 64), good + b"extra=1\n",
                 good.replace(b"\n", b"\r\n"), good.rstrip(b"\n")]
        for i, data in enumerate(cases):
            self.side.write_bytes(data); prefix = self.dir / f"bad{i}"; r = self.run_install(prefix)
            self.assertNotEqual(r.returncode, 0, i); self.assertFalse(prefix.exists(), i)
        victim = self.dir / "vside"; victim.write_bytes(good); self.side.unlink(); self.side.symlink_to(victim)
        prefix = self.dir / "badlink"; r = self.run_install(prefix)
        self.assertNotEqual(r.returncode, 0); self.assertFalse(prefix.exists())
    def test_negative_existing_sidecar_collision_retained(self):
        self.side.write_bytes(side_b(self.exe_b, self.boot_b)); prefix = self.dir / "pcoll"; dest = self.iside(prefix)
        wf(dest, "sentinel\n"); r = self.run_install(prefix)
        self.assertNotEqual(r.returncode, 0, r.stdout + r.stderr)
        self.assertEqual(dest.read_text(), "sentinel\n"); self.assertFalse((prefix / "bin/ghc").exists())
if __name__ == "__main__": unittest.main()
