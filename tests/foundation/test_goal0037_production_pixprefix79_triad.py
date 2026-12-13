#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 production pixprefix79 triad: pixel.sh installed prefix.

Regression: an exe explicitly selected as absolute PREFIX/bin/ghc
(scripts/install_unified.sh layout) could not pass pixel.sh -- its
libdir/boot.jar/RTS/bcprov/native/licenses discovery only searched
stage-tree and staged production assets, never the exact prefix
assets the exe itself binds, so the lane fail-closed (or mixed in
stale staged copies) unless every asset was exported by hand.
Positive (+): a complete PREFIX/libexec/ghc-jvm set is discovered
as one coherent set (lib symlink followed) and wins over staged
legacy/production-stage assets; an explicitly exported asset env
still overrides only its own asset.
Negative (-): a present-but-incomplete prefix root fails closed in
preflight instead of falling back to staged assets; a bin/ghc with
no libexec/ghc-jvm root is not an installed prefix and keeps the
existing staged discovery unchanged.
Behavioural: drives real pixel.sh --dry-run in a hermetic git repo
with stub toolchain trees (mirrors the pixstage46 triad harness).
"""
from __future__ import annotations
import hashlib, os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; SCRIPTS = ROOT / "scripts"
def _w(p: Path, body: str, mode=0o644):
    p.parent.mkdir(parents=True, exist_ok=True); p.write_text(body); p.chmod(mode); return p
def _sha(b: bytes) -> str: return hashlib.sha256(b).hexdigest()
EXE_STUB = ("#!/bin/sh\ncase \"$1\" in --version) echo 'The Glorious Glasgow Haskell Compilation System, version 9.14.1';;"
            " --numeric-version) echo '9.14.1';; *) exit 99;; esac\n")
PKG_STUB = "#!/bin/sh\n[ \"$1\" = \"--version\" ] && echo \"GHC package manager version 9.14.1\"\nexit 0\n"
JAVA_STUB = ("#!/bin/sh\nfor a in \"$@\"; do [ \"$a\" = \"-version\" ] && "
             "{ echo 'openjdk version \"25.0.3\"' >&2; echo 'Temurin-25.0.3+9' >&2; exit 0; }; done\nexit 0\n")
class PixPrefix79Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="pixprefix79-")); cls.addClassCleanup(shutil.rmtree, str(cls.tmp), True)
        t = cls.tmp; cls.repo = t / "repo"; scripts = cls.repo / "scripts"; scripts.mkdir(parents=True)
        for name in ("pixel.sh", "_entrypoint_common.sh", "ghc_testsuite_compiler_adapter.py"):
            shutil.copy2(SCRIPTS / name, scripts / name)
        _w(scripts / "run_upstream_runtests.py", """import os, sys
args = sys.argv[1:]
assert args[-3:] == ['--only', 'arith001', '--dry-run'], args
assert os.environ['GHC_JVM_BACKEND_DRIVER'] == 'exe-ghc'
assert os.environ['GHC_JVM_TEST_COMPILER'] == os.environ['GHC_JVM_EXE'] == os.environ['GHC_JVM_EXE_GHC']
""")
        _w(cls.repo / "README", "harness\n"); _w(cls.repo / "native-hs/Main.hs", "module Main where\nmain = pure ()\n")
        for module in ("Driver", "Json", "Export", "GhcCompatAdapter"):
            _w(cls.repo / f"frontend/{'app' if module == 'Driver' else 'src'}/GhcJvm/Frontend/{module}.hs", f"module GhcJvm.Frontend.{module} where\n")
        _w(cls.repo / "jvm/rts/src/ghcjvm/rts/JarMain.java", "package ghcjvm.rts;\n")
        genv = dict(os.environ, GIT_CONFIG_NOSYSTEM="1", GIT_AUTHOR_NAME="t", GIT_AUTHOR_EMAIL="t@t",
                    GIT_COMMITTER_NAME="t", GIT_COMMITTER_EMAIL="t@t",
                    GIT_AUTHOR_DATE="2020-01-01T00:00:00Z", GIT_COMMITTER_DATE="2020-01-01T00:00:00Z")
        for c in (["git", "init", "-b", "master", "-q"], ["git", "add", "-A"], ["git", "-c", "user.name=t", "-c", "user.email=t@t", "commit", "-qm", "init"]):
            subprocess.run(c, cwd=str(cls.repo), env=genv, check=True, capture_output=True, timeout=120)
        cls.head = subprocess.run(["git", "rev-parse", "HEAD"], cwd=str(cls.repo), env=genv, capture_output=True, text=True, check=True).stdout.strip()
        cls.genv = genv
        cls.exe = _w(cls.repo / ".build/goal0037/stage1/ghc", EXE_STUB, 0o755)
        build = t / "build"; cls.build = build
        _w(build / "jvm/rts-classes/ghcjvm/rts/JarMain.class", "legacy-jar-main")
        cls.legacy_bcprov = _w(build / "deps/bcprov-jdk18on-1.83.jar", "legacy-bcprov")
        _w(build / "production-boot.jar", "boot-jar-bytes")
        _w(build / "demo-stage/nativedir/native.json", "{}\n"); _w(build / "demo-stage/licenses/LICENSE", "Apache-2.0\n")
        cls.stage = build / "production-stage"
        _w(cls.stage / "rts-classes/ghcjvm/rts/JarMain.class", "stage-jar-main")
        _w(cls.stage / "deps/bcprov-jdk18on-1.83.jar", "stage-bcprov")
        nsha = _sha(b"stage-native")
        _w(cls.stage / "nativedir/native.json", '{"assets":[{"path":"native/x","sha256":"%s"}]}\n' % nsha)
        _w(cls.stage / "nativedir/native/x", "stage-native")
        _w(cls.stage / "licenses/ghcjvm/LICENSE", "Apache-2.0\n")
        _w(cls.stage / "production-assets.txt", f"bcprov_sha256={_sha(b'stage-bcprov')}\nnative_sha256={nsha}\nrts_jarmain_sha256={_sha(b'stage-jar-main')}\n")
        cls.home = t / "home"; cls.pkg = _w(cls.home / ".nix-profile/bin/ghc-pkg", PKG_STUB, 0o755)
        cls.libdir = cls.home / ".nix-profile/lib/ghc-9.14.1"; _w(cls.libdir / "settings", "[]\n")
        cls.jdk = t / "jdk25"; _w(cls.jdk / "bin/java", JAVA_STUB, 0o755)
        src = t / "ghc-src"; _w(src / "testsuite/driver/runtests.py", "# stub\n"); _w(src / "testsuite/config/ghc", "# stub\n")
        _w(src / "configure.ac", "AC_INIT([The Glorious Haskell Compilation System], [9.14.1], [ghc-devs@haskell.org])\n")
        _w(src / "VERSION", "9.14.1\n"); cls.src = src
        cls.stubbin = t / "bin"; _w(cls.stubbin / "make", "#!/bin/sh\nexit 0\n", 0o755)
        for n in ("compiler", "runtime"):
            _w(t / f"{n}.sb", "(version 1)\n", 0o600)
        cls.store = t / "store"; cls.store.mkdir()
        cls.base_env = dict(os.environ, HOME=str(cls.home), PATH=f"{cls.stubbin}:/usr/bin:/bin",
            GHC_SRC=str(src), JAVA_HOME=str(cls.jdk), ENTRYPOINT_BUILD_ROOT=str(build),
            ENTRYPOINT_NIX_STORE=str(cls.store), ENTRYPOINT_JVM_DIR=str(t / "no-jvms"),
            GHC_JVM_TEST_COMPILER_PROFILE=str(t / "compiler.sb"), GHC_JVM_TEST_RUNTIME_PROFILE=str(t / "runtime.sb"),
            MAKE=str(cls.stubbin / "make"))
        for k in ("GHC_PKG", "GHC_JVM_EXE", "GHC_JVM_EXE_GHC", "GHC_JVM_GHC_LIBDIR", "GHC_JVM_RTS_CLASSES",
                  "GHC_JVM_BCPROV_JAR", "GHC_JVM_NATIVE_DIR", "GHC_JVM_LICENSES_DIR", "GHC_JVM_PRODUCTION_BOOT_JAR",
                  "GHC_JVM_BACKEND_DRIVER", "GHC_JVM_USE_EXE_GHC", "TEST_HC"):
            cls.base_env.pop(k, None)
        # Installed prefix (install_unified.sh layout, exact paths).
        cls.prefix = t / "prefix"; cls.proot = cls.prefix / "libexec/ghc-jvm"
        cls.prefix_exe = _w(cls.prefix / "bin/ghc", EXE_STUB, 0o755)
        real_lib = t / "prefix-libdir"; _w(real_lib / "settings", "[]\n"); _w(real_lib / "package.conf.d/pkg.conf", "name: x\n")
        _w(cls.proot / "rts-classes/ghcjvm/rts/JarMain.class", "prefix-jar-main")
        (cls.proot / "lib").symlink_to(real_lib)
        _w(cls.proot / "boot.jar", "prefix-boot-jar")
        _w(cls.proot / "deps/bcprov-jdk18on-1.83.jar", "prefix-bcprov")
        _w(cls.proot / "nativedir/native.json", "{}\n"); _w(cls.proot / "licenses/ghcjvm/LICENSE", "Apache-2.0\n")
        cls.plain_exe = _w(t / "plain/bin/ghc", EXE_STUB, 0o755)
    def run_pixel(self, envmods=None):
        env = dict(self.base_env); env.update(envmods or {})
        return subprocess.run([str(self.repo / "scripts/pixel.sh"), f"temurin-jar@{self.head}", "normal",
                               "--backend-driver", "exe-ghc", "--dry-run"],
                              cwd=str(self.repo), env=env, capture_output=True, text=True, timeout=300)
    def test_regression_prefix_assets_discovered(self):
        p = self.run_pixel({"GHC_JVM_EXE": str(self.prefix_exe)})
        self.assertEqual(p.returncode, 0, (p.stdout + p.stderr)[-2000:])
        r, x = self.proot, self.prefix_exe
        for line in (f"GHC_JVM_GHC_LIBDIR={r}/lib", f"GHC_JVM_PRODUCTION_BOOT_JAR={r}/boot.jar",
                     f"GHC_JVM_RTS_CLASSES={r}/rts-classes", f"GHC_JVM_BCPROV_JAR={r}/deps/bcprov-jdk18on-1.83.jar",
                     f"GHC_JVM_NATIVE_DIR={r}/nativedir", f"GHC_JVM_LICENSES_DIR={r}/licenses",
                     f"GHC_JVM_EXE={x}", f"GHC_JVM_TEST_COMPILER={x}"):
            self.assertIn(line, p.stdout)
        self.assertNotIn(str(self.stage), p.stdout); self.assertNotIn(str(self.libdir), p.stdout)
    def test_positive_explicit_asset_overrides_only_its_own(self):
        p = self.run_pixel({"GHC_JVM_EXE": str(self.prefix_exe), "GHC_JVM_BCPROV_JAR": str(self.legacy_bcprov)})
        self.assertEqual(p.returncode, 0, (p.stdout + p.stderr)[-2000:])
        self.assertIn(f"GHC_JVM_BCPROV_JAR={self.legacy_bcprov}", p.stdout)
        self.assertIn(f"GHC_JVM_PRODUCTION_BOOT_JAR={self.proot}/boot.jar", p.stdout)
        self.assertIn(f"GHC_JVM_GHC_LIBDIR={self.proot}/lib", p.stdout)
    def test_negative_incomplete_prefix_never_falls_back(self):
        boot = self.proot / "boot.jar"; boot.rename(str(boot) + ".bak")
        try:
            p = self.run_pixel({"GHC_JVM_EXE": str(self.prefix_exe)})
            self.assertNotEqual(p.returncode, 0)
            out = p.stdout + p.stderr
            self.assertIn("incomplete installed prefix", out); self.assertIn("boot.jar", out)
        finally: Path(str(boot) + ".bak").rename(boot)
    def test_negative_plain_bin_ghc_keeps_staged_discovery(self):
        p = self.run_pixel({"GHC_JVM_EXE": str(self.plain_exe)})
        self.assertEqual(p.returncode, 0, (p.stdout + p.stderr)[-2000:])
        self.assertIn(f"GHC_JVM_RTS_CLASSES={self.stage}/rts-classes", p.stdout)
        self.assertIn(f"GHC_JVM_PRODUCTION_BOOT_JAR={self.build}/production-boot.jar", p.stdout)
        self.assertIn(f"GHC_JVM_GHC_LIBDIR={self.libdir}", p.stdout)
if __name__ == "__main__":
    unittest.main()
