#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 stage1-freshness triad (fresh68): linked frontend sources.

Regression: pixel.sh/nofib.sh bound the stage1 exe:ghc only to
native-hs, so a stage1 built before a linked frontend change
(frontend/app driver and frontend/src library)
passed freshness on the native-hs check alone (false pass).
Positive (+): a stage1 newer than native-hs and every linked
frontend source passes both real entry paths; a dirty-newer
unrelated oracle file does not invalidate it. Negative (-):
each linked frontend source dirty-newer than the stage1 refuses,
and a missing linked source fails closed. Behavioural: drives
the real pixel.sh (--dry-run) and nofib.sh (stub runner) in a
hermetic git repo using mock artifact timestamps only.
"""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; SCRIPTS = ROOT / "scripts"
EPOCH20 = 1577836800  # 2020-01-01: hermetic commit time
FRONTEND = ("Driver", "Json", "Export", "GhcCompatAdapter")
EXE_STUB = "#!/bin/sh\necho 'GHC version 9.14.1'\nexit 0\n"
PKG_STUB = "#!/bin/sh\n[ \"$1\" = \"--version\" ] && echo \"GHC package manager version 9.14.1\"\nexit 0\n"
JAVA_STUB = ("#!/bin/sh\nfor a in \"$@\"; do [ \"$a\" = \"-version\" ] && "
             "{ echo 'openjdk version \"25.0.3\"' >&2; echo 'Temurin-25.0.3+9' >&2; exit 0; }; done\nexit 0\n")

def _w(p: Path, body: str, mode=0o644):
    p.parent.mkdir(parents=True, exist_ok=True); p.write_text(body); p.chmod(mode); return p

class Stage1FreshnessTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="fresh68-")); cls.addClassCleanup(shutil.rmtree, str(cls.tmp), True)
        t = cls.tmp; cls.repo = t / "repo"; scripts = cls.repo / "scripts"
        scripts.mkdir(parents=True)
        for name in ("pixel.sh", "nofib.sh", "_entrypoint_common.sh", "ghc_testsuite_compiler_adapter.py"):
            shutil.copy2(SCRIPTS / name, scripts / name)
        _w(scripts / "run_upstream_runtests.py", "import sys; sys.exit(0)\n")
        _w(scripts / "run_nofib.py", "import sys; sys.exit(0)\n")
        _w(scripts / "run_multibackend_nofib.py", "import sys; sys.exit(0)\n")
        _w(cls.repo / "README", "harness\n"); _w(cls.repo / "native-hs/Main.hs", "module Main where\nmain = pure ()\n")
        _w(cls.repo / "jvm/rts/src/ghcjvm/rts/JarMain.java", "package ghcjvm.rts;\n")
        _w(cls.repo / "oracle/Thing.hs", "module Thing where\nx = 1\n")
        for b in FRONTEND:
            _w(cls.repo / f"frontend/{'app' if b == 'Driver' else 'src'}/GhcJvm/Frontend/{b}.hs", f"module GhcJvm.Frontend.{b} where\n")
        genv = dict(os.environ, GIT_CONFIG_NOSYSTEM="1", GIT_AUTHOR_NAME="t", GIT_AUTHOR_EMAIL="t@t",
                    GIT_COMMITTER_NAME="t", GIT_COMMITTER_EMAIL="t@t",
                    GIT_AUTHOR_DATE="2020-01-01T00:00:00Z", GIT_COMMITTER_DATE="2020-01-01T00:00:00Z")
        for c in (["git", "init", "-b", "master", "-q"], ["git", "add", "-A"], ["git", "-c", "user.name=t", "-c", "user.email=t@t", "commit", "-qm", "init"]):
            subprocess.run(c, cwd=str(cls.repo), env=genv, check=True, capture_output=True, timeout=120)
        cls.head = subprocess.run(["git", "rev-parse", "HEAD"], cwd=str(cls.repo), env=genv, capture_output=True, text=True, check=True).stdout.strip()
        cls.genv = genv
        cls.exe = _w(cls.repo / ".build/goal0037/stage1/ghc", EXE_STUB, 0o755)
        build = t / "build"; cls.build = build
        _w(build / "jvm/rts-classes/ghcjvm/rts/JarMain.class", "class-bytes")
        _w(build / "production-boot.jar", "boot-jar-bytes"); _w(build / "deps/bcprov-jdk18on-1.83.jar", "bcprov")
        _w(build / "demo-stage/nativedir/native.json", "{}\n"); _w(build / "demo-stage/licenses/LICENSE", "Apache-2.0\n")
        cls.home = t / "home"; _w(cls.home / ".nix-profile/bin/ghc-pkg", PKG_STUB, 0o755)
        libdir = cls.home / ".nix-profile/lib/ghc-9.14.1"; _w(libdir / "settings", "[]\n")
        cls.jdk = t / "jdk25"; _w(cls.jdk / "bin/java", JAVA_STUB, 0o755)
        src = t / "ghc-src"; _w(src / "testsuite/driver/runtests.py", "# stub\n"); _w(src / "testsuite/config/ghc", "# stub\n")
        _w(src / "configure.ac", "AC_INIT([The Glorious Haskell Compilation System], [9.14.1], [ghc-devs@haskell.org])\n")
        _w(src / "VERSION", "9.14.1\n")
        cls.stubbin = t / "bin"; _w(cls.stubbin / "make", "#!/bin/sh\nexit 0\n", 0o755)
        for n in ("compiler", "runtime"):
            _w(t / f"{n}.sb", "(version 1)\n", 0o600)
        cls.store = t / "store"; cls.store.mkdir()
        cls.base_env = dict(os.environ, HOME=str(cls.home), PATH=f"{cls.stubbin}:/usr/bin:/bin",
            GHC_SRC=str(src), JAVA_HOME=str(cls.jdk), ENTRYPOINT_BUILD_ROOT=str(build),
            ENTRYPOINT_NIX_STORE=str(cls.store), ENTRYPOINT_JVM_DIR=str(t / "no-jvms"),
            GHC_JVM_TEST_COMPILER_PROFILE=str(t / "compiler.sb"), GHC_JVM_TEST_RUNTIME_PROFILE=str(t / "runtime.sb"),
            MAKE=str(cls.stubbin / "make"))
        for k in ("GHC_PKG", "GHC_JVM_EXE", "GHC_JVM_EXE_GHC", "GHC_JVM_GHC_LIBDIR", "GHC_JVM_RTS_CLASSES", "GHC_JVM_BCPROV_JAR",
                  "GHC_JVM_NATIVE_DIR", "GHC_JVM_LICENSES_DIR", "GHC_JVM_PRODUCTION_BOOT_JAR",
                  "GHC_JVM_BACKEND_DRIVER", "GHC_JVM_USE_EXE_GHC", "TEST_HC"):
            cls.base_env.pop(k, None)
        subprocess.run(["git", "checkout", "--", "."], cwd=str(cls.repo), env=genv, capture_output=True)
    def run_pixel(self, *extra):
        return subprocess.run([str(self.repo / "scripts/pixel.sh"), f"temurin-jar@{self.head}", "normal",
                               "--backend-driver", "exe-ghc", "--dry-run", *extra],
                              cwd=str(self.repo), env=self.base_env, capture_output=True, text=True, timeout=300)
    def run_nofib(self, *extra):
        return subprocess.run([str(self.repo / "scripts/nofib.sh"), f"temurin-jar@{self.head}", "fast", *extra],
                              cwd=str(self.repo), env=self.base_env, capture_output=True, text=True, timeout=300)
    def restore(self):
        subprocess.run(["git", "checkout", "--", "."], cwd=str(self.repo), env=self.genv, capture_output=True)
        os.utime(self.exe, None)
    def stale_exe_and_dirty(self, relpath):
        os.utime(self.exe, (EPOCH20 + 86400, EPOCH20 + 86400))  # after commit, before the dirty edit
        p = self.repo / relpath; p.write_text(p.read_text() + "-- drift\n")
    def test_positive_fresh_stage1_passes_both_entries(self):
        for run in (self.run_pixel, self.run_nofib):
            p = run(); self.assertEqual(p.returncode, 0, (p.stdout + p.stderr)[-2000:])
    def test_regression_stale_driver_refused_both_entries(self):
        rel = "frontend/app/GhcJvm/Frontend/Driver.hs"
        self.stale_exe_and_dirty(rel)
        try:
            for run in (self.run_pixel, self.run_nofib):
                p = run("--allow-dirty"); self.assertNotEqual(p.returncode, 0)
                self.assertIn("frontend/Driver.hs", p.stderr + p.stdout)
                self.assertIn("dirty source", p.stderr + p.stdout)
        finally: self.restore()
    def test_negative_each_linked_frontend_stale_refused(self):
        for b in FRONTEND:
            rel = f"frontend/{'app' if b == 'Driver' else 'src'}/GhcJvm/Frontend/{b}.hs"; self.stale_exe_and_dirty(rel)
            try:
                p = self.run_pixel("--allow-dirty"); self.assertNotEqual(p.returncode, 0, b)
                self.assertIn(f"frontend/{b}.hs", p.stderr + p.stdout)
            finally: self.restore()
    def test_negative_missing_linked_driver_refused(self):
        (self.repo / "frontend/app/GhcJvm/Frontend/Driver.hs").unlink()
        try:
            p = self.run_pixel("--allow-dirty"); self.assertNotEqual(p.returncode, 0)
            self.assertIn("linked stage1 source", p.stderr + p.stdout); self.assertIn("Driver.hs", p.stderr + p.stdout)
        finally: self.restore()
    def test_negative_missing_frontend_sources_refused(self):
        for base in FRONTEND:
            (self.repo / f"frontend/{'app' if base == 'Driver' else 'src'}/GhcJvm/Frontend/{base}.hs").unlink()
        (self.repo / "frontend/src/GhcJvm/Frontend").rmdir()
        try:
            for run in (self.run_pixel, self.run_nofib):
                p = run("--allow-dirty")
                self.assertNotEqual(p.returncode, 0)
                self.assertIn("linked stage1 source", p.stderr + p.stdout)
        finally: self.restore()
    def test_positive_dirty_unrelated_oracle_does_not_invalidate(self):
        self.stale_exe_and_dirty("oracle/Thing.hs")
        try:
            for run in (self.run_pixel, self.run_nofib):
                p = run("--allow-dirty"); self.assertEqual(p.returncode, 0, (p.stdout + p.stderr)[-2000:])
        finally: self.restore()

if __name__ == "__main__":
    unittest.main()
