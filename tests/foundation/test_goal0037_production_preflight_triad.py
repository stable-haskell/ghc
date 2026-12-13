#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 production-preflight triad (pixel43): exe-ghc jar lane.

Regression: pixel preflight resolved ghc-pkg only via sibling/PATH
(stage1 ships no ghc-pkg sibling), ran the stage1 compiler
(--print-libdir) to find the libdir, demanded the legacy
boot-archive receipt, and accepted stale shipped assets on
existence alone. Positive (+): hermetic temurin-jar exe-ghc
--dry-run resolves the pinned-Nix ghc-pkg + companion libdir from
disk layout, never runs the compiler, and passes freshness.
Negative (-): stale exe/boot jar, dirty-newer RTS source,
underivable libdir, non-Darwin host, and wrong-major JDK all
refuse in preflight before the runner. Behavioural: drives the
real pixel.sh in a hermetic git repo with stub toolchain trees.
The runner spy checks the exact dry-run invocation and exported
environment. The real compiler adapter independently rejects scripts
as stage 1, so the shell fixture never sends it a pretend compiler.
"""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; SCRIPTS = ROOT / "scripts"
EPOCH20 = 1577836800  # 2020-01-01: hermetic commit time

def _w(p: Path, body: str, mode=0o644):
    p.parent.mkdir(parents=True, exist_ok=True); p.write_text(body); p.chmod(mode); return p

EXE_STUB = """#!/bin/sh
echo "exe $*" >> "__HITS__"
case "$1" in
  --version) echo "The Glorious Glasgow Haskell Compilation System, version 9.14.1" ;;
  --numeric-version) echo "9.14.1" ;;
  *) echo "stub exe refuses: $*" >&2; exit 99 ;;
esac
"""
PKG_STUB = "#!/bin/sh\n[ \"$1\" = \"--version\" ] && echo \"GHC package manager version __V__\"\nexit 0\n"
JAVA_STUB = ("#!/bin/sh\nfor a in \"$@\"; do [ \"$a\" = \"-version\" ] && "
             "{ echo 'openjdk version \"__V__\"' >&2; echo 'Temurin-__V__+9 (build __V__+9)' >&2; exit 0; }; done\nexit 0\n")

class ProductionPreflightTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="pixel43-")); cls.addClassCleanup(shutil.rmtree, str(cls.tmp), True)
        t = cls.tmp; cls.repo = t / "repo"; scripts = cls.repo / "scripts"
        scripts.mkdir(parents=True)
        for name in ("pixel.sh", "_entrypoint_common.sh", "ghc_testsuite_compiler_adapter.py"):
            shutil.copy2(SCRIPTS / name, scripts / name)
        _w(scripts / "run_upstream_runtests.py", """import os, sys
args = sys.argv[1:]
assert args[-3:] == ['--only', 'arith001', '--dry-run'], args
assert args[args.index('--ghc-pkg') + 1] == os.path.join(os.environ['HOME'], '.nix-profile/bin/ghc-pkg')
assert os.environ['GHC_JVM_BACKEND_DRIVER'] == 'exe-ghc'
assert os.environ['GHC_JVM_TEST_COMPILER'] == os.environ['GHC_JVM_EXE']
assert os.path.isfile(os.path.join(os.environ['GHC_JVM_GHC_LIBDIR'], 'settings'))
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
        # stage1 exe stub (records every invocation; refuses full runs)
        cls.hits = t / "hits.log"
        cls.exe = _w(cls.repo / ".build/goal0037/stage1/ghc", EXE_STUB.replace("__HITS__", str(cls.hits)), 0o755)
        build = t / "build"; cls.build = build
        _w(build / "jvm/rts-classes/ghcjvm/rts/JarMain.class", "class-bytes")
        _w(build / "production-boot.jar", "boot-jar-bytes"); _w(build / "deps/bcprov-jdk18on-1.83.jar", "bcprov")
        _w(build / "demo-stage/nativedir/native.json", "{}\n"); _w(build / "demo-stage/licenses/LICENSE", "Apache-2.0\n")
        # pinned-Nix profile: ghc-pkg 9.14 with companion libdir (settings)
        cls.home = t / "home"; cls.pkg = _w(cls.home / ".nix-profile/bin/ghc-pkg", PKG_STUB.replace("__V__", "9.14.1"), 0o755)
        cls.libdir = cls.home / ".nix-profile/lib/ghc-9.14.1"; _w(cls.libdir / "settings", "[]\n")
        cls.settings = cls.libdir / "settings"
        # JDK stub + ghc-src stub tree + make stub + profiles
        cls.jdk = t / "jdk25"; _w(cls.jdk / "bin/java", JAVA_STUB.replace("__V__", "25.0.3"), 0o755)
        cls.jdk21 = t / "jdk21"; _w(cls.jdk21 / "bin/java", JAVA_STUB.replace("__V__", "21.0.5"), 0o755)
        src = t / "ghc-src"; _w(src / "testsuite/driver/runtests.py", "# stub\n"); _w(src / "testsuite/config/ghc", "# stub\n")
        _w(src / "configure.ac", "AC_INIT([The Glorious Haskell Compilation System], [9.14.1], [ghc-devs@haskell.org])\n")
        _w(src / "VERSION", "9.14.1\n"); cls.src = src
        cls.stubbin = t / "bin"; _w(cls.stubbin / "make", "#!/bin/sh\nexit 0\n", 0o755)
        _w(cls.stubbin / "timeout-prog", "#!/bin/sh\nexit 0\n", 0o755)
        _w(cls.stubbin / "java", JAVA_STUB.replace("__V__", "21.0.5"), 0o755)  # wrong-major PATH java
        for n in ("compiler", "runtime"):
            _w(t / f"{n}.sb", "(version 1)\n", 0o600)
        cls.store = t / "store"; cls.store.mkdir()
        cls.base_env = dict(os.environ, HOME=str(cls.home), PATH=f"{cls.stubbin}:/usr/bin:/bin",
            GHC_SRC=str(src), JAVA_HOME=str(cls.jdk), ENTRYPOINT_BUILD_ROOT=str(build),
            ENTRYPOINT_NIX_STORE=str(cls.store), ENTRYPOINT_JVM_DIR=str(t / "no-jvms"),
            GHC_JVM_TEST_COMPILER_PROFILE=str(t / "compiler.sb"), GHC_JVM_TEST_RUNTIME_PROFILE=str(t / "runtime.sb"),
            MAKE=str(cls.stubbin / "make"), TIMEOUT_PROG=str(cls.stubbin / "timeout-prog"))
        for k in ("GHC_PKG", "GHC_JVM_EXE", "GHC_JVM_GHC_LIBDIR", "GHC_JVM_RTS_CLASSES", "GHC_JVM_BCPROV_JAR",
                  "GHC_JVM_NATIVE_DIR", "GHC_JVM_LICENSES_DIR", "GHC_JVM_PRODUCTION_BOOT_JAR",
                  "GHC_JVM_BACKEND_DRIVER", "GHC_JVM_USE_EXE_GHC", "TEST_HC"):
            cls.base_env.pop(k, None)
        subprocess.run(["git", "checkout", "--", "."], cwd=str(cls.repo), env=genv, capture_output=True)
    def run_pixel(self, extra=(), envmods=None, unset=()):
        env = dict(self.base_env); env.update(envmods or {})
        for k in unset: env.pop(k, None)
        return subprocess.run([str(self.repo / "scripts/pixel.sh"), f"temurin-jar@{self.head}", "normal",
                               "--backend-driver", "exe-ghc", "--dry-run", *extra],
                              cwd=str(self.repo), env=env, capture_output=True, text=True, timeout=300)
    def test_positive_pinned_nix_pkg_and_derived_libdir(self):
        self.hits.write_text("") if self.hits.exists() else None
        p = self.run_pixel()
        self.assertEqual(p.returncode, 0, (p.stdout + p.stderr)[-2500:])
        self.assertIn(f"--ghc-pkg {self.pkg}", p.stdout)
        self.assertIn(f"GHC_JVM_GHC_LIBDIR={self.libdir}", p.stdout)
        self.assertIn(f"GHC_JVM_TEST_COMPILER={self.exe}", p.stdout)
        hits = self.hits.read_text() if self.hits.exists() else ""
        self.assertNotIn("--print-libdir", hits); self.assertNotIn("--make", hits)
    def test_regression_stale_exe_refused(self):
        os.utime(self.exe, (EPOCH20 - 86400, EPOCH20 - 86400))
        try:
            p = self.run_pixel(); self.assertNotEqual(p.returncode, 0)
            self.assertIn("stale stage1 exe:ghc", p.stderr + p.stdout)
        finally: os.utime(self.exe, None)
    def test_negative_stale_boot_jar_refused(self):
        boot = self.build / "production-boot.jar"; os.utime(boot, (EPOCH20 - 86400, EPOCH20 - 86400))
        try:
            p = self.run_pixel(); self.assertNotEqual(p.returncode, 0)
            self.assertIn("stale production boot jar", p.stderr + p.stdout)
        finally: os.utime(boot, None)
    def test_negative_dirty_newer_rts_source_refused(self):
        cls_file = self.build / "jvm/rts-classes/ghcjvm/rts/JarMain.class"
        src_file = self.repo / "jvm/rts/src/ghcjvm/rts/JarMain.java"
        os.utime(cls_file, (EPOCH20 + 86400, EPOCH20 + 86400))  # after commit, before dirty edit
        src_file.write_text("package ghcjvm.rts; // dirty\n")
        try:
            p = self.run_pixel(extra=("--allow-dirty",)); self.assertNotEqual(p.returncode, 0)
            self.assertIn("dirty source", p.stderr + p.stdout)
        finally:
            subprocess.run(["git", "checkout", "--", "."], cwd=str(self.repo), env=self.genv, capture_output=True)
            os.utime(cls_file, None)
    def test_negative_underivable_libdir_never_runs_compiler(self):
        self.hits.write_text("") if self.hits.exists() else None
        self.settings.rename(str(self.settings) + ".bak")
        try:
            p = self.run_pixel(); self.assertNotEqual(p.returncode, 0)
            self.assertIn("cannot derive the pinned GHC libdir without running the compiler", p.stderr + p.stdout)
            hits = self.hits.read_text() if self.hits.exists() else ""
            self.assertNotIn("--print-libdir", hits)
        finally: Path(str(self.settings) + ".bak").rename(self.settings)
    def test_negative_non_darwin_refused_in_preflight(self):
        bindir = self.tmp / "linuxbin"; _w(bindir / "uname", "#!/bin/sh\necho Linux\n", 0o755)
        p = self.run_pixel(envmods={"PATH": f"{bindir}:{self.base_env['PATH']}"})
        self.assertNotEqual(p.returncode, 0); self.assertIn("requires a Darwin host", p.stderr + p.stdout)
    def test_negative_wrong_major_jdk_refused(self):
        p = self.run_pixel(unset=("JAVA_HOME",))  # PATH java stub banners 21; seams point at empties
        self.assertNotEqual(p.returncode, 0); self.assertIn("no temurin 25 JDK", p.stderr + p.stdout)

if __name__ == "__main__":
    unittest.main()
