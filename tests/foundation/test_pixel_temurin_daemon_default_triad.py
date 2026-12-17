#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Pixel temurin-jar daemon-default triad (INV-QUAL-007).

Regression: an actual (non-dry-run) installed-prefix temurin-jar
normal run on the real exe-ghc lane never opted into the managed
pixel daemon, so every compilation paid the cold path even though
the caller left GHC_JVM_PIXEL_DAEMON unset.
Positive (+): that exact lane defaults the runner env to
GHC_JVM_PIXEL_DAEMON=1 (only when unset); an explicit caller "1"
is preserved untouched.
Negative (-): explicit 0 / empty / invalid values are never
re-enabled; graal-jar, non-normal ways, staged (non-prefix)
compilers, dry-run and the arith001 preflight are never defaulted.
Behavioural: drives the real pixel.sh (actual runs included) in a
hermetic git repo with stub toolchain/runner/closure trees
(mirrors the pixprefix79 harness); the stub runner records the
env it actually receives, preflight vs final invocation split.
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
def _java_stub(lines) -> str:
    body = "".join("echo '%s' >&2; " % line for line in lines)
    return ("#!/bin/sh\nfor a in \"$@\"; do [ \"$a\" = \"-version\" ] && "
            "{ " + body + "exit 0; }; done\nexit 0\n")
RUNNER_STUB = """import os, sys
args = sys.argv[1:]
label = 'preflight' if '--dry-run' in args else 'final'
if label == 'preflight':
    assert args[-3:] == ['--only', 'arith001', '--dry-run'], args
    assert os.environ['GHC_JVM_BACKEND_DRIVER'] == 'exe-ghc'
    assert os.environ['GHC_JVM_TEST_COMPILER'] == os.environ['GHC_JVM_EXE'] == os.environ['GHC_JVM_EXE_GHC']
val = os.environ.get('GHC_JVM_PIXEL_DAEMON')
state = 'UNSET' if val is None else ('EMPTY' if val == '' else val)
with open(os.environ['PIXEL_DAEMON_CAPTURE'], 'a') as fh:
    fh.write(f"{label}={state}\\n")
"""
CLOSURE_JAR_STUB = """import pathlib, sys
root = pathlib.Path(__file__).resolve().parent.parent
d = root / '.build/testsuite-closure'; d.mkdir(parents=True, exist_ok=True)
(d / 'closure-archive.jar').write_bytes(b'stub-closure-archive')
"""
BOOT_CLOSURE_STUB = """import pathlib, sys
if sys.argv[1] == '--validate':
    print('stub-validated pinned ghc-jvm-link schema 3'); sys.exit(0)
pathlib.Path(sys.argv[3]).write_bytes(pathlib.Path(sys.argv[1]).read_bytes())
"""
class PixelTemurinDaemonDefaultTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="pixdaemon-")); cls.addClassCleanup(shutil.rmtree, str(cls.tmp), True)
        t = cls.tmp; cls.repo = t / "repo"; scripts = cls.repo / "scripts"; scripts.mkdir(parents=True)
        for name in ("pixel.sh", "_entrypoint_common.sh", "ghc_testsuite_compiler_adapter.py"):
            shutil.copy2(SCRIPTS / name, scripts / name)
        _w(scripts / "run_upstream_runtests.py", RUNNER_STUB)
        _w(scripts / "build_testsuite_closure.py", "import sys; sys.exit(0)\n")
        _w(scripts / "build_testsuite_closure_jar.py", CLOSURE_JAR_STUB)
        _w(scripts / "production_boot_closure.py", BOOT_CLOSURE_STUB)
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
        cls.exe = _w(cls.repo / ".build/goal0037/stage1/ghc", EXE_STUB, 0o755)
        build = t / "build"; cls.build = build
        _w(build / "jvm/rts-classes/ghcjvm/rts/JarMain.class", "legacy-jar-main")
        _w(build / "deps/bcprov-jdk18on-1.83.jar", "legacy-bcprov")
        cls.build_boot = _w(build / "production-boot.jar", "boot-jar-bytes")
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
        cls.jdk = t / "jdk25"; _w(cls.jdk / "bin/java", _java_stub(['openjdk version "25.0.3"', 'Temurin-25.0.3+9']), 0o755)
        cls.graal_jdk = t / "graal25"; _w(cls.graal_jdk / "bin/java", _java_stub(['GraalVM 25.0.3+9']), 0o755)
        src = t / "ghc-src"; _w(src / "testsuite/driver/runtests.py", "# stub\n"); _w(src / "testsuite/config/ghc", "# stub\n")
        _w(src / "configure.ac", "AC_INIT([The Glorious Haskell Compilation System], [9.14.1], [ghc-devs@haskell.org])\n")
        _w(src / "VERSION", "9.14.1\n"); cls.src = src
        cls.stubbin = t / "bin"; _w(cls.stubbin / "make", "#!/bin/sh\nexit 0\n", 0o755)
        for n in ("compiler", "runtime"):
            _w(t / f"{n}.sb", "(version 1)\n", 0o600)
        cls.store = t / "store"; cls.store.mkdir()
        cls.capture = t / "capture.log"
        cls.base_env = dict(os.environ, HOME=str(cls.home), PATH=f"{cls.stubbin}:/usr/bin:/bin",
            GHC_SRC=str(src), JAVA_HOME=str(cls.jdk), ENTRYPOINT_BUILD_ROOT=str(build),
            ENTRYPOINT_NIX_STORE=str(cls.store), ENTRYPOINT_JVM_DIR=str(t / "no-jvms"),
            GHC_JVM_TEST_COMPILER_PROFILE=str(t / "compiler.sb"), GHC_JVM_TEST_RUNTIME_PROFILE=str(t / "runtime.sb"),
            PIXEL_DAEMON_CAPTURE=str(cls.capture),
            MAKE=str(cls.stubbin / "make"))
        for k in ("GHC_PKG", "GHC_JVM_EXE", "GHC_JVM_EXE_GHC", "GHC_JVM_GHC_LIBDIR", "GHC_JVM_RTS_CLASSES",
                  "GHC_JVM_BCPROV_JAR", "GHC_JVM_NATIVE_DIR", "GHC_JVM_LICENSES_DIR", "GHC_JVM_PRODUCTION_BOOT_JAR",
                  "GHC_JVM_BACKEND_DRIVER", "GHC_JVM_USE_EXE_GHC", "GHC_JVM_PIXEL_DAEMON", "TEST_HC"):
            cls.base_env.pop(k, None)
        # Installed prefix (install_unified.sh layout, exact paths) plus
        # producer sidecars binding each boot jar to its exe bytes, so
        # actual runs pass the INV-COMP-008 boot receipt preflight.
        cls.prefix = t / "prefix"; cls.proot = cls.prefix / "libexec/ghc-jvm"
        cls.prefix_exe = _w(cls.prefix / "bin/ghc", EXE_STUB, 0o755)
        real_lib = t / "prefix-libdir"; _w(real_lib / "settings", "[]\n"); _w(real_lib / "package.conf.d/pkg.conf", "name: x\n")
        _w(cls.proot / "rts-classes/ghcjvm/rts/JarMain.class", "prefix-jar-main")
        (cls.proot / "lib").symlink_to(real_lib)
        cls.prefix_boot = _w(cls.proot / "boot.jar", "prefix-boot-jar")
        _w(cls.proot / "deps/bcprov-jdk18on-1.83.jar", "prefix-bcprov")
        _w(cls.proot / "nativedir/native.json", "{}\n"); _w(cls.proot / "licenses/ghcjvm/LICENSE", "Apache-2.0\n")
        cls.plain_exe = _w(t / "plain/bin/ghc", EXE_STUB, 0o755)
        def sidecar(jar: Path):
            body = EXE_STUB.encode()
            _w(Path(str(jar) + ".producer-sha256"),
               f"ghc-jvm-link=3\nexe_sha256={_sha(body)}\njar_sha256={_sha(jar.read_bytes())}\n")
        sidecar(cls.prefix_boot); sidecar(cls.build_boot)
    def run_pixel(self, variant="temurin-jar", way="normal", exe=None, daemon="UNSET", dry=False, jdk=None):
        self.capture.write_text("")
        env = dict(self.base_env)
        if exe is not None: env["GHC_JVM_EXE"] = str(exe)
        if jdk is not None: env["JAVA_HOME"] = str(jdk)
        if daemon != "UNSET": env["GHC_JVM_PIXEL_DAEMON"] = daemon
        args = [str(self.repo / "scripts/pixel.sh"), f"{variant}@{self.head}", way,
                "--backend-driver", "exe-ghc", "--out-dir", str(self.tmp / "out")]
        if dry: args.append("--dry-run")
        p = subprocess.run(args, cwd=str(self.repo), env=env, capture_output=True, text=True, timeout=180)
        seen = {}
        for line in self.capture.read_text().splitlines():
            k, _, v = line.partition("="); seen[k] = v
        return p, seen
    def assert_run(self, p, seen, final):
        self.assertEqual(p.returncode, 0, (p.stdout + p.stderr)[-2000:])
        self.assertEqual(seen.get("preflight"), "UNSET", seen)
        self.assertEqual(seen.get("final"), final, seen)
    def test_regression_unset_defaults_to_1_installed_temurin_normal(self):
        p, seen = self.run_pixel(exe=self.prefix_exe)
        self.assert_run(p, seen, "1")
    def test_positive_explicit_1_preserved(self):
        p, seen = self.run_pixel(exe=self.prefix_exe, daemon="1")
        self.assertEqual(p.returncode, 0, (p.stdout + p.stderr)[-2000:])
        self.assertEqual(seen.get("final"), "1", seen)
    def test_negative_explicit_0_never_reenabled(self):
        p, seen = self.run_pixel(exe=self.prefix_exe, daemon="0")
        self.assertEqual(p.returncode, 0, (p.stdout + p.stderr)[-2000:])
        self.assertEqual(seen.get("final"), "0", seen)
    def test_negative_explicit_empty_and_invalid_never_reenabled(self):
        for daemon, want in (("", "EMPTY"), ("bogus", "bogus")):
            with self.subTest(daemon=daemon):
                p, seen = self.run_pixel(exe=self.prefix_exe, daemon=daemon)
                self.assertEqual(p.returncode, 0, (p.stdout + p.stderr)[-2000:])
                self.assertEqual(seen.get("final"), want, seen)
    def test_negative_graal_other_way_and_staged_not_defaulted(self):
        p, seen = self.run_pixel(variant="graal-jar", exe=self.prefix_exe, jdk=self.graal_jdk)
        self.assert_run(p, seen, "UNSET")
        p, seen = self.run_pixel(way="optasm", exe=self.prefix_exe)
        self.assert_run(p, seen, "UNSET")
        p, seen = self.run_pixel(exe=self.plain_exe)
        self.assert_run(p, seen, "UNSET")
    def test_negative_dry_run_not_defaulted(self):
        p, seen = self.run_pixel(exe=self.prefix_exe, dry=True)
        self.assertEqual(p.returncode, 0, (p.stdout + p.stderr)[-2000:])
        self.assertEqual(seen, {"preflight": "UNSET"}, seen)
if __name__ == "__main__":
    unittest.main()
