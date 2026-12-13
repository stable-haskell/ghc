#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 instpath79 triad: installed ``PREFIX/bin/ghc`` at the
Python runner boundaries via the shared strict layout validator.

Regression (-): bare/unverified ``.../bin/ghc``, symlink escapes,
tampered bcprov/native digests, and mixed-root companions refuse
fail-closed at runner, wrapper, and argv door alike.  Positive
(+): a complete installed prefix validates through all three
public seams with derived companions; stage1 still validates.
Behavioural: public APIs only, temp dirs only, no builds/runs.
"""
from __future__ import annotations
import hashlib, importlib.util, os, shutil, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; SCRIPTS = ROOT / "scripts"
sys.path.insert(0, str(SCRIPTS))
def _load(name, filename):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / filename)
    mod = importlib.util.module_from_spec(spec); sys.modules[name] = mod
    spec.loader.exec_module(mod); return mod
argv_mod = _load("unified_testsuite_argv", "unified_testsuite_argv.py")
runner = _load("run_upstream_runtests_instpath79", "run_upstream_runtests.py")
wrapper = _load("ghc_testsuite_target_wrapper_instpath79", "ghc_testsuite_target_wrapper.py")
def _bcprov_bytes():
    cands = [os.environ.get("G37_BCPROV_JAR", "")]
    cands += [str(a / ".build/deps/bcprov-jdk18on-1.83.jar")
              for a in [ROOT, *ROOT.parents[:4]]]
    for cand in cands:
        if cand and Path(cand).is_file():
            data = Path(cand).read_bytes()
            if hashlib.sha256(data).hexdigest() == argv_mod.BCPROV_PINNED_SHA256:
                return data
    raise unittest.SkipTest("no pinned bcprov 1.83 bytes available")
def _w(path, body, mode=0o644):
    path.parent.mkdir(parents=True, exist_ok=True)
    if isinstance(body, bytes): path.write_bytes(body)
    else: path.write_text(body, encoding="utf-8")
    path.chmod(mode); return path
NATIVE_MAGIC = b"\xcf\xfa\xed\xfe" + b"\0" * 64
CLASS = b"\xca\xfe\xba\xbe" + b"\0" * 32
class InstPath79Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.bcprov = _bcprov_bytes()
        cls.tmp = Path(tempfile.mkdtemp(prefix="g37-instpath79-"))
        cls.addClassCleanup(shutil.rmtree, str(cls.tmp), True)
        cls.adapter = _w(cls.tmp / "ghc_testsuite_compiler_adapter.py", "# adapter\n")
        cls.boot_stage1 = _w(cls.tmp / "stage1-boot.jar", b"boot-bytes\n")
        cls.stage1 = _w(cls.tmp / "root/stage1/ghc", NATIVE_MAGIC, 0o755)
        cls.jdk = cls.tmp / "jdk25"
        _w(cls.jdk / "bin/java", b"#!/bin/sh\nexit 0\n", 0o755)
        _w(cls.jdk / "release", 'JAVA_VERSION="25.0.3"\n')
        cls.src = _w(cls.tmp / "src/Main.hs", "module Main where\nmain = pure ()\n")
    def make_prefix(self, name):
        base = self.tmp / name; prefix = base / "prefix"
        libdir = base / "pinned-libdir"
        _w(libdir / "settings", "[]\n"); _w(libdir / "package.conf.d/ghc.conf", "name: ghc\n")
        _w(prefix / "bin/ghc", NATIVE_MAGIC, 0o755)
        root = prefix / "libexec/ghc-jvm"
        (root / "deps").mkdir(parents=True)
        os.symlink(str(libdir), str(root / "lib"))
        _w(root / "boot.jar", b"installed-boot-bytes\n")
        _w(root / "rts-classes/ghcjvm/rts/JarMain.class", CLASS)
        _w(root / "deps/bcprov-jdk18on-1.83.jar", self.bcprov)
        native = b"native-asset-bytes"
        _w(root / "nativedir/native/darwin64/libposixsignal.dylib", native)
        _w(root / "nativedir/native.json",
           '{"schema":1,"assets":[{"path":"native/darwin64/libposixsignal.dylib",'
           f'"role":"signal","sha256":"{hashlib.sha256(native).hexdigest()}"}}]}}\n')
        _w(root / "licenses/ghcjvm/LICENSE", "Apache-2.0\n")
        return prefix
    def env_for(self, exe, **extra):
        env = {"GHC_JVM_BACKEND_DRIVER": "exe-ghc",
               "GHC_JVM_TEST_COMPILER": str(exe), "GHC_JVM_EXE": str(exe),
               "JAVA_HOME": str(self.jdk)}
        env.update(extra); return env
    def test_positive_installed_all_seams(self):
        prefix = self.make_prefix("good"); exe = prefix / "bin/ghc"
        got = runner.validate_exe_ghc_route(str(self.adapter), "temurin-jar",
                                            self.env_for(exe))
        self.assertEqual(got, str(exe.resolve()))
        derived = runner._exe_ghc_installed_env(got)
        root = prefix / "libexec/ghc-jvm"
        self.assertEqual(derived["GHC_JVM_PRODUCTION_BOOT_JAR"], str(root / "boot.jar"))
        self.assertEqual(derived["GHC_JVM_RTS_CLASSES"], str(root / "rts-classes")); self.assertEqual(derived["GHC_JVM_NATIVE_DIR"], str(root / "nativedir"))
        java = wrapper.resolve_java(self.env_for(exe))
        self.assertEqual(java, self.jdk / "bin/java")
        out = argv_mod.production_argv(["--make", str(self.src)], root / "boot.jar")
        self.assertIn("--boot-jar", out); self.assertIn(str(root / "boot.jar"), out)
    def test_positive_stage1_preserved(self):
        env = self.env_for(self.stage1,
                           GHC_JVM_PRODUCTION_BOOT_JAR=str(self.boot_stage1))
        got = runner.validate_exe_ghc_route(str(self.adapter), "temurin-jar", env)
        self.assertEqual(got, str(self.stage1.resolve()))
        self.assertEqual(runner._exe_ghc_installed_env(got), {})
        self.assertEqual(wrapper.resolve_java(env), self.jdk / "bin/java")
        out = argv_mod.production_argv(["--make", str(self.src)], self.boot_stage1)
        self.assertIn(str(self.boot_stage1), out)
    def test_negative_bare_bin_ghc_refused(self):
        bare = _w(self.tmp / "bare/bin/ghc", NATIVE_MAGIC, 0o755)
        with self.assertRaises(SystemExit):
            runner.validate_exe_ghc_route(str(self.adapter), "temurin-jar",
                                          self.env_for(bare))
        with self.assertRaises(wrapper.Refused):
            wrapper.resolve_java(self.env_for(bare))
        with self.assertRaises(ValueError):
            argv_mod.classify_exe_ghc(bare.resolve())
        custom = _w(self.tmp / "custom/ghc", NATIVE_MAGIC, 0o755)
        with self.assertRaises(SystemExit):
            runner.validate_exe_ghc_route(str(self.adapter), "temurin-jar",
                                          self.env_for(custom))
    def test_negative_symlink_escapes_refused(self):
        prefix = self.make_prefix("escape"); exe = prefix / "bin/ghc"
        linkdir = self.tmp / "escape-links/bin"; linkdir.mkdir(parents=True)
        link = linkdir / "ghc"; os.symlink(str(self.stage1), str(link))
        with self.assertRaises(SystemExit):
            runner.validate_exe_ghc_route(str(self.adapter), "temurin-jar",
                                          self.env_for(link))
        # boot.jar replaced by a symlink out of the prefix
        boot = prefix / "libexec/ghc-jvm/boot.jar"; boot.unlink()
        os.symlink(str(self.boot_stage1), str(boot))
        with self.assertRaises(SystemExit):
            runner.validate_exe_ghc_route(str(self.adapter), "temurin-jar",
                                          self.env_for(exe))
        with self.assertRaises(wrapper.Refused):
            wrapper.resolve_java(self.env_for(exe))
        with self.assertRaises(ValueError):
            argv_mod.production_argv(["--make", str(self.src)], boot)
    def test_negative_digest_and_mixed_root_refused(self):
        prefix = self.make_prefix("tamper"); exe = prefix / "bin/ghc"
        bc = prefix / "libexec/ghc-jvm/deps/bcprov-jdk18on-1.83.jar"
        data = bytearray(bc.read_bytes()); data[0] ^= 1; bc.write_bytes(bytes(data))
        with self.assertRaises(SystemExit):
            runner.validate_exe_ghc_route(str(self.adapter), "temurin-jar",
                                          self.env_for(exe))
        prefix2 = self.make_prefix("native-tamper")
        asset = prefix2 / "libexec/ghc-jvm/nativedir/native/darwin64/libposixsignal.dylib"
        asset.write_bytes(b"tampered")
        with self.assertRaises(ValueError):
            argv_mod.production_argv(["--make", str(self.src)],
                                     prefix2 / "libexec/ghc-jvm/boot.jar")
        prefix3 = self.make_prefix("mixed"); exe3 = prefix3 / "bin/ghc"
        mixed = self.env_for(exe3, GHC_JVM_RTS_CLASSES=str(self.tmp))
        with self.assertRaises(SystemExit):
            runner.validate_exe_ghc_route(str(self.adapter), "temurin-jar", mixed)
        with self.assertRaises(wrapper.Refused):
            wrapper.resolve_java(mixed)
if __name__ == "__main__": unittest.main()
