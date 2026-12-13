#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 production pixroute83 triad: runner boot-jar dispatch.

Regression: on the installed exe-ghc route the runner clobbered a
caller-set, validated merged ``GHC_JVM_PRODUCTION_BOOT_JAR`` with the
prefix ``boot.jar`` in both the dry-run bundle and the real driver
env, silently dropping the merged closure modules.  Positive (+):
a set validated word (prefix or merged) survives both dispatch
shapes absolute; an unset word fills from the validated prefix;
stage1 keeps its caller boot jar.  Negative (-): whitespace/None
words never fabricate a cwd path (prefix fills, else empty), and
exact validation still refuses a mixed-root companion at the
runner door.  Behavioural: public runner seams only, temp dirs
only, no builds/runs.  (Exact merged-archive acceptance lives in
the shared validator; this triad owns only the runner dispatch.)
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
runner = _load("run_upstream_runtests_pixroute83", "run_upstream_runtests.py")
BOOT = "GHC_JVM_PRODUCTION_BOOT_JAR"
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
class PixRoute83Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.bcprov = _bcprov_bytes()
        cls.tmp = Path(tempfile.mkdtemp(prefix="g37-pixroute83-"))
        cls.addClassCleanup(shutil.rmtree, str(cls.tmp), True)
        cls.adapter = _w(cls.tmp / "ghc_testsuite_compiler_adapter.py", "# adapter\n")
        cls.boot_stage1 = _w(cls.tmp / "stage1-boot.jar", b"boot-bytes\n")
        cls.stage1 = _w(cls.tmp / "root/stage1/ghc", NATIVE_MAGIC, 0o755)
        cls.jdk = cls.tmp / "jdk25"
        _w(cls.jdk / "bin/java", b"#!/bin/sh\nexit 0\n", 0o755)
        _w(cls.jdk / "release", 'JAVA_VERSION="25.0.3"\n')
        cls.prefix, cls.exe, cls.prefix_boot = cls.make_prefix("main")
        cls.merged = _w(cls.tmp / "out/production-boot-closure.jar", b"merged\n")
    @classmethod
    def make_prefix(cls, name):
        base = cls.tmp / name; prefix = base / "prefix"
        libdir = base / "pinned-libdir"
        _w(libdir / "settings", "[]\n"); _w(libdir / "package.conf.d/ghc.conf", "name: ghc\n")
        _w(prefix / "bin/ghc", NATIVE_MAGIC, 0o755)
        root = prefix / "libexec/ghc-jvm"
        (root / "deps").mkdir(parents=True)
        os.symlink(str(libdir), str(root / "lib"))
        _w(root / "boot.jar", b"installed-boot-bytes\n")
        _w(root / "rts-classes/ghcjvm/rts/JarMain.class", CLASS)
        _w(root / "deps/bcprov-jdk18on-1.83.jar", cls.bcprov)
        native = b"native-asset-bytes"
        _w(root / "nativedir/native/darwin64/libposixsignal.dylib", native)
        _w(root / "nativedir/native.json",
           '{"schema":1,"assets":[{"path":"native/darwin64/libposixsignal.dylib",'
           f'"role":"signal","sha256":"{hashlib.sha256(native).hexdigest()}"}}]}}\n')
        _w(root / "licenses/ghcjvm/LICENSE", "Apache-2.0\n")
        return prefix, prefix / "bin/ghc", root / "boot.jar"
    def env_for(self, exe, **extra):
        env = {"GHC_JVM_BACKEND_DRIVER": "exe-ghc",
               "GHC_JVM_TEST_COMPILER": str(exe), "GHC_JVM_EXE": str(exe),
               "JAVA_HOME": str(self.jdk)}
        env.update(extra); return env
    def installed_env(self):
        got = runner.validate_exe_ghc_route(str(self.adapter), "temurin-jar",
                                            self.env_for(self.exe))
        return runner._exe_ghc_installed_env(got)
    def test_regression_merged_boot_survives_both_dispatches(self):
        installed = self.installed_env()
        self.assertEqual(installed[BOOT], str(self.prefix_boot))
        dry_env = dict(os.environ); dry_env[BOOT] = str(self.merged)
        for source in ({BOOT: str(self.merged)}, dry_env):
            word = runner.exe_ghc_boot_jar_word(installed, source)
            self.assertEqual(word, str(self.merged))
            self.assertTrue(Path(word).is_absolute())
    def test_positive_unset_fills_prefix_and_stage1_keeps_caller(self):
        installed = self.installed_env()
        self.assertEqual(runner.exe_ghc_boot_jar_word(installed, {}),
                         str(self.prefix_boot))
        self.assertEqual(runner.exe_ghc_boot_jar_word({}, {BOOT: str(self.boot_stage1)}),
                         str(self.boot_stage1))
        rel = runner.exe_ghc_boot_jar_word({}, {BOOT: "rel/boot.jar"})
        self.assertEqual(rel, str(Path("rel/boot.jar").absolute()))
        self.assertTrue(Path(rel).is_absolute())
    def test_negative_no_fabricated_path_and_validation_preserved(self):
        self.assertEqual(runner.exe_ghc_boot_jar_word({}, {BOOT: "  "}), "")
        self.assertEqual(runner.exe_ghc_boot_jar_word({}, {BOOT: None}), "")
        self.assertEqual(runner.exe_ghc_boot_jar_word(
            {BOOT: str(self.prefix_boot)}, {BOOT: " \t"}), str(self.prefix_boot))
        mixed = self.env_for(self.exe, GHC_JVM_RTS_CLASSES=str(self.tmp),
                             **{BOOT: str(self.prefix_boot)})
        with self.assertRaises(SystemExit):
            runner.validate_exe_ghc_route(str(self.adapter), "temurin-jar", mixed)
    def test_positive_prefix_boot_validates_exact(self):
        env = self.env_for(self.exe, **{BOOT: str(self.prefix_boot)})
        got = runner.validate_exe_ghc_route(str(self.adapter), "temurin-jar", env)
        self.assertEqual(got, str(self.exe.resolve()))
        self.assertEqual(runner.exe_ghc_boot_jar_word(
            runner._exe_ghc_installed_env(got), env), str(self.prefix_boot))
if __name__ == "__main__": unittest.main()
