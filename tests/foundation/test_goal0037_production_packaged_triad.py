#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (packaged38): real .hs IO program compiled to a standalone
production app.jar (RTS + boot + assets packaged inside, no external
classpath) and run with `java -Xverify:all -jar app.jar`.
Regression: direct --entry main compile runs putStrLn end to end.
Positive (+): --make equivalent produces the same standalone output.
Negative (-): wrong entry root, non-IO main type, a missing packaged
asset env var, and a tampered entry.json root all fail closed.
"""
from __future__ import annotations
import json, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
try:
    from .test_goal0037_w300_linkabi_production_triad import find_jdk_bin
except ImportError:
    from test_goal0037_w300_linkabi_production_triad import find_jdk_bin
ROOT = Path(__file__).resolve().parents[2]
EXE = Path(os.environ.get("GHC_JVM_EXE_GHC", ROOT / ".build/goal0037/stage1/ghc"))
LIBDIR = Path(os.environ.get("GHC_JVM_GHC_LIBDIR", ROOT / ".build/goal0037/stage1/lib/ghc-9.14.1/lib"))
BOOT = Path(os.environ.get("GHC_JVM_PRODUCTION_BOOT_JAR", ROOT / ".build/boot-archive/boot-archive.jar"))
ASSETS = {  # env var -> value supplied by the integrator harness
    "GHC_JVM_RTS_CLASSES": os.environ.get("GHC_JVM_RTS_CLASSES", ""),
    "GHC_JVM_BCPROV_JAR": os.environ.get("GHC_JVM_BCPROV_JAR", ""),
    "GHC_JVM_NATIVE_DIR": os.environ.get("GHC_JVM_NATIVE_DIR", ""),
    "GHC_JVM_LICENSES_DIR": os.environ.get("GHC_JVM_LICENSES_DIR", ""),
}
MAIN_HS = 'module Main where\nmain :: IO ()\nmain = putStrLn "packaged38-ok"\n'
BADROOT_HS = 'module BadRoot where\nmain :: Int\nmain = 42\n'
BADTYPE_HS = 'module BadType where\nmain :: IO ()\nmain = putStrLn (42 :: Int)\n'
OUT = b"packaged38-ok\n"
ENTRY = "META-INF/ghcjvm/entry.json"

class ProductionPackagedTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        need = [(EXE, "GHC_JVM_EXE_GHC"), (BOOT, "GHC_JVM_PRODUCTION_BOOT_JAR"),
                (LIBDIR, "GHC_JVM_GHC_LIBDIR")] + [(Path(v), k) for k, v in ASSETS.items()]
        for path, tag in need:
            if (tag in ASSETS and not ASSETS[tag]) or not path.exists():
                raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "java").is_file():
            raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="g37-packaged38-")
        cls.addClassCleanup(tmp.cleanup)
        cls.cwd = Path(tmp.name).resolve()
        shutil.copyfile(BOOT, cls.cwd / "boot.jar")
        (cls.cwd / "Main.hs").write_text(MAIN_HS, encoding="utf-8")
        (cls.cwd / "BadRoot.hs").write_text(BADROOT_HS, encoding="utf-8")
        (cls.cwd / "BadType.hs").write_text(BADTYPE_HS, encoding="utf-8")
        cls.shims = cls.cwd / "shims"; cls.shims.mkdir()
        for name in ("java", "javac", "ghc", "python", "python3"):
            stub = cls.shims / name
            stub.write_text("#!/bin/sh\necho hit >> hits\nexit 99\n", encoding="utf-8")
            stub.chmod(0o700)
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}",
                       GHC_JVM_EXE_GHC=str(EXE), GHC_JVM_GHC_LIBDIR=str(LIBDIR),
                       GHC_JVM_PRODUCTION_BOOT_JAR=str(BOOT), **ASSETS)
        self = cls()
        self.compile("app.jar", "Main.hs")
        self.check_packaged(cls.cwd / "app.jar")

    def compile(self, out, src, ok=True, entry="main", env=None, make=False):
        target = self.cwd / out
        if target.exists():
            target.unlink()
        args = [str(EXE)] + (["--make"] if make else []) + [
            "--target=jvm", "--rts-abi=production", "--boot-jar", "boot.jar",
            "--entry", entry, "-o", out, src]
        res = subprocess.run(args, cwd=self.cwd, timeout=300, capture_output=True,
                             env=env or self.env)
        self.assertFalse((self.cwd / "hits").exists(), "external tool invoked")
        self.assertEqual(res.returncode == 0, ok, res.stderr[:2000])
        if not ok:
            self.assertEqual(b"", res.stdout)
            self.assertFalse(target.exists(), "refused compile wrote a jar")
        return res

    def check_packaged(self, jar_path):
        with zipfile.ZipFile(jar_path) as jar:
            names = jar.namelist()
            self.assertIn("hs/main/Main.class", names)
            self.assertIn(ENTRY, names)
            entry = json.loads(jar.read(ENTRY))
            self.assertEqual(entry, {"schema": 1, "declaring_module": "Main", "io": True,
                                     "entry": {"entity": "binding", "module": ":Main",
                                               "name": "main", "ns": "v", "unit": "main"}})
            self.assertFalse(any(n.startswith("bridge/") or "bridge" in n.split("/")[:1]
                                 or n.startswith("compiler/") for n in names), names[:20])
            for name in names:
                if name.endswith(".class"):
                    self.assertNotIn(b"bridge/rt/", jar.read(name), name)
            manifest = jar.read("META-INF/MANIFEST.MF").decode()
            self.assertIn("Main-Class:", manifest)
            self.assertTrue(any(n.startswith("ghcjvm/rts/") for n in names), "no packaged RTS")

    def run_jar(self, jar):
        cmd = [str(self.jdk / "java"), "-Xverify:all", "-Xmx256m",
               "--enable-native-access=ALL-UNNAMED", f"-Djava.io.tmpdir={self.cwd}",
               "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData", "-jar", jar]
        if sys.platform == "darwin":
            policy = ('(version 1)(allow default)(deny network*)(deny file-write*)'
                      f'(allow file-write* (subpath "{self.cwd}") (literal "/dev/null"))'
                      '(deny file-read* (subpath "/Users"))')
            cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
        return subprocess.run(cmd, cwd=self.cwd, timeout=120, capture_output=True)

    def assert_runs(self, jar):
        res = self.run_jar(jar)
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr[:2000])
        self.assertEqual(res.stdout, OUT)
        self.assertLess(len(res.stdout), 4096)

    def test_regression_direct_entry_main_standalone_putstrln(self):
        self.assert_runs("app.jar")

    def test_positive_make_equivalent_standalone(self):
        self.compile("app-make.jar", "Main.hs", make=True)
        self.check_packaged(self.cwd / "app-make.jar")
        self.assert_runs("app-make.jar")

    def test_negative_wrong_root_and_wrong_main_type(self):
        self.compile("wrongroot.jar", "Main.hs", ok=False, entry="nosuchmain")
        self.compile("badroot.jar", "BadRoot.hs", ok=False)   # main :: Int, not IO ()
        self.compile("badtype.jar", "BadType.hs", ok=False)   # ill-typed putStrLn

    def test_negative_missing_asset_and_tampered_entry_root(self):
        for var in ("GHC_JVM_RTS_CLASSES", "GHC_JVM_BCPROV_JAR",
                    "GHC_JVM_NATIVE_DIR", "GHC_JVM_LICENSES_DIR"):
            env = {k: v for k, v in self.env.items() if k != var}
            self.compile("noasset.jar", "Main.hs", ok=False, env=env)
        # Tamper only the recorded root: the launcher must refuse, bounded.
        src = self.cwd / "app.jar"; dst = self.cwd / "tampered.jar"
        with zipfile.ZipFile(src) as zin, zipfile.ZipFile(dst, "w") as zout:
            for item in zin.infolist():
                data = zin.read(item.filename)
                if item.filename == ENTRY:
                    self.assertIn(b'"name":"main"', data)
                    data = data.replace(b'"name":"main"', b'"name":"nope"')
                zout.writestr(item, data)
        res = self.run_jar("tampered.jar")
        self.assertNotEqual(res.returncode, 0, res.stdout + res.stderr[:2000])
        self.assertEqual(res.stdout, b"")
        self.assert_runs("app.jar")  # refusal above did not touch the good jar

if __name__ == "__main__":
    unittest.main()
