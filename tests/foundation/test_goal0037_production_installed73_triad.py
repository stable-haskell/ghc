#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 installed73 triad: end-to-end installed compiler.
Regression/positive: ``mk/goal0037-install.mk install-unified`` into
a temp prefix (supplied EXE_GHC, GHC_JVM_GHC_LIBDIR, production boot
jar, four assets, as installexe72) yields a real ``bin/ghc``; the
absolute installed binary compiles Hello with minimal flags only
(``--target=jvm Hello.hs -o Hello.jar`` and ``--make --target=jvm``)
with every producer ``GHC_JVM_*`` variable cleared in the child and
PATH poisoned for python, ghc-jvm-frontend, java/javac, ghc. Jars
carry production Main class + entry metadata (no legacy bridge/
frontend) and run byte-exact ``Hello JVM!`` via jarhello70's
sandboxed absolute-JDK launcher. Negative: corrupt/missing installed
``boot.jar`` fails closed, no jar, no poisoned tool hit. Temp only.
"""
from __future__ import annotations
import json, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
try:
    from .test_goal0037_w300_linkabi_production_triad import find_jdk_bin
except ImportError:
    from test_goal0037_w300_linkabi_production_triad import find_jdk_bin
ROOT = Path(__file__).resolve().parents[2]
MK = ROOT / "mk/goal0037-install.mk"
EXE = Path(os.environ.get("GHC_JVM_EXE_GHC", ROOT / ".build/goal0037/stage1/ghc"))
LIBDIR = Path(os.environ.get("GHC_JVM_GHC_LIBDIR", ROOT / ".build/goal0037/stage1/lib/ghc-9.14.1/lib"))
BOOT = Path(os.environ.get("GHC_JVM_PRODUCTION_BOOT_JAR", ROOT / ".build/boot-archive/boot-archive.jar"))
ASSETS = {k: os.environ.get(k, "") for k in ("GHC_JVM_RTS_CLASSES", "GHC_JVM_BCPROV_JAR", "GHC_JVM_NATIVE_DIR", "GHC_JVM_LICENSES_DIR")}
HELLO = ('module Main (main) where\nimport System.IO (IO, putStr)\n'
         'main :: IO ()\nmain = putStr "Hello JVM!"\n')
ENTRY = "META-INF/ghcjvm/entry.json"
POISON = ("python", "python3", "ghc", "ghc-jvm-frontend", "java", "javac")
PRODUCER = ("EXE_GHC", "GHC_LIBDIR", "BOOT_ARCHIVE_JAR", "BUILD_ROOT")

class Installed73TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for path, tag in ((EXE, "GHC_JVM_EXE_GHC"), (BOOT, "boot jar"),
                          (LIBDIR, "GHC_JVM_GHC_LIBDIR")):
            if not path.exists():
                raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        for var, val in ASSETS.items():
            if not val:
                raise unittest.SkipTest(f"missing {var} env asset")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "java").is_file():
            raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="g37-installed73-")
        cls.addClassCleanup(tmp.cleanup)
        cls.cwd = Path(tmp.name).resolve()
        cls.shims = cls.cwd / "shims"; cls.shims.mkdir()
        cls.hits = cls.cwd / "hits"
        for name in POISON:
            stub = cls.shims / name
            stub.write_text(f"#!/bin/sh\necho {name} >> {cls.hits}\nexit 99\n",
                            encoding="utf-8"); stub.chmod(0o700)
        cls.prefix = cls.cwd / "inst all73"
        env = dict(os.environ, EXE_GHC=str(EXE), GHC_LIBDIR=str(LIBDIR),
                   GHC_JVM_GHC_LIBDIR=str(LIBDIR),
                   GHC_JVM_PRODUCTION_BOOT_JAR=str(BOOT), **ASSETS)
        env.pop("BUILD_ROOT", None)
        res = subprocess.run(["make", "-f", str(MK), "install-unified",
                              f"PREFIX={cls.prefix}"], cwd=str(ROOT), env=env,
                             capture_output=True, text=True, timeout=600)
        if res.returncode != 0:
            raise AssertionError(res.stdout[-1000:] + res.stderr[-1000:])
        cls.ghc = cls.prefix / "bin/ghc"
        # Compile child: no producer env at all (every GHC_JVM_* and
        # wrapper key cleared); poisoned PATH first, pinned JDK home.
        cls.child = {k: v for k, v in os.environ.items()
                     if not k.startswith("GHC_JVM_") and k not in PRODUCER}
        cls.child.update(PATH=f"{cls.shims}:{os.environ['PATH']}",
                         JAVA_HOME=str(cls.jdk.parent))
    def workdir(self, name):
        d = self.cwd / name; d.mkdir(parents=True, exist_ok=True)
        (d / "Hello.hs").write_text(HELLO, encoding="utf-8")
        return d
    def compile(self, ghc, args, out, land, ok=True):
        if self.hits.exists():
            self.hits.unlink()
        target = land / out
        if target.exists():
            target.unlink()
        res = subprocess.run([str(ghc), *args], cwd=land, timeout=900,
                             capture_output=True, env=self.child)
        self.assertFalse(self.hits.exists(),
                         f"poisoned tool invoked: {self.hits.read_text() if self.hits.exists() else ''}")
        self.assertEqual(res.returncode == 0, ok, res.stderr[-2000:])
        if ok:
            self.assertTrue(target.is_file() and target.stat().st_size > 0)
        else:
            self.assertFalse(target.exists(), f"refused compile wrote {out}")
        return res
    def run_jar(self, jar):
        cmd = [str(self.jdk / "java"), "-Xverify:all", "-Xmx256m", "--enable-native-access=ALL-UNNAMED",
               f"-Djava.io.tmpdir={self.cwd}", "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData", "-jar", str(jar)]
        if sys.platform == "darwin":
            policy = ('(version 1)(allow default)(deny network*)(deny file-write*)'
                      f'(allow file-write* (subpath "{self.cwd}") (literal "/dev/null"))'
                      '(deny file-read* (subpath "/Users"))')
            cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
        return subprocess.run(cmd, cwd=self.cwd, timeout=120, capture_output=True)
    def assert_jar(self, jar):
        with zipfile.ZipFile(jar) as z:
            names, entry = z.namelist(), json.loads(z.read(ENTRY))
        self.assertIn("hs/main/Main.class", names)
        self.assertFalse(any(n.startswith("bridge/") or "frontend" in n
                             or "compiler" in n for n in names), names[:20])
        self.assertEqual(entry["declaring_module"], "Main")
        self.assertEqual((entry["entry"]["module"], entry["entry"]["name"]), (":Main", "main"))
        res = self.run_jar(jar)
        self.assertEqual((res.returncode, res.stdout, res.stderr),
                         (0, b"Hello JVM!", b""))
    def test_regression_installed_layout_single_file(self):
        self.assertTrue(self.ghc.is_file() and not self.ghc.is_symlink())
        self.assertEqual(self.ghc.read_bytes(), EXE.read_bytes())
        self.assertTrue(os.access(self.ghc, os.X_OK))
        boot = self.prefix / "libexec/ghc-jvm/boot.jar"
        self.assertEqual(boot.read_bytes(), BOOT.read_bytes())
        self.assertTrue((self.prefix / "libexec/ghc-jvm/lib/settings").is_file())
        land = self.workdir("single")
        self.compile(self.ghc, ["--target=jvm", "Hello.hs", "-o", "Hello.jar"],
                     "Hello.jar", land)
        self.assert_jar(land / "Hello.jar")
    def test_positive_make_variant(self):
        land = self.workdir("make")
        self.compile(self.ghc,
                     ["--make", "--target=jvm", "Hello.hs", "-o", "HelloMake.jar"],
                     "HelloMake.jar", land)
        self.assert_jar(land / "HelloMake.jar")
    def test_negative_corrupt_or_missing_installed_boot_jar(self):
        for tag, corrupt in (("corrupt", True), ("missing", False)):
            bad = self.cwd / f"{tag} prefix"
            shutil.copytree(self.prefix, bad, symlinks=True)
            boot = bad / "libexec/ghc-jvm/boot.jar"
            if corrupt:
                boot.write_bytes(b"corrupt-not-a-jar\n")
            else:
                boot.unlink()
            land = self.workdir(tag)
            res = self.compile(bad / "bin/ghc",
                               ["--target=jvm", "Hello.hs", "-o", "Bad.jar"],
                               "Bad.jar", land, ok=False)
            self.assertIn(b"boot", res.stderr.lower())

if __name__ == "__main__":
    unittest.main()
