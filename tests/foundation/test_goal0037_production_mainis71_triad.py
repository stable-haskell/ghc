#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (mainis71): real GHC `-main-is Other.start` production app.

Regression: canonical Main.main single-file boot-jar app still runs
byte-exact with declaring_module Main. Positive (+): the real
jarhello othermain fixture (module Other, start :: IO ()) compiles
through both the single-file and --make production boot-jar doors
(--target=jvm --rts-abi=production --boot-jar PATH --entry main)
with GHC generating :Main.main inside Other: entry.json records
declaring_module Other, the root entry stays :Main.main, and
`java -jar` prints exactly b"Other start!". Negative (-): -main-is
on the library doors (--boot-archive, --make -c), with --entry other
than main, naming a missing function, or with a malformed operand
all refuse fail-closed writing no jar. All writes in a temp dir;
compiles run behind failing java/javac/ghc/python shims, `java -jar`
runs use the e2e minimal env (owned HOME/TMPDIR, no inherited bindings).
"""
from __future__ import annotations
import json, os, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
try:
    from .test_goal0037_w300_linkabi_production_triad import find_jdk_bin
except ImportError:
    from test_goal0037_w300_linkabi_production_triad import find_jdk_bin
ROOT = Path(__file__).resolve().parents[2]
EXE = Path(os.environ.get("GHC_JVM_EXE_GHC", ROOT / ".build/goal0037/stage1/ghc"))
LIBDIR = Path(os.environ.get("GHC_JVM_GHC_LIBDIR",
                             ROOT / ".build/goal0037/stage1/lib/ghc-9.14.1/lib"))
BOOT = Path(os.environ.get("GHC_JVM_PRODUCTION_BOOT_JAR",
                           ROOT / ".build/boot-archive/boot-archive.jar"))
ASSETS = {k: os.environ.get(k, "") for k in ("GHC_JVM_RTS_CLASSES", "GHC_JVM_BCPROV_JAR", "GHC_JVM_NATIVE_DIR", "GHC_JVM_LICENSES_DIR")}
OTHER_HS = ROOT / "tests/e2e/fixtures/jarhello/othermain/Other.hs"
ENTRY = "META-INF/ghcjvm/entry.json"
APP = ["--target=jvm", "--rts-abi=production", "--boot-jar", str(BOOT), "--entry", "main"]
ROOT_IDENT = {"entity": "binding", "unit": "main", "module": ":Main", "ns": "v", "name": "main"}


class ProductionMainIs71TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        need = [(EXE, "GHC_JVM_EXE_GHC"), (BOOT, "boot jar"),
                (LIBDIR, "GHC_JVM_GHC_LIBDIR"), (OTHER_HS, "othermain fixture")]
        for path, tag in need:
            if not path.exists():
                raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        for var, val in ASSETS.items():
            if not val:
                raise unittest.SkipTest(f"missing {var} env asset")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "java").is_file():
            raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="g37-mainis71-")
        cls.addClassCleanup(tmp.cleanup)
        cls.cwd = Path(tmp.name).resolve()
        (cls.cwd / "Main.hs").write_text(
            'module Main where\nimport System.IO (putStr)\n'
            'main :: IO ()\nmain = putStr "Main main!"\n', encoding="utf-8")
        (cls.cwd / "shims").mkdir()
        for name in ("java", "javac", "ghc", "python", "python3"):
            stub = cls.cwd / "shims" / name
            stub.write_text(f"#!/bin/sh\necho hit >> {cls.cwd}/hits\nexit 99\n", encoding="utf-8")
            stub.chmod(0o700)
        cls.env = dict(os.environ, PATH=f"{cls.cwd/'shims'}:{os.environ['PATH']}",
                       JAVA_HOME=str(cls.jdk.parent), GHC_JVM_EXE_GHC=str(EXE),
                       GHC_JVM_GHC_LIBDIR=str(LIBDIR),
                       GHC_JVM_PRODUCTION_BOOT_JAR=str(BOOT), **ASSETS)
        for k in ("JAVA_TOOL_OPTIONS", "_JAVA_OPTIONS", "JDK_JAVA_OPTIONS", "CLASSPATH", "LD_LIBRARY_PATH", "LD_PRELOAD", "DYLD_LIBRARY_PATH", "DYLD_INSERT_LIBRARIES"): cls.env.pop(k, None)
        (cls.cwd / "home").mkdir()
        cls.run_env = {"PATH": f"{cls.jdk}:/usr/bin:/bin", "LC_ALL": "C.UTF-8", "JAVA_HOME": str(cls.jdk.parent), "TMPDIR": str(cls.cwd), "HOME": str(cls.cwd / "home")}

    def compile(self, args, out, ok=True):
        target = self.cwd / out
        if target.exists():
            target.unlink()
        res = subprocess.run([str(EXE), *args], cwd=self.cwd, timeout=600,
                             capture_output=True, env=self.env)
        self.assertFalse((self.cwd / "hits").exists(), "external tool invoked")
        self.assertEqual(res.returncode == 0, ok, res.stderr[-2000:])
        if ok:
            self.assertTrue(target.is_file() and target.stat().st_size > 0)
        else:
            self.assertFalse(target.exists(), f"refused compile wrote {out}")
            self.assertEqual(b"", res.stdout)
        return res

    def run_jar(self, out):
        cmd = [str(self.jdk / "java"), "-Xverify:all", "-Xmx256m",
               "--enable-native-access=ALL-UNNAMED",
               f"-Djava.io.tmpdir={self.cwd}",
               "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData",
               "-jar", str(self.cwd / out)]
        if sys.platform == "darwin":
            policy = ('(version 1)(allow default)(deny network*)(deny file-write*)'
                      f'(allow file-write* (subpath "{self.cwd}") (literal "/dev/null"))'
                      '(deny file-read* (subpath "/Users"))')
            cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
        return subprocess.run(cmd, cwd=self.cwd, timeout=120, capture_output=True,
                              env=self.run_env)

    def assert_app(self, out, declaring, expected):
        with zipfile.ZipFile(self.cwd / out) as jar:
            entry = json.loads(jar.read(ENTRY))
            manifest = jar.read("META-INF/MANIFEST.MF").decode("utf-8")
        self.assertEqual(entry, {"schema": 1, "entry": ROOT_IDENT,
                                 "declaring_module": declaring, "io": True})
        self.assertIn("Main-Class: ghcjvm.rts.JarMain", manifest)
        self.assertIn("Enable-Native-Access: ALL-UNNAMED", manifest)
        res = self.run_jar(out)
        self.assertEqual((res.returncode, res.stdout, res.stderr),
                         (0, expected, b""), res.stdout + res.stderr[:2000])

    def test_regression_canonical_main_single_file(self):
        self.compile([*APP, "-o", "MainApp.jar", "Main.hs"], "MainApp.jar")
        self.assert_app("MainApp.jar", "Main", b"Main main!")

    def test_positive_other_start_single_file(self):
        self.compile([*APP, "-main-is", "Other.start", "-o", "OtherApp.jar",
                      str(OTHER_HS)], "OtherApp.jar")
        self.assert_app("OtherApp.jar", "Other", b"Other start!")

    def test_positive_other_start_make(self):
        self.compile(["--make", *APP, "-main-is=Other.start",
                      "-o", "OtherMake.jar", str(OTHER_HS)], "OtherMake.jar")
        self.assert_app("OtherMake.jar", "Other", b"Other start!")

    def test_negative_library_doors_refuse_main_is(self):
        res = self.compile(["--target=jvm", "--rts-abi=production", "--boot-archive",
                            "--boot-jar", str(BOOT), "-main-is", "Other.start",
                            "-o", "Lib.jar", str(OTHER_HS)], "Lib.jar", ok=False)
        self.assertIn(b"-main-is", res.stderr)
        res = self.compile(["--make", "-c", "--target=jvm", "--rts-abi=production",
                            "--boot-jar", str(BOOT), "-main-is=Other.start",
                            "-o", "LibC.jar", str(OTHER_HS)], "LibC.jar", ok=False)
        self.assertIn(b"-main-is", res.stderr)

    def test_negative_bad_entry_missing_fun_and_shape(self):
        bad_entry = [*APP[:-1], "start", "-main-is", "Other.start"]
        self.compile([*bad_entry, "-o", "BadEntry.jar", str(OTHER_HS)],
                     "BadEntry.jar", ok=False)
        self.compile([*APP, "-main-is", "Other.nope", "-o", "Nope.jar",
                      str(OTHER_HS)], "Nope.jar", ok=False)
        res = self.compile([*APP, "-main-is", "other.start", "-o", "Shape.jar",
                            str(OTHER_HS)], "Shape.jar", ok=False)
        self.assertIn(b"-main-is", res.stderr)


if __name__ == "__main__":
    unittest.main()
