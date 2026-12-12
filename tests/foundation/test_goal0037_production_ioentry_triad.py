#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (ioentry34): real .hs IO entry through the production ABI.

Compile two real Haskell IO actions via the production boot index.
Pass --boot-jar boot.jar to both exe:ghc and ghcjvm.rts.Main. Only
the RTS and the loader probe are on the JVM classpath. Check stdout,
64-bit bounds, missing entry refusal and a source type error.
"""
from __future__ import annotations
import hashlib, json, os, platform, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
try:
    from .test_goal0037_w300_linkabi_production_triad import EXE, LIBDIR, PROBE, RTS, find_jdk_bin
except ImportError:
    from test_goal0037_w300_linkabi_production_triad import EXE, LIBDIR, PROBE, RTS, find_jdk_bin
BOOT = Path(os.environ.get("GHC_JVM_PRODUCTION_BOOT_JAR", ""))
MAIN_HS = """module Main where
main :: IO ()
main = putStrLn "ioentry34-ok"
"""
SECOND_HS = """module Second where
run :: IO ()
run = print (maxBound :: Int) >> print (minBound :: Int)
"""
MAX, MIN = (1 << 63) - 1, -(1 << 63)

class ProductionIoEntryTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for path, tag in ((EXE, "GHC_JVM_EXE_GHC"), (RTS, "GHC_JVM_RTS_JAR"), (BOOT, "GHC_JVM_PRODUCTION_BOOT_JAR")):
            if not path.is_file():
                raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        native = Path(os.environ.get("GHC_JVM_NATIVE_DIR", ""))
        index = native / "native.json"
        if not index.is_file():
            raise unittest.SkipTest("GHC_JVM_NATIVE_DIR with native.json is required")
        layout = "darwin64" if sys.platform == "darwin" else "linux-" + platform.machine()
        ext = ".dylib" if sys.platform == "darwin" else ".so"
        relative = f"native/{layout}/libposixsignal{ext}"
        [row] = [asset for asset in json.loads(index.read_bytes())["assets"]
                 if asset["role"] == "signal" and asset["path"] == relative]
        payload = (native / relative).read_bytes()
        if hashlib.sha256(payload).hexdigest() != row["sha256"]:
            raise AssertionError("signal library hash mismatch")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "java").is_file() or not (cls.jdk / "javac").is_file():
            raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="g37-ioentry34-")
        cls.addClassCleanup(tmp.cleanup)
        cls.cwd = Path(tmp.name).resolve()
        cls.signal_lib = cls.cwd / ("libposixsignal" + ext)
        cls.signal_lib.write_bytes(payload)
        for src, dst in ((RTS, "rts.jar"), (BOOT, "boot.jar")):
            shutil.copyfile(src, cls.cwd / dst)
        (cls.cwd / "Main.hs").write_text(MAIN_HS, encoding="utf-8")
        (cls.cwd / "Second.hs").write_text(SECOND_HS, encoding="utf-8")
        (cls.cwd / "LoaderProbe.java").write_text(PROBE, encoding="utf-8")
        subprocess.run([str(cls.jdk / "javac"), "-cp", "rts.jar", "LoaderProbe.java"],
                       cwd=cls.cwd, check=True, timeout=60, capture_output=True)
        cls.shims = cls.cwd / "shims"
        cls.shims.mkdir()
        for name in ("java", "javac", "ghc", "python", "python3"):
            stub = cls.shims / name
            stub.write_text("#!/bin/sh\necho hit >> hits\nexit 99\n", encoding="utf-8")
            stub.chmod(0o700)
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}",
                       BOOT_ARCHIVE_JAR=str(BOOT), GHC_JVM_PRODUCTION_BOOT_JAR=str(BOOT))
        if LIBDIR.is_dir():
            cls.env["GHC_JVM_GHC_LIBDIR"] = str(LIBDIR)
        self = cls()
        self.compile("Main.hs", out="app.jar")
        with zipfile.ZipFile(cls.cwd / "app.jar") as jar:
            names = jar.namelist()
            self.assertEqual(sorted(n for n in names if n.endswith(".class")),
                             ["hs/main/Main.class"])
            self.assertFalse(any(n.startswith("bridge/") for n in names), names)
            self.assertNotIn(b"bridge/rt/", jar.read("hs/main/Main.class"))
        self.assertIn("LOADER-OK hs/main/Main", self.java("LoaderProbe", "app.jar", "hs/main/Main"))

    def compile(self, *inputs, ok=True, out="app.jar"):
        target = self.cwd / out
        if target.exists():
            target.unlink()
        res = subprocess.run([str(EXE), "--target=jvm", "--rts-abi=production",
                              "--boot-archive", "--boot-jar", "boot.jar", "-o", out, *inputs],
                             cwd=self.cwd, timeout=300, capture_output=True, env=self.env)
        self.assertFalse((self.cwd / "hits").exists(), "external tool invoked")
        self.assertEqual(res.returncode == 0, ok, res.stderr[:2000])
        if not ok:
            self.assertEqual(b"", res.stdout)
            self.assertFalse(target.exists(), "refused compile wrote a jar")
        return res

    def java(self, *args):
        res = self.raw_java(*args)
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr[:2000])
        return res.stdout.decode()

    def raw_java(self, *args):
        cmd = [str(self.jdk / "java"), "-Xverify:all", "-Xmx256m",
               "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData",
               "--enable-native-access=ALL-UNNAMED", "-Xrs",
               f"-Dghcjvm.posi.lib={self.signal_lib}", "-cp", "rts.jar:.", *args]
        if sys.platform == "darwin":
            policy = ('(version 1)(allow default)(deny network*)(deny file-write*)'
                      f'(allow file-write* (subpath "{self.cwd}") (literal "/dev/null"))'
                      '(deny file-read* (subpath "/Users"))')
            cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
        return subprocess.run(cmd, cwd=self.cwd, timeout=120, capture_output=True)

    def io(self, jar, entry):
        return self.raw_java("ghcjvm.rts.Main", "--profile", "native", "--boot-jar",
                             "boot.jar", "--io", jar, entry)

    def test_negative_pure_profile_refuses_libc_write(self):
        res = self.raw_java("ghcjvm.rts.Main", "--profile", "pure", "--boot-jar",
                            "boot.jar", "--io", "app.jar", "Main.main")
        self.assertEqual(res.returncode, 4, res.stderr[:2000])
        self.assertEqual(res.stdout, b"")
        self.assertIn(b"PosixFdOps write requires the native profile", res.stderr)

    def test_regression_main_putstrln_exact_stdout(self):
        res = self.io("app.jar", "Main.main")
        self.assertEqual(res.returncode, 0, res.stderr[:2000])
        self.assertEqual(res.stdout, b"ioentry34-ok\n")

    def test_positive_second_module_prints_int64_bounds(self):
        self.compile("Second.hs", out="second.jar")
        self.assertIn("LOADER-OK hs/main/Second",
                      self.java("LoaderProbe", "second.jar", "hs/main/Second"))
        res = self.io("second.jar", "Second.run")
        self.assertEqual(res.returncode, 0, res.stderr[:2000])
        self.assertEqual(res.stdout, f"{MAX}\n{MIN}\n".encode())

    def test_negative_unknown_entry_and_illtyped_main(self):
        res = self.io("app.jar", "Main.nope")
        self.assertEqual(res.returncode, 3, res.stdout + res.stderr[:2000])
        self.assertEqual(res.stdout, b"")
        self.assertIn(b"link refused", res.stderr)
        bad = self.cwd / "BadMain.hs"
        bad.write_text(MAIN_HS.replace("module Main", "module BadMain")
                       .replace('putStrLn "ioentry34-ok"', "putStrLn (42 :: Int)"),
                       encoding="utf-8")
        self.compile("BadMain.hs", ok=False, out="bad.jar")

if __name__ == "__main__":
    unittest.main()
