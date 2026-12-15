#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (legacyinstall70): `make jar-hello` production lane.
Regression: canonical Hello (Main.main, "Hello JVM!") via unified
exe:ghc (`--target=jvm --rts-abi=production --boot-jar --entry main`)
is byte-exact under `java -jar`; no Java lane/frontend/python shims hit.
Positive: OPT=O0, FIXTURE=exit7 (status 7, silent), FIXTURE=othermain
MAIN_IS=Other.start (-main-is + --entry main, declaring_module Other,
"Other start!"), space-bearing fixture/output paths as single argv.
Negative: bad/misplaced MAIN_IS, traversal/flag FIXTURE/dir/JAR_OUT,
bogus FIXTURE, missing JAR_OUT, absent explicit exe:ghc fail closed
writing no jar (preexisting outputs preserved). Temp-dir writes only.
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
ASSETS = {k: os.environ.get(k, "") for k in ("GHC_JVM_RTS_CLASSES", "GHC_JVM_BCPROV_JAR", "GHC_JVM_NATIVE_DIR", "GHC_JVM_LICENSES_DIR")}
HELLO_FIXTURE = ROOT / "tests/e2e/fixtures/jarhello/hello/HelloMain.hs"
ENTRY = "META-INF/ghcjvm/entry.json"
class ProductionJarHello70TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        need = [(EXE, "GHC_JVM_EXE_GHC"), (BOOT, "GHC_JVM_PRODUCTION_BOOT_JAR"),
                (LIBDIR, "GHC_JVM_GHC_LIBDIR"), (HELLO_FIXTURE, "jarhello fixture")]
        for path, tag in need:
            if not path.exists():
                raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        for var, val in ASSETS.items():
            if not val:
                raise unittest.SkipTest(f"missing {var} env asset")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "java").is_file():
            raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="g37-jarhello70-")
        cls.addClassCleanup(tmp.cleanup)
        cls.cwd = Path(tmp.name).resolve()
        (cls.cwd / "shims").mkdir()
        for name in ("python", "python3", "javac", "ghc"):
            stub = cls.cwd / "shims" / name
            stub.write_text(f"#!/bin/sh\necho hit >> {cls.cwd}/hits\nexit 99\n", encoding="utf-8")
            stub.chmod(0o700)
        cls.env = dict(os.environ, PATH=f"{cls.cwd/'shims'}:{os.environ['PATH']}",
                       JAVA_HOME=str(cls.jdk.parent), GHC_JVM_EXE_GHC=str(EXE),
                       GHC_JVM_GHC_LIBDIR=str(LIBDIR), GHC_JVM_PRODUCTION_BOOT_JAR=str(BOOT), **ASSETS)
        cls.make(["jar-hello", f"JAR_OUT={cls.cwd/'Hello.jar'}", f"BUILD_ROOT={cls.cwd/'build'}"])
    @classmethod
    def make(cls, args, ok=True, env_extra=None):
        res = subprocess.run(["make", *args], cwd=ROOT, timeout=900, capture_output=True,
                             env=dict(cls.env, **(env_extra or {})))
        hits = cls.cwd / "hits"
        if hits.exists():
            hits.unlink()
            raise AssertionError(f"external tool invoked: {res.stdout[:500]}")
        if (res.returncode == 0) != ok:
            raise AssertionError(res.stdout[-1000:] + res.stderr[-1000:])
        return res
    def jar(self, out, extra=(), ok=True):
        out = Path(out)
        if out.exists():
            out.unlink()
        res = self.make(["jar-hello", f"JAR_OUT={out}", f"BUILD_ROOT={self.cwd/'build'}", *extra], ok=ok)
        if ok:
            self.assertTrue(out.is_file() and out.stat().st_size > 0, str(out))
        else:
            self.assertFalse(out.exists(), f"refused compile wrote {out}")
        return res
    def entry_of(self, jar_path):
        with zipfile.ZipFile(jar_path) as jar:
            return json.loads(jar.read(ENTRY)), jar.namelist()
    def run_jar(self, jar, *, options=(), timer_env=None):
        cmd = [str(self.jdk/"java"), "-Xverify:all", "-Xmx256m", "--enable-native-access=ALL-UNNAMED",
               f"-Djava.io.tmpdir={self.cwd}", "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData", *options, "-jar", str(jar)]
        if sys.platform == "darwin":
            policy = ('(version 1)(allow default)(deny network*)(deny file-write*)'
                      f'(allow file-write* (subpath "{self.cwd}") (literal "/dev/null"))(deny file-read* (subpath "/Users"))')
            cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
        env = os.environ.copy()
        if timer_env is not None:
            env["GHC_JVM_INNER_TIMER_STDERR"] = timer_env
        return subprocess.run(cmd, cwd=self.cwd, timeout=120, capture_output=True, env=env)

    def test_inner_timer_survives_packaged_reexec(self):
        # Regression: System.exit skipped the finally block and the
        # replacement JVM lost the opt-in. Check the complete stderr.
        for options, gate in [(("-Dghcjvm.innerTimer=true",), "0"), ((), "1")]:
            with self.subTest(options=options, env=gate):
                res = self.run_jar(self.cwd/"Hello.jar", options=options, timer_env=gate)
                self.assertEqual((res.returncode, res.stdout), (0, b"Hello JVM!"))
                self.assertRegex(res.stderr, rb"\ANOFIB_INNER_NS=[1-9][0-9]*\n\Z")
        quiet = self.run_jar(self.cwd/"Hello.jar", options=("-Dghcjvm.innerTimer=no",), timer_env="0")
        self.assertEqual((quiet.returncode, quiet.stdout, quiet.stderr), (0, b"Hello JVM!", b""))


    def test_regression_canonical_hello_byte_exact(self):
        entry, names = self.entry_of(self.cwd / "Hello.jar")
        self.assertIn("hs/main/Main.class", names)
        self.assertFalse(any(n.startswith("bridge/") for n in names), names[:20])
        self.assertEqual(entry["declaring_module"], "Main")
        self.assertEqual(entry["entry"]["name"], "main")
        res = self.run_jar(self.cwd / "Hello.jar")
        self.assertEqual((res.returncode, res.stdout, res.stderr), (0, b"Hello JVM!", b""))
    def test_positive_opt_o0_exit7_othermain_and_space_paths(self):
        self.jar(self.cwd/"HelloO0.jar", extra=("OPT=O0",))
        res = self.run_jar(self.cwd/"HelloO0.jar")
        self.assertEqual((res.returncode, res.stdout), (0, b"Hello JVM!"))
        self.jar(self.cwd/"Exit7.jar", extra=("FIXTURE=exit7",))
        res = self.run_jar(self.cwd/"Exit7.jar")
        self.assertEqual((res.returncode, res.stdout), (7, b""))
        timed = self.run_jar(self.cwd/"Exit7.jar", options=("-Dghcjvm.innerTimer=true",), timer_env="0")
        self.assertEqual((timed.returncode, timed.stdout), (7, b""))
        self.assertRegex(timed.stderr, rb"\ANOFIB_INNER_NS=[1-9][0-9]*\n\Z")
        other = self.cwd/"Other.jar"
        self.jar(other, extra=("FIXTURE=othermain", "MAIN_IS=Other.start"))
        entry, _ = self.entry_of(other)
        self.assertEqual(entry["declaring_module"], "Other")
        self.assertEqual(entry["entry"], {"entity": "binding", "unit": "main", "module": ":Main", "ns": "v", "name": "main"})
        res = self.run_jar(other)
        self.assertEqual((res.returncode, res.stdout, res.stderr), (0, b"Other start!", b""))
        fixdir = self.cwd/"fix dir"; fixdir.mkdir()
        shutil.copy(HELLO_FIXTURE, fixdir/"HelloMain.hs")
        outdir = self.cwd/"out dir"; outdir.mkdir()
        spaced = outdir/"Hello Jar.jar"
        self.jar(spaced, extra=(f"JARHELLO_FIXTURE_DIR={fixdir}",))
        res = self.run_jar(spaced)
        self.assertEqual((res.returncode, res.stdout), (0, b"Hello JVM!"))
    def test_negative_invalid_flags_traversal_stale_and_absent_exe(self):
        cases = [
            (("FIXTURE=othermain", "MAIN_IS=Main.main"), b"MAIN_IS must be Other.start"),
            (("FIXTURE=othermain", "MAIN_IS=-o/tmp/evil"), b"MAIN_IS must be Other.start"),
            (("MAIN_IS=Other.start",), b"MAIN_IS is only valid with FIXTURE=othermain"),
            (("FIXTURE=../hello",), b"FIXTURE="), (("FIXTURE=hello/x",), b"FIXTURE="),
            (("FIXTURE=-o/tmp/x",), b"FIXTURE="),
            ((f"JARHELLO_FIXTURE_DIR={self.cwd}/../outside",), b"must not traverse"),
            (("FIXTURE=nope70",), b"missing fixture dir"),
        ]
        for i, (extra, needle) in enumerate(cases):
            self.assertIn(needle, self.jar(self.cwd/f"Neg{i}.jar", extra=extra, ok=False).stderr, extra)
        res = self.make(["jar-hello", "JAR_OUT=-evil.jar", f"BUILD_ROOT={self.cwd/'build'}"], ok=False)
        self.assertIn(b"JAR_OUT must not be flag-like", res.stderr)
        self.assertIn(b"JAR_OUT", self.make(["jar-hello"], ok=False).stderr)
        stale = self.cwd/"Stale.jar"; stale.write_bytes(b"stale")
        res = self.make(["jar-hello", f"JAR_OUT={stale}", f"BUILD_ROOT={self.cwd/'build'}", "FIXTURE=othermain", "MAIN_IS=Main.main"], ok=False)
        self.assertIn(b"MAIN_IS", res.stderr)
        self.assertEqual(stale.read_bytes(), b"stale", "failed build changed an existing output")
        absent = self.cwd/"Absent.jar"
        res = self.make(["jar-hello", f"JAR_OUT={absent}", f"BUILD_ROOT={self.cwd/'build'}"], ok=False, env_extra={"GHC_JVM_EXE_GHC": str(self.cwd/"missing-ghc")})
        self.assertIn(b"explicit exe:ghc", res.stderr)
        self.assertIn(b"not executable", res.stderr)
        self.assertFalse(absent.exists())
if __name__ == "__main__":
    unittest.main()
