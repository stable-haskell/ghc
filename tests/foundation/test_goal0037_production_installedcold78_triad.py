#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 installedcold78 triad: cold installed compile + tamper refusal.
Regression/positive: ``mk/goal0037-install.mk install-unified`` (real
exe:ghc, real pinned libdir, real assets via opt-in ``GHC_JVM_*`` env)
into a temp prefix; from a ``.hs`` outside the source tree, installed
``bin/ghc`` compiles a working jar in a cold child env built from
scratch (no ``GHC_JVM_*``/producer keys/repo path, empty temp HOME,
PATH headed by python/ghc/java/javac/make shims recording hits) and
absolute-JDK ``java -Xverify:all`` runs exact ``Hello JVM!`` (also via
``--make`` with absolute source). Negative: tampering boot.jar, bcprov
bytes, JarMain.class (magic/missing), native.json, licenses, or the
lib symlink is refused before any output, asset named, no jar/hit.
Temp writes only; missing opt-in artifacts skip, never fake a pass.
"""
from __future__ import annotations
import hashlib, json, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
EXE = Path(os.environ.get("GHC_JVM_EXE_GHC", ROOT / ".build/goal0037/stage1/ghc"))
LIBDIR = Path(os.environ.get("GHC_JVM_GHC_LIBDIR", ROOT / ".build/goal0037/stage1/lib/ghc-9.14.1/lib"))
BOOT = Path(os.environ.get("GHC_JVM_PRODUCTION_BOOT_JAR", ROOT / ".build/boot-archive/boot-archive.jar"))
ASSETS = {k: os.environ.get(k, "") for k in ("GHC_JVM_RTS_CLASSES", "GHC_JVM_BCPROV_JAR", "GHC_JVM_NATIVE_DIR", "GHC_JVM_LICENSES_DIR")}
HELLO = 'module Main (main) where\nimport System.IO (IO, putStr)\nmain :: IO ()\nmain = putStr "Hello JVM!"\n'
ENTRY = "META-INF/ghcjvm/entry.json"
POISON = ("python", "python3", "ghc", "ghc-jvm-frontend", "java", "javac", "make")
def find_jdk_bin():
    jh = Path(os.environ.get("JAVA_HOME", "")); found = shutil.which("java")
    return jh / "bin" if (jh / "bin/java").is_file() else (Path(found).parent if found else Path(""))
class InstalledCompilerFixture(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for path, tag in ((EXE, "GHC_JVM_EXE_GHC"), (BOOT, "boot jar"), (LIBDIR, "GHC_JVM_GHC_LIBDIR")):
            if not path.exists(): raise unittest.SkipTest(f"missing {tag}: {path}")
        for var, val in ASSETS.items():
            if not val: raise unittest.SkipTest(f"missing {var} env asset")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "java").is_file(): raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="g37-instcold78-"); cls.addClassCleanup(tmp.cleanup)
        cls.cwd = Path(tmp.name).resolve(); cls.shims = cls.cwd / "shims"; cls.shims.mkdir(); cls.hits = cls.cwd / "hits"
        for name in POISON:
            stub = cls.shims / name
            stub.write_text(f"#!/bin/sh\necho {name} >> {cls.hits}\nexit 99\n", encoding="utf-8"); stub.chmod(0o700)
        cls.prefix = cls.cwd / "inst all78"
        env = dict(os.environ, EXE_GHC=str(EXE), GHC_LIBDIR=str(LIBDIR), GHC_JVM_GHC_LIBDIR=str(LIBDIR),
                   GHC_JVM_PRODUCTION_BOOT_JAR=str(BOOT), **ASSETS); env.pop("BUILD_ROOT", None)
        res = subprocess.run(["make", "-f", str(ROOT / "mk/goal0037-install.mk"), "install-unified", f"PREFIX={cls.prefix}"],
                             cwd=str(ROOT), env=env, capture_output=True, text=True, timeout=600)
        if res.returncode != 0: raise AssertionError(res.stdout[-1000:] + res.stderr[-1000:])
        cls.ghc = cls.prefix / "bin/ghc"; cls.libexec = cls.prefix / "libexec/ghc-jvm"
        coldir = cls.cwd / "cold home"; coldir.mkdir()
        # Cold child built from scratch: nothing inherited, no repo env.
        cls.child = {"PATH": f"{cls.shims}:/usr/bin:/bin", "JAVA_HOME": str(cls.jdk.parent),
                     "HOME": str(coldir), "TMPDIR": str(cls.cwd), "LANG": "C", "LC_ALL": "C"}
    def workdir(self, name):
        d = self.cwd / name; d.mkdir(parents=True, exist_ok=True)
        (d / "Hello.hs").write_text(HELLO, encoding="utf-8"); return d
    def compile(self, ghc, args, out, land, ok=True):
        if self.hits.exists(): self.hits.unlink()
        target = land / out
        if target.exists(): target.unlink()
        res = subprocess.run([str(ghc), *args], cwd=land, timeout=900, capture_output=True, env=self.child)
        self.assertFalse(self.hits.exists(), f"poisoned tool: {self.hits.read_text() if self.hits.exists() else ''}")
        self.assertEqual(res.returncode == 0, ok, res.stderr[-2000:])
        if ok: self.assertTrue(target.is_file() and target.stat().st_size > 0)
        else: self.assertEqual(list(land.rglob("*.jar")), [], "refused compile left a jar")
        return res
    def run_jar(self, jar, *args):
        cmd = [str(self.jdk / "java"), "-Xverify:all", "-Xmx256m", "--enable-native-access=ALL-UNNAMED",
               f"-Djava.io.tmpdir={self.cwd}", "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData", "-jar", str(jar), *args]
        return self.run_program(cmd)
    @classmethod
    def differential_tools(cls):
        """Return the native oracle and both JDK 25 executables for paired checks."""
        native = Path(os.environ.get("GHC_JVM_NATIVE_GHC") or os.environ.get("PINNED_GHC", ""))
        if not native.is_file():
            raise unittest.SkipTest("set PINNED_GHC to the native compiler")

        def java(key, vendor, default_home):
            override = os.environ.get(f"GHC_JVM_{key}_JAVA")
            home = os.environ.get(f"GHC_JVM_{key}_HOME") or os.environ.get(default_home)
            if not override and not home:
                raise unittest.SkipTest(f"set {default_home} for {vendor}")
            exe = Path(override) if override else Path(home) / "bin/java"
            if not exe.is_absolute() or not exe.is_file():
                raise AssertionError(f"invalid {vendor} executable {exe}")
            probe = subprocess.run([str(exe), "-version"], timeout=20,
                                   stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
            if (probe.returncode or vendor.encode() not in probe.stdout
                    or b'version "25.' not in probe.stdout):
                raise AssertionError(f"expected {vendor} 25 at {exe}, got {probe.stdout[:256]!r}")
            return exe

        return (native, java("TEMURIN", "Temurin", "JAVA_HOME"),
                java("GRAAL", "GraalVM", "GRAALVM_HOME"))

    def run_program(self, cmd):
        if sys.platform == "darwin":
            policy = ('(version 1)(allow default)(deny network*)(deny file-write*)'
                      f'(allow file-write* (subpath "{self.cwd}") (literal "/dev/null"))(deny file-read* (subpath "/Users"))')
            cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
        return subprocess.run(cmd, cwd=self.cwd, timeout=120, capture_output=True, env=self.child)
    def assert_jar(self, jar):
        with zipfile.ZipFile(jar) as z: names, entry = z.namelist(), json.loads(z.read(ENTRY))
        self.assertIn("hs/main/Main.class", names)
        self.assertFalse(any(n.startswith("bridge/") or "frontend" in n for n in names), names[:20])
        self.assertEqual(entry["declaring_module"], "Main")
        self.assertEqual((entry["entry"]["module"], entry["entry"]["name"]), (":Main", "main"))
        res = self.run_jar(jar); self.assertEqual((res.returncode, res.stdout, res.stderr), (0, b"Hello JVM!", b""))
    def assert_cold(self, land):
        self.assertFalse(any(k.startswith("GHC_JVM_") for k in self.child), sorted(self.child))
        self.assertFalse(any(k in self.child for k in ("EXE_GHC", "GHC_LIBDIR", "BOOT_ARCHIVE_JAR", "BUILD_ROOT")))
        self.assertFalse(any(str(ROOT) in v for v in self.child.values()), self.child)
        self.assertNotEqual(self.child["HOME"], os.path.expanduser("~"))
        src = (land / "Hello.hs").resolve(); inside = False
        try: src.relative_to(ROOT.resolve()); inside = True
        except ValueError: pass
        self.assertFalse(inside, f"source inside source tree: {src}")

class InstalledCold78Triad(InstalledCompilerFixture):
    def test_regression_cold_single_file_outside_tree(self):
        self.assertTrue(self.ghc.is_file() and not self.ghc.is_symlink())
        self.assertEqual(self.ghc.read_bytes(), EXE.read_bytes())
        self.assertEqual((self.libexec / "boot.jar").read_bytes(), BOOT.read_bytes())
        for rel in ("lib/settings", "rts-classes/ghcjvm/rts/JarMain.class", "deps/bcprov-jdk18on-1.83.jar", "nativedir/native.json"):
            self.assertTrue((self.libexec / rel).is_file(), rel)
        self.assertTrue(any(p.is_file() for p in (self.libexec / "licenses").rglob("*")))
        land = self.workdir("single"); self.assert_cold(land)
        self.compile(self.ghc, ["--target=jvm", "Hello.hs", "-o", "Hello.jar"], "Hello.jar", land)
        self.assert_jar(land / "Hello.jar")
    def test_positive_cold_make_absolute_source(self):
        land = self.workdir("make"); self.assert_cold(land)
        self.compile(self.ghc, ["--make", "--target=jvm", str(land / "Hello.hs"), "-o", "HelloMake.jar"], "HelloMake.jar", land)
        self.assert_jar(land / "HelloMake.jar")
    def test_negative_tampered_installed_assets_refused_early(self):
        def flip_bcprov(r):
            p = r / "deps/bcprov-jdk18on-1.83.jar"; b = bytearray(p.read_bytes()); b[-1] ^= 0xFF; p.write_bytes(bytes(b))
        def corrupt_boot(r): (r / "boot.jar").write_bytes(b"corrupt-not-a-jar\n")
        def corrupt_class(r): (r / "rts-classes/ghcjvm/rts/JarMain.class").write_bytes(b"BADD0FFE-not-a-class\n")
        def missing_class(r): (r / "rts-classes/ghcjvm/rts/JarMain.class").unlink()
        def missing_native(r): (r / "nativedir/native.json").unlink()
        def empty_licenses(r): shutil.rmtree(r / "licenses"); (r / "licenses").mkdir()
        def empty_lib(r):
            e = self.cwd / "empty-libdir"; e.mkdir(exist_ok=True)
            (r / "lib").unlink(); (r / "lib").symlink_to(e, target_is_directory=True)
        cases = [("bcprov-flip", flip_bcprov, b"bcprov"), ("boot-corrupt", corrupt_boot, b"boot"),
                 ("class-magic", corrupt_class, b"class header"), ("class-missing", missing_class, b"jarmain"),
                 ("native-missing", missing_native, b"native"), ("licenses-empty", empty_licenses, b"licenses"),
                 ("lib-empty", empty_lib, b"settings")]
        # Never accumulate full prefixes across tamper cases. On APFS use
        # file clones so even an in-place corruption has a private inode.
        def snapshot():
            return [(str(p.relative_to(self.prefix)), os.readlink(p) if p.is_symlink()
                     else hashlib.sha256(p.read_bytes()).digest())
                    for p in sorted(self.prefix.rglob("*")) if p.is_symlink() or p.is_file()]
        clean = snapshot()
        for tag, tamper, needle in cases:
            with tempfile.TemporaryDirectory(dir=self.cwd) as scratch, self.subTest(tag=tag):
                bad = Path(scratch) / f"{tag} prefix"
                if sys.platform == "darwin":
                    clone = subprocess.run(["/bin/cp", "-Rc", self.prefix, bad], timeout=120,
                                           capture_output=True)
                    if clone.returncode and bad.exists():
                        shutil.rmtree(bad)
                if not bad.exists():
                    shutil.copytree(self.prefix, bad, symlinks=True)
                tamper(bad / "libexec/ghc-jvm"); land = self.workdir(tag)
                res = self.compile(bad / "bin/ghc", ["--target=jvm", "Hello.hs", "-o", "Bad.jar"], "Bad.jar", land, ok=False)
                self.assertIn(needle, res.stderr.lower(), res.stderr[-1000:])
            self.assertFalse(Path(scratch).exists())
        self.assertEqual(clean, snapshot())
if __name__ == "__main__":
    unittest.main()
