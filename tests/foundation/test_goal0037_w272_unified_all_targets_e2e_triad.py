#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w273-s5b poisoned-PATH unified ``exe:ghc`` parity triad.
Regression: unified ``exe:ghc`` must compile one ``.hs`` program to
jvm/llvm/clr/wasmgc fully in-process (INV-COMP-007); any PATH-resolved
``ghc``/``javac``/``clang``/``python3``/``wasmtime``/``dotnet`` helper, or
PATH/JAVA_HOME dependence, would break or silently diverge.
Positive (+): same Hello.hs under a poison-only PATH (every fake tool
records itself and exits 127) byte-equals the clean-PATH artifact per
target, marker untouched; external verifiers pass (jvm: cached_javac
JarFile probe, llvm: opt -passes=verify + llvm-bcanalyzer, clr:
llvm-readobj PE headers, wasmgc: wasmtime compile).
Negative (-): bogus target, missing/corrupt .hs fail closed with empty
stdout under poison; truncated artifacts fail their external verifier.
"""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s, resolve_javac
ROOT = Path(__file__).resolve().parents[2]
MAIN = ROOT / "native-hs/ghcd/GhcdMain.hs"; CABAL = ROOT / "native-hs/ghcd/ghcd.cabal"
BIN = ROOT / ".build/w273-s5b/bin/ghc"; OBJ = ROOT / ".build/w273-s5b/obj"
FAST_GHC = "/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1/bin/ghc"
DIRS = ("ghcd", "codegen", "declscc", "mstg", "jstg", "clr", "llvm", "wasmgc")
STRICT = "-Wall -Werror -Wcompat -Wincomplete-uni-patterns -Wincomplete-record-updates -Widentities -Wredundant-constraints -Wmissing-export-lists -Wno-name-shadowing -Wno-identities".split()
SRC = "module Hello where\nentry = 42\n"
TARGETS = ("jvm", "llvm", "clr", "wasmgc")
MAGIC = {"jvm": b"PK\x03\x04", "llvm": b"BC\xc0\xde", "clr": b"MZ", "wasmgc": b"\x00asm"}
FAKES = ("ghc", "cabal", "javac", "java", "jar", "javap", "clang", "gcc", "opt", "llvm-bcanalyzer",
         "llvm-dis", "llvm-readobj", "wasmtime", "dotnet", "python3", "python", "ilverify", "monodis")
PROBE = "import java.io.File;import java.util.jar.JarFile;import java.util.Enumeration;import java.util.jar.JarEntry;\npublic class Probe{public static void main(String[]a)throws Exception{try(JarFile j=new JarFile(new File(a[0]))){Enumeration<JarEntry> e=j.entries();int n=0;while(e.hasMoreElements()){if(e.nextElement().getName().endsWith(\".class\"))n++;}System.out.println(\"classes=\"+n);if(n==0)System.exit(3);}}}\n"
def _run(cmd, env=None, inp=None, cwd=None):
    return subprocess.run(cmd, capture_output=True, timeout=900, input=inp, env=env, cwd=str(cwd or ROOT))
def _tool(name):
    for d in sorted(glob.glob("/nix/store/*-llvm-21*/bin")):
        if (Path(d) / name).is_file(): return str(Path(d) / name)
    return shutil.which(name) or (_ for _ in ()).throw(unittest.SkipTest(name))
def _wasmtime():
    if shutil.which("wasmtime"): return shutil.which("wasmtime")
    for c in sorted(glob.glob("/nix/store/*wasmtime*/bin/wasmtime")): return c
    raise unittest.SkipTest("no wasmtime")
def build():
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in (MAIN, CABAL)): return
    BIN.parent.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    ghc = FAST_GHC if Path(FAST_GHC).is_file() else shutil.which("ghc"); assert ghc, "no GHC 9.14"
    lib = BIN.parent.parent / "lib"
    if not lib.exists(): lib.symlink_to(_run([ghc, "--print-libdir"]).stdout.decode().strip())
    pkgs = [x for p in ("base", "bytestring", "containers", "directory", "filepath", "unix", "ghc", "ghc-boot") for x in ("-package", p)]
    cmd = [ghc, "--make", "-j2", "-O1", *STRICT, "-threaded", "-rtsopts", "-hide-all-packages", *pkgs,
           *[f"-i{ROOT / 'native-hs' / d}" for d in DIRS], str(MAIN), "-outputdir", str(OBJ), "-o", str(BIN)]
    r = _run(cmd, cwd=ROOT); assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode(errors="ignore")
class PoisonedPathAllTargetsTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        build(); cls.tmp = Path(tempfile.mkdtemp(prefix="w273-s5b-"))
        (cls.tmp / "Hello.hs").write_text(SRC, encoding="utf-8")
        cls.marker = cls.tmp / "poison-hit"; poison = cls.tmp / "poison"; poison.mkdir()
        for n in FAKES:
            f = poison / n; f.write_text(f"#!/bin/sh\necho {n} >> {cls.marker}\nexit 127\n"); f.chmod(0o755)
        cls.poison_env = dict(os.environ, PATH=str(poison)); cls.poison_env.pop("JAVA_HOME", None)
        cls.arts = {}
        for t in TARGETS:
            clean = _run([str(BIN), f"--target={t}", "Hello.hs"], cwd=cls.tmp)
            assert clean.returncode == 0, (t, clean.stderr[-2000:])
            pois = _run([str(BIN), f"--target={t}", "Hello.hs"], env=cls.poison_env, cwd=cls.tmp)
            assert pois.returncode == 0, (t, pois.stderr[-2000:])
            cls.arts[t] = (clean.stdout, pois.stdout)
    @classmethod
    def tearDownClass(cls): shutil.rmtree(cls.tmp, ignore_errors=True)
    def ok(self, cmd, env=None, cwd=None):
        p = _run(cmd, env=env, cwd=cwd or self.tmp); self.assertEqual(p.returncode, 0, p.stderr[-2000:]); return p
    def refused_poison(self, args):
        p = _run([str(BIN), *args], env=self.poison_env, cwd=self.tmp)
        self.assertNotEqual(p.returncode, 0, args); self.assertEqual(p.stdout, b"", args)
    def test_regression_no_subprocess_seam_and_probes_under_poison(self):
        text = MAIN.read_text(encoding="utf-8")
        for bad in ("System.Process", "rawSystem", "readProcess", "findExecutable", "createProcess"):
            self.assertNotIn(bad, text, bad)
        for needle in ("isTargetCompileArgs", "targetCompileMain", "compileModulesToTargets", "lowerHsSources"):
            self.assertIn(needle, text, needle)
        self.assertIn("executable ghc", CABAL.read_text(encoding="utf-8"))
        for flag in ("-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"):
            self.assertIn(flag, CABAL.read_text(encoding="utf-8"), flag)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertIn(b"ghc", _run([str(BIN), "--version"], env=self.poison_env, cwd=self.tmp).stdout)
        self.assertIn(b"pong", _run([str(BIN), "--daemon"], env=self.poison_env, inp=b"ping\nquit\n", cwd=self.tmp).stdout)
    def test_positive_poison_parity_and_external_verifiers(self):
        self.assertFalse(self.marker.exists(), self.marker.read_text(errors="ignore") if self.marker.exists() else "")
        for t, (clean, pois) in self.arts.items():
            self.assertEqual(pois, clean, t); self.assertTrue(clean.startswith(MAGIC[t]), t); self.assertGreater(len(clean), 16, t)
            out = self.tmp / f"Hello.{t}.out"; self.ok([str(BIN), f"--target={t}", "-o", str(out), "Hello.hs"], env=self.poison_env)
            self.assertEqual(out.read_bytes(), clean, t)
        self.assertFalse(self.marker.exists())
        d = self.tmp / "verify"; d.mkdir(exist_ok=True)
        jar = d / "hello.jar"; jar.write_bytes(self.arts["jvm"][0])
        bc = d / "hello.bc"; bc.write_bytes(self.arts["llvm"][0])
        dll = d / "hello.dll"; dll.write_bytes(self.arts["clr"][0])
        wasm = d / "hello.wasm"; wasm.write_bytes(self.arts["wasmgc"][0])
        try: javac = resolve_javac()
        except FileNotFoundError: self.skipTest("javac unavailable for jar probe")
        src = d / "Probe.java"; src.write_text(PROBE, encoding="utf-8")
        classes = cached_javac([src], javac_bin=javac)
        p = _run([str(Path(javac).parent / "java"), "-cp", str(classes), "Probe", str(jar)], cwd=d)
        self.assertEqual(p.returncode, 0, p.stderr[-1000:]); self.assertIn(b"classes=", p.stdout)
        self.ok([_tool("opt"), "-passes=verify", "-disable-output", str(bc)], cwd=d)
        self.ok([_tool("llvm-bcanalyzer"), str(bc)], cwd=d)
        self.ok([_tool("llvm-readobj"), "--file-headers", str(dll)], cwd=d)
        self.ok([_wasmtime(), "compile", "-W", "gc=y,function-references=y,tail-call=y", "-o", str(d / "hello.cwasm"), str(wasm)], cwd=d)
    def test_negative_fail_closed_and_truncated_verifiers(self):
        (self.tmp / "Bad.hs").write_text("module Bad where\nentry = (\n", encoding="utf-8")
        for args in (["--target=bogus", "Hello.hs"], ["--target=jvm", "Missing.hs"], ["--target=llvm", "Bad.hs"]):
            with self.subTest(args=args): self.refused_poison(args)
        self.assertFalse(self.marker.exists())
        d = self.tmp / "negverify"; d.mkdir(exist_ok=True)
        trunc = {"jvm": ("x.jar", self.arts["jvm"][0][:4]), "llvm": ("x.bc", self.arts["llvm"][0][:4]),
                 "clr": ("x.dll", self.arts["clr"][0][:8]), "wasmgc": ("x.wasm", self.arts["wasmgc"][0][:4])}
        for t, (name, data) in trunc.items(): (d / name).write_bytes(data)
        javac = resolve_javac(); src = d / "Probe.java"; src.write_text(PROBE, encoding="utf-8")
        classes = cached_javac([src], javac_bin=javac)
        self.assertNotEqual(_run([str(Path(javac).parent / "java"), "-cp", str(classes), "Probe", str(d / "x.jar")], cwd=d).returncode, 0)
        self.assertNotEqual(_run([_tool("opt"), "-passes=verify", "-disable-output", str(d / "x.bc")], cwd=d).returncode, 0)
        self.assertNotEqual(_run([_tool("llvm-readobj"), "--file-headers", str(d / "x.dll")], cwd=d).returncode, 0)
        self.assertNotEqual(_run([_wasmtime(), "compile", "-W", "gc=y,function-references=y,tail-call=y", "-o", str(d / "x.cwasm"), str(d / "x.wasm")], cwd=d).returncode, 0)
if __name__ == "__main__":
    unittest.main()
