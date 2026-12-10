#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (w274-s9d): FfiNative safe/unsafe C downcall triad.
Regression: static ccall sites (safe sqrt, unsafe pow) lowered to the
verified zero stub, so the entry printed 0 instead of 1036. Positive:
admitted libm static-ccall shapes (safe+unsafe) lower in-process via
InTreeMstgPipeline, run under -Xverify:all matching native GHC, and
every class is classified by Loader.check. Negative: unknown symbol,
dynamic and capi shapes fail closed at link time with no jar."""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w274-s9d", ROOT / ".build/w274-s9d/driver", ROOT / ".build/w274-s9d/obj"
OWNED = [ROOT / "native-hs/mstg/InTreeMstgPipeline.hs"]
LIB = """module Lib where
import System.IO.Unsafe (unsafePerformIO)
foreign import ccall safe "sqrt" c_sqrt :: Double -> IO Double
foreign import ccall unsafe "pow" c_pow :: Double -> Double -> IO Double
{-# NOINLINE entry #-}
entry :: Int
entry = unsafePerformIO $ do
  s <- c_sqrt 144.0; p <- c_pow 2.0 10.0
  pure ((if s == 12.0 then 12 else 0) + (if p == 1024.0 then 1024 else 0))
"""
BAD = """{-# LANGUAGE ForeignFunctionInterface, CApiFFI #-}
module Lib where
import System.IO.Unsafe (unsafePerformIO)
import Foreign.Ptr (FunPtr, nullFunPtr)
%s
{-# NOINLINE entry #-}
entry :: Int
entry = unsafePerformIO $ do r <- c_bad %s; pure (if r == 12.0 then 12 else 0)
"""
BAD_CASES = {
  "unknown": ('foreign import ccall safe "no_such_libm_xyz" c_bad :: Double -> IO Double', "144.0"),
  "capi": ('foreign import capi "math.h sqrt" c_bad :: Double -> IO Double', "144.0"),
  "dynamic": ('foreign import ccall "dynamic" c_bad :: FunPtr (Double -> IO Double) -> Double -> IO Double', "nullFunPtr 144.0"),
}
MAIN = "module Main where\nimport Lib (entry)\nmain :: IO ()\nmain = print entry\n"
PROBE = """import ghcjvm.rts.Loader; import java.util.zip.ZipFile;
public class LoaderProbe {
  public static void main(String[] a) throws Exception {
    int ok = 0, rej = 0;
    try (ZipFile zf = new ZipFile(a[0])) { var es = zf.entries();
      while (es.hasMoreElements()) { var e = es.nextElement();
        if (!e.getName().endsWith(".class")) { continue; }
        String in = e.getName().substring(0, e.getName().length() - 6);
        try { Loader.check(in, in, zf.getInputStream(e).readAllBytes()); ok++; }
        catch (Loader.Rejected r) { rej++; System.out.println("LOADER-REJECT " + in + ": " + r.getMessage()); } } }
    System.out.println("LOADER-PROBE ok=" + ok + " rejected=" + rej); } }
"""
DIRS = "mstg clr codegen declscc ghcd jstg llvm wasmgc".split()
PKGS = [x for p in "base bytestring containers directory filepath process unix ghc ghc-boot time".split() for x in ("-package", p)]
def run(cmd, cwd, timeout=300, env=None): return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout, env=env)
def pinned_ghc() -> str:
    if os.environ.get("PINNED_GHC"): return os.environ["PINNED_GHC"]
    hits = sorted(glob.glob("/nix/store/*ghc-9.14.1/bin/ghc")); return hits[-1] if hits else (shutil.which("ghc") or "")
def find_java() -> str:
    cands = [os.path.join(os.environ["JAVA_HOME"], "bin", "java")] if os.environ.get("JAVA_HOME") else []
    cands += sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/java")) + [shutil.which("java") or ""]
    return next((c for c in cands if c and Path(c).is_file()), "")
def build_driver() -> tuple[Path, str]:
    ghc = pinned_ghc(); assert ghc, "pinned GHC 9.14 not found"
    libdir = run([ghc, "--print-libdir"], ROOT, 60).stdout.strip()
    stamp = hashlib.sha256(b"".join(p.read_bytes() for p in OWNED) + Path(__file__).read_bytes()).hexdigest()
    if BIN.is_file() and (BUILD / "driver.sha256").is_file() and (BUILD / "driver.sha256").read_text().strip() == stamp: return BIN, libdir
    BUILD.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    proc = run([ghc, "--make", "-j2", "-O0", "-Wall", "-Werror", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-threaded", "-rtsopts", "-hide-all-packages", *PKGS,
                f"-i{ROOT / 'frontend/src'}", *[f"-i{ROOT / 'native-hs' / d}" for d in DIRS],
                "-main-is", "Main", str(ROOT / "native-hs/mstg/InTreeMstgDriverMain.hs"), "-outputdir", str(OBJ), "-o", str(BIN)], ROOT, timeout=2400)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    (BUILD / "driver.sha256").write_text(stamp + "\n", encoding="utf-8"); return BIN, libdir
class FfiTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w274-s9d-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        cls.bin, cls.libdir = build_driver(); cls.java = find_java(); assert cls.java, "java (Temurin 25) not found"
        cls.ghc = pinned_ghc(); cls.shims = cls.work / "shims"; cls.shims.mkdir(); cls.hits = cls.work / "hits.log"
        for tool in ("ghc", "javac", "java", "python3"):
            s = cls.shims / tool; s.write_text(f"#!/bin/sh\necho hit >> {cls.hits}\nexit 99\n", encoding="utf-8"); s.chmod(0o755)
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}")
        cls.srcs = {}
        for tag, lib in (("pos", LIB),) + tuple((k, BAD % v) for k, v in BAD_CASES.items()):
            d = cls.work / f"src-{tag}"; d.mkdir(); (d / "Lib.hs").write_text(lib, encoding="utf-8"); (d / "Main.hs").write_text(MAIN, encoding="utf-8"); cls.srcs[tag] = d
        cls.posproc, cls.jar = FfiTriadTest.drive(cls, "pos", "entry", cls.srcs["pos"], ["Lib.hs", "Main.hs"])
    def drive(self, tag: str, entry: str, cwd: Path, files: list[str]):
        jar = self.work / f"{tag}.jar"
        return run([str(self.bin), "--ghc-libdir", self.libdir, "--work-dir", str(self.work / f"wd-{tag}"), "--no-dmstg-lint", "--entry", entry, "-o", str(jar), *files], cwd, timeout=600, env=self.env), jar
    def java_out(self, jar: Path) -> str:
        out = run([self.java, "-Xverify:all", "-jar", str(jar)], self.work, timeout=120)
        self.assertEqual(out.returncode, 0, out.stderr[-1000:]); return out.stdout.strip()
    def test_regression_safe_unsafe_ccall_jar(self) -> None:
        self.assertEqual(self.posproc.returncode, 0, (self.posproc.stdout + self.posproc.stderr)[-2000:])
        self.assertFalse(self.hits.exists(), "poisoned tool invoked during in-process link")
        self.assertEqual(self.java_out(self.jar), "1036")
        with zipfile.ZipFile(self.jar) as zf:
            self.assertIn("Main-Class:", zf.read("META-INF/MANIFEST.MF").decode())
            classes = [n for n in zf.namelist() if n.endswith(".class")]; self.assertTrue(classes)
            for name in classes:
                data = zf.read(name); self.assertEqual(data[:4], b"\xca\xfe\xba\xbe", name); self.assertEqual(int.from_bytes(data[6:8], "big"), 69, name)
        src = BUILD / "LoaderProbe.java"; src.parent.mkdir(parents=True, exist_ok=True); src.write_text(PROBE, encoding="utf-8")
        cp = cached_javac([ROOT / "jvm/rts/src/ghcjvm/rts/Loader.java", src], extra_flags=("-Xlint:all", "-Werror", "-sourcepath", str(ROOT / "jvm/rts/src")), javac_bin=str(Path(self.java).parent / "javac"))
        probe = run([self.java, "-cp", str(cp), "LoaderProbe", str(self.jar)], self.work, timeout=120)
        self.assertEqual(probe.returncode, 0, probe.stdout[-1000:])
        rejects = [ln for ln in probe.stdout.splitlines() if ln.startswith("LOADER-REJECT")]
        self.assertEqual(len(rejects), len(classes), probe.stdout[-1500:])
        for ln in rejects: self.assertIn("superclass must be ghcjvm/rts/Code", ln)
    def test_positive_native_oracle(self) -> None:
        nat = run([self.ghc, "-O1", "Main.hs", "Lib.hs", "-o", str(self.work / "native")], self.srcs["pos"], timeout=300); self.assertEqual(nat.returncode, 0, nat.stderr[-1000:])
        expected = run([str(self.work / "native")], self.work, timeout=60).stdout.strip()
        self.assertEqual(expected, "1036"); self.assertEqual(self.java_out(self.jar), expected)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        for owned in OWNED:
            text = owned.read_text(encoding="utf-8"); self.assertNotIn("jvm/compiler/", text)
        self.assertIn("lowerFfiNative", OWNED[0].read_text(encoding="utf-8"))
    def test_negative_fail_closed(self) -> None:
        for tag in BAD_CASES:
            with self.subTest(case=tag):
                proc, jar = self.drive(tag, "entry", self.srcs[tag], ["Lib.hs", "Main.hs"])
                self.assertNotEqual(proc.returncode, 0, (tag, proc.stdout[-500:], proc.stderr[-500:]))
                self.assertFalse(jar.exists(), f"{tag}: jar written on failure")
                self.assertIn("ffi-native", proc.stderr + proc.stdout)
if __name__ == "__main__": unittest.main()
