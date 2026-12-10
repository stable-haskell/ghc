#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (w272-s9b): Int64#/Word64#/Double#/Float# primop triad.
Regression: uncheckedIShiftRA64# lowered to xor, float bit casts converted
values not bits, Float# rode the two-slot Double lane, constant entries
failed pruning. Positive: -Xverify:all jar + strict loader match native
oracle. Negative: bad entry/dropped Lib/corrupt bytes fail closed."""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w272-s9b", ROOT / ".build/w272-s9b/harness", ROOT / ".build/w272-s9b/obj"
OWNED = [ROOT / f"native-hs/mstg/{n}" for n in ("MstgToJvmClass.hs", "InTreeMstgPipeline.hs")]
LIB = ("{-# LANGUAGE MagicHash #-}\nmodule Lib where\nimport GHC.Exts\n" "{-# NOINLINE pI64 #-}\npI64 :: Int64# -> Int64# -> Int64#\npI64 x y = plusInt64# (timesInt64# x y) (negateInt64# (quotInt64# (plusInt64# x y) (intToInt64# 3#)))\n" "{-# NOINLINE cmpI64 #-}\ncmpI64 :: Int64# -> Int64# -> Int#\ncmpI64 x y = eqInt64# x y +# (gtInt64# x y *# 10#) +# (ltInt64# x y *# 100#) +# int64ToInt# (remInt64# x y)\n" "{-# NOINLINE pW64 #-}\npW64 :: Word64# -> Word64# -> Word64#\npW64 x y = plusWord64# (timesWord64# x y) (quotWord64# x y)\n" "{-# NOINLINE shW #-}\nshW :: Word64# -> Word64#\nshW x = plusWord64# (uncheckedShiftL64# x 4#) (uncheckedShiftRL64# x 2#)\n" "{-# NOINLINE shI #-}\nshI :: Int64# -> Int64#\nshI x = uncheckedIShiftRA64# x 2#\n" "{-# NOINLINE join64 #-}\njoin64 :: Int64# -> Int64# -> Int64#\njoin64 x y = case I# (eqInt64# x y) of { I# 1# -> plusInt64# x y; _ -> subInt64# x y }\n" "{-# NOINLINE pD #-}\npD :: Double# -> Double# -> Double#\npD x y = (x *## y +## 2.0##) /## 2.0##\n" "{-# NOINLINE pF #-}\npF :: Float# -> Float# -> Float#\npF x y = plusFloat# (timesFloat# x y) (divideFloat# x (int2Float# 2#))\n" "{-# NOINLINE cmpF #-}\ncmpF :: Float# -> Float# -> Int#\ncmpF x y = eqFloat# x y +# (gtFloat# x y *# 10#) +# (ltFloat# x y *# 100#) +# float2Int# (negateFloat# x)\n" "{-# NOINLINE mix #-}\nmix :: Int# -> Int64# -> Word64# -> Double# -> Float# -> Int#\nmix a b c d e = a +# int64ToInt# b +# int64ToInt# (word64ToInt64# c) +# double2Int# d +# float2Int# e\n" "{-# NOINLINE convs #-}\nconvs :: Int\nconvs = I# (int64ToInt# (word64ToInt64# (and64# (castDoubleToWord64# 2.0##) (int64ToWord64# (intToInt64# 2147483647#))))\n" "  +# double2Int# (castWord64ToDouble# (int64ToWord64# (intToInt64# 5#))) +# float2Int# (double2Float# 6.0##)\n" "  +# float2Int# (word2Float# (int2Word# 7#)) +# double2Int# (float2Double# (int2Float# 8#))\n" "  +# int64ToInt# (word64ToInt64# (wordToWord64# (word32ToWord# (castFloatToWord32# (int2Float# 3#)))))\n" "  +# float2Int# (castWord32ToFloat# (wordToWord32# (int2Word# 9#))) +# float2Int# (powerFloat# (int2Float# 2#) (int2Float# 3#)))\n" "{-# NOINLINE mathF #-}\nmathF :: Int\nmathF = I# (float2Int# (sqrtFloat# (int2Float# 16#)) +# double2Int# (sqrtDouble# 25.0##) +# float2Int# (sinFloat# (int2Float# 0#)) +# double2Int# (expDouble# 0.0##))\n")
MAIN = ("{-# LANGUAGE MagicHash #-}\nmodule Main where\nimport GHC.Exts\nimport Lib\n" "{-# NOINLINE entry #-}\nentry :: Int\n" "entry = I# (int64ToInt# (pI64 (intToInt64# 40#) (intToInt64# 3#))) + I# (cmpI64 (intToInt64# 40#) (intToInt64# 3#))\n" "  + I# (int64ToInt# (word64ToInt64# (pW64 (int64ToWord64# (intToInt64# 40#)) (int64ToWord64# (intToInt64# 3#)))))\n" "  + I# (int64ToInt# (word64ToInt64# (shW (int64ToWord64# (intToInt64# 3#))))) + I# (int64ToInt# (shI (intToInt64# (negateInt# 16#))))\n" "  + I# (int64ToInt# (join64 (intToInt64# 5#) (intToInt64# 5#))) + I# (int64ToInt# (join64 (intToInt64# 5#) (intToInt64# 3#)))\n" "  + I# (double2Int# (pD 3.0## 4.0##)) + I# (float2Int# (pF (int2Float# 12#) (int2Float# 2#))) + I# (cmpF (int2Float# 3#) (int2Float# 3#))\n" "  + I# (mix 1# (intToInt64# 10#) (int64ToWord64# (intToInt64# 20#)) 30.0## (int2Float# 40#)) + convs + mathF\n" "main :: IO ()\nmain = print entry\n")
HARNESS = """module Main (main) where
import qualified Data.ByteString as BS
import InTreeMstgPipeline (CompiledModule (..), InTreeConfig (..), defaultInTreeConfig, compileHsToMstg)
import PureJvmBootLinker (defaultLinkSpec, linkModulesJar)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
failWith :: String -> IO a
failWith m = do hPutStrLn stderr m; exitFailure
main :: IO ()
main = do
  (libdir : mode : entry : workDir : outJar : srcs@(_:_)) <- getArgs
  let cfg = (defaultInTreeConfig workDir) {itcLibdir = Just libdir, itcLint = False}
  r <- compileHsToMstg cfg srcs
  case r of
    Left e -> failWith e
    Right mods -> case linkModulesJar (defaultLinkSpec entry) (if mode == "drop" then filter (\\c -> cmName c /= "Lib") mods else mods) of
      Left e -> failWith e
      Right (jar, stats) -> do BS.writeFile outJar jar; putStrLn ("linkedModules=" ++ show stats)
"""
CHECK = """import java.io.*; import java.util.*; import java.util.jar.*;
public class VerifyAll {
  static class L extends ClassLoader { L() { super(VerifyAll.class.getClassLoader()); } }
  public static void main(String[] a) throws Exception { L l = new L(); int ok = 0;
    try (JarFile j = new JarFile(a[0])) {
      Enumeration<JarEntry> es = j.entries();
      while (es.hasMoreElements()) { JarEntry e = es.nextElement(); if (!e.getName().endsWith(".class")) continue;
        String name = e.getName().replace('/', '.').replaceAll("\\\\.class$", ""); Class.forName(name, true, l); ok++;
      }
    }
    System.out.println("VERIFY-OK " + ok); }
}
"""
DIRS = "mstg clr codegen declscc ghcd jstg llvm wasmgc".split()
PKGS = [x for p in "base bytestring containers directory filepath process unix ghc ghc-boot time".split() for x in ("-package", p)]
def run(cmd, cwd, timeout=300, env=None): return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout, env=env)
def pinned_ghc() -> str:
    if os.environ.get("PINNED_GHC"): return os.environ["PINNED_GHC"]
    hits = sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc")); return shutil.which("ghc") or (hits[-1] if hits else "")
def find_java() -> str:
    cands = [os.path.join(os.environ["JAVA_HOME"], "bin", "java")] if os.environ.get("JAVA_HOME") else []
    cands += [shutil.which("java") or ""] + sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/java"))
    return next((c for c in cands if c and Path(c).is_file()), "")
def build_harness() -> tuple[Path, str]:
    ghc = pinned_ghc(); assert ghc, "pinned GHC 9.14 not found"
    libdir = run([ghc, "--print-libdir"], ROOT, 60).stdout.strip()
    stamp = hashlib.sha256(HARNESS.encode()).hexdigest()
    fresh = (BIN.is_file() and (BUILD / "harness.sha256").is_file() and (BUILD / "harness.sha256").read_text().strip() == stamp and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in OWNED + [Path(__file__)]))
    if fresh: return BIN, libdir
    BUILD.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    src = BUILD / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    proc = run([ghc, "--make", "-j2", "-O0", "-Wall", "-Werror", "-threaded", "-rtsopts", "-hide-all-packages", *PKGS, f"-i{ROOT / 'frontend/src'}", *[f"-i{ROOT / 'native-hs' / d}" for d in DIRS], "-main-is", "Main", str(src), "-outputdir", str(OBJ), "-o", str(BIN)], ROOT, timeout=2400)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    (BUILD / "harness.sha256").write_text(stamp + "\n", encoding="utf-8"); return BIN, libdir
class WidePrimopTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w272s9b-"); cls.work = Path(cls.tmp.name)
        cls.bin, cls.libdir = build_harness(); cls.java = find_java(); assert cls.java, "java (Temurin 25) not found"
        cls.ghc = pinned_ghc(); cls.shims = cls.work / "shims"; cls.shims.mkdir(); cls.hits = cls.work / "hits.log"
        for tool in ("ghc", "javac", "java", "python3"): shim = cls.shims / tool; shim.write_text(f"#!/bin/sh\necho hit >> {cls.hits}\nexit 99\n", encoding="utf-8"); shim.chmod(0o755)
        src = cls.work / "VerifyAll.java"; src.write_text(CHECK, encoding="utf-8")
        cls.checkdir = cached_javac([src], javac_bin=str(Path(cls.java).with_name("javac")))
    @classmethod
    def tearDownClass(cls) -> None: cls.tmp.cleanup()
    def link(self, tag: str, mode: str, entry: str = "entry"):
        srcdir = self.work / f"src-{tag}"; srcdir.mkdir(exist_ok=True)
        (srcdir / "Lib.hs").write_text(LIB, encoding="utf-8"); (srcdir / "Main.hs").write_text(MAIN, encoding="utf-8")
        out = self.work / f"{tag}.jar"; env = dict(os.environ, PATH=f"{self.shims}:{os.environ['PATH']}")
        return run([str(self.bin), self.libdir, mode, entry, str(self.work / f"wd-{tag}"), str(out), str(srcdir / "Lib.hs"), str(srcdir / "Main.hs")], self.work, timeout=300, env=env), out
    def verify_all(self, jar: Path):
        return run([self.java, "-Xverify:all", "-cp", f"{self.checkdir}:{jar}", "VerifyAll", str(jar)], self.work, timeout=120)
    def test_regression_wide_primops_jar(self) -> None:
        proc, jar = self.link("regression", "link"); self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:])
        out = run([self.java, "-Xverify:all", "-jar", str(jar)], self.work, timeout=120)
        self.assertEqual(out.returncode, 0, out.stderr[-1000:]); self.assertEqual(out.stdout.strip(), "1077936609")
        chk = self.verify_all(jar); self.assertEqual(chk.returncode, 0, chk.stderr[-1000:]); self.assertTrue(chk.stdout.startswith("VERIFY-OK "), chk.stdout)
    def test_positive_matches_native_poisoned_path(self) -> None:
        srcdir = self.work / "src-native"; srcdir.mkdir(exist_ok=True)
        (srcdir / "Lib.hs").write_text(LIB, encoding="utf-8"); (srcdir / "Main.hs").write_text(MAIN, encoding="utf-8")
        nat = run([self.ghc, "-O1", "Main.hs", "Lib.hs", "-o", str(self.work / "native")], srcdir, timeout=300); self.assertEqual(nat.returncode, 0, nat.stderr[-1000:])
        expected = run([str(self.work / "native")], self.work, timeout=60).stdout.strip()
        proc, jar = self.link("positive", "link"); self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:])
        self.assertFalse(self.hits.exists(), "poisoned tool invoked during in-process link")
        for owned in OWNED:
            text = owned.read_text(encoding="utf-8"); self.assertNotIn('rawSystem "ghc"', text); self.assertNotIn("jvm/compiler/", text)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        with zipfile.ZipFile(jar) as zf:
            self.assertIn("Main-Class:", zf.read("META-INF/MANIFEST.MF").decode())
            for name in zf.namelist():
                if name.endswith(".class"):
                    data = zf.read(name); self.assertEqual(data[:4], b"\xca\xfe\xba\xbe", name); self.assertEqual(int.from_bytes(data[6:8], "big"), 69, name)
        out = run([self.java, "-Xverify:all", "-jar", str(jar)], self.work, timeout=120)
        self.assertEqual(out.returncode, 0, out.stderr[-1000:]); self.assertEqual(out.stdout.strip(), expected)
    def test_negative_fail_closed(self) -> None:
        for tag, mode, entry in [("badentry", "link", "nopeEntry"), ("drop", "drop", "entry")]:
            with self.subTest(case=tag):
                proc, jar = self.link(tag, mode, entry); self.assertNotEqual(proc.returncode, 0, proc.stdout[-1000:] + proc.stderr[-1000:]); self.assertFalse(jar.exists(), f"{tag}: jar written on failure")
        proc, jar = self.link("corrupt", "link"); self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:])
        bad = self.work / "corrupt.jar"; raw = bytearray(jar.read_bytes())
        with zipfile.ZipFile(jar) as zin:
            name = next(n for n in zin.namelist() if n.endswith("LibMain.class")); data = zin.read(name)
        at = bytes(raw).find(data); self.assertGreaterEqual(at, 0); raw[at + 20:at + 22] = b"\xff\xff"; bad.write_bytes(bytes(raw))
        chk = self.verify_all(bad); self.assertNotEqual(chk.returncode, 0, chk.stdout[-500:])
if __name__ == "__main__": unittest.main()
