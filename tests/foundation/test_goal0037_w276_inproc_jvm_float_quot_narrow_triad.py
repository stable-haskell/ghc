#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (w276-s9a): Float#/Double# math, Int64#/Word64# shifts, narrow*Int#, quotInt#/remInt# triad.
Regression: narrow8Int# 511# was identity (511 not -1), Int8/16 arithmetic untruncated, uncheckedShiftRLInt8# rode ishl.
Positive: -Xverify:all jar + LoaderCheck match native oracle on poisoned PATH. Negative: bad entry/drop/corrupt fail closed."""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w276-s9a", ROOT / ".build/w276-s9a/harness", ROOT / ".build/w276-s9a/obj"
OWNED = [ROOT / f"native-hs/mstg/{n}" for n in ("MstgToJvmClass.hs", "InTreeMstgPipeline.hs")]
LIB = ("{-# LANGUAGE MagicHash #-}\nmodule Lib where\nimport GHC.Exts\n" "{-# NOINLINE n8 #-}\nn8 x = narrow8Int# x\n{-# NOINLINE n16 #-}\nn16 x = narrow16Int# x\n"
 "{-# NOINLINE n32 #-}\nn32 x = narrow32Int# x\n{-# NOINLINE t8 #-}\nt8 x = int8ToInt# (intToInt8# x)\n" "{-# NOINLINE t16 #-}\nt16 x = int16ToInt# (intToInt16# x)\n{-# NOINLINE p8 #-}\np8 x y = int8ToInt# (plusInt8# x y)\n"
 "{-# NOINLINE m16 #-}\nm16 x y = int16ToInt# (timesInt16# x y)\n{-# NOINLINE q8 #-}\nq8 x y = int8ToInt# (quotInt8# x y)\n" "{-# NOINLINE r8 #-}\nr8 x y = int8ToInt# (remInt8# x y)\n{-# NOINLINE q16 #-}\nq16 x y = int16ToInt# (quotInt16# x y)\n"
 "{-# NOINLINE neg8 #-}\nneg8 x = int8ToInt# (negateInt8# x)\n{-# NOINLINE shRL8 #-}\nshRL8 x = int8ToInt# (uncheckedShiftRLInt8# x 2#)\n" "{-# NOINLINE shL8 #-}\nshL8 x = int8ToInt# (uncheckedShiftLInt8# x 3#)\n{-# NOINLINE shRA8 #-}\nshRA8 x = int8ToInt# (uncheckedShiftRAInt8# x 2#)\n"
 "{-# NOINLINE shRL16 #-}\nshRL16 x = int16ToInt# (uncheckedShiftRLInt16# x 4#)\n" "{-# NOINLINE shRA16 #-}\nshRA16 x = int16ToInt# (uncheckedShiftRAInt16# x 3#)\n"
 "{-# NOINLINE w8c #-}\nw8c x = int8ToInt# (word8ToInt8# x)\n{-# NOINLINE shLW8 #-}\nshLW8 x = int8ToInt# (word8ToInt8# (uncheckedShiftLWord8# x 4#))\n" "{-# NOINLINE shRLW8 #-}\nshRLW8 x = int8ToInt# (word8ToInt8# (uncheckedShiftRLWord8# x 2#))\n"
 "{-# NOINLINE shLW32 #-}\nshLW32 x = int32ToInt# (word32ToInt32# (uncheckedShiftLWord32# x 4#))\n" "{-# NOINLINE qI #-}\nqI x y = quotInt# x y\n{-# NOINLINE rI #-}\nrI x y = remInt# x y\n"
 "{-# NOINLINE fmath #-}\nfmath x = float2Int# (timesFloat# (sinFloat# x) (int2Float# 1000#)) +# float2Int# (timesFloat# (cosFloat# x) (int2Float# 1000#)) +# float2Int# (timesFloat# (expFloat# x) (int2Float# 100#)) +# float2Int# (timesFloat# (logFloat# x) (int2Float# 1000#)) +# float2Int# (sqrtFloat# x)\n" "{-# NOINLINE fmath2 #-}\nfmath2 x = float2Int# (timesFloat# (asinhFloat# x) (int2Float# 1000#)) +# float2Int# (timesFloat# (sinhFloat# x) (int2Float# 100#)) +# float2Int# (timesFloat# (tanhFloat# x) (int2Float# 1000#)) +# float2Int# (timesFloat# (fabsFloat# (negateFloat# x)) (int2Float# 100#))\n"
 "{-# NOINLINE fmath3 #-}\nfmath3 x = float2Int# (timesFloat# (acoshFloat# x) (int2Float# 1000#)) +# float2Int# (timesFloat# (atanhFloat# x) (int2Float# 1000#)) +# float2Int# (timesFloat# (powerFloat# x (int2Float# 3#)) (int2Float# 10#)) +# float2Int# (divideFloat# (timesFloat# x x) (int2Float# 4#))\n" "{-# NOINLINE dmath #-}\ndmath x = double2Int# ((sinDouble# x) *## 1000.0##) +# double2Int# ((asinhDouble# x) *## 1000.0##) +# double2Int# ((expDouble# x) *## 100.0##) +# double2Int# (sqrtDouble# x)\n"
 "{-# NOINLINE dmath2 #-}\ndmath2 x = double2Int# ((acoshDouble# x) *## 1000.0##) +# double2Int# ((atanhDouble# x) *## 1000.0##) +# double2Int# ((tanhDouble# x) *## 1000.0##) +# double2Int# (x **## 3.0##)\n" "{-# NOINLINE dmath3 #-}\ndmath3 x = double2Int# ((logDouble# x) *## 1000.0##) +# double2Int# ((expm1Double# x) *## 1000.0##) +# double2Int# ((log1pDouble# x) *## 1000.0##) +# double2Int# (fabsDouble# (negateDouble# x))\n"
 "{-# NOINLINE shI64 #-}\nshI64 x = int64ToInt# (plusInt64# (uncheckedIShiftL64# x 3#) (uncheckedIShiftRA64# x 2#))\n" "{-# NOINLINE shI64rl #-}\nshI64rl x = int64ToInt# (uncheckedIShiftRL64# x 2#)\n"
 "{-# NOINLINE shW64 #-}\nshW64 x = int64ToInt# (word64ToInt64# (plusWord64# (uncheckedShiftL64# x 4#) (uncheckedShiftRL64# x 2#)))\n" "{-# NOINLINE arith #-}\narith f d = float2Int# (plusFloat# (minusFloat# (timesFloat# f f) f) (divideFloat# f (int2Float# 2#))) +# double2Int# ((d *## d -## d) /## 2.0##)\n")
MAIN = ("{-# LANGUAGE MagicHash #-}\nmodule Main where\nimport GHC.Exts\nimport Lib\n" "{-# NOINLINE entry #-}\nentry :: Int\n"
 "entry = I# (n8 511#) + I# (n8 128#) + I# (n16 131071#) + I# (n32 2147483648#) + I# (t8 200#) + I# (t16 100000#)\n" "  + I# (p8 (intToInt8# 100#) (intToInt8# 100#)) + I# (m16 (intToInt16# 1000#) (intToInt16# 100#))\n"
 "  + I# (q8 (intToInt8# (-128#)) (intToInt8# (-1#))) + I# (r8 (intToInt8# 100#) (intToInt8# 7#))\n" "  + I# (shRL8 (intToInt8# (-16#))) + I# (qI (-7#) 2#) + I# (rI (-7#) 2#) + I# (qI 7# (-2#)) + I# (rI 7# (-2#))\n"
 "  + I# (fmath (int2Float# 2#)) + I# (fmath2 (int2Float# 1#)) + I# (fmath3 (int2Float# 2#))\n" "  + I# (dmath 2.0##) + I# (dmath2 2.0##) + I# (dmath3 2.0##)\n"
 "  + I# (shI64 (intToInt64# (-16#))) + I# (shI64rl (intToInt64# 64#))\n" "  + I# (shW64 (int64ToWord64# (intToInt64# 3#))) + I# (arith (int2Float# 12#) 10.0##)\n"
 "  + I# (shL8 (intToInt8# 20#)) + I# (shRA8 (intToInt8# (-16#))) + I# (shRL16 (intToInt16# (-256#)))\n" "  + I# (shRA16 (intToInt16# (-256#))) + I# (q16 (intToInt16# (-32768#)) (intToInt16# (-1#)))\n"
 "  + I# (neg8 (intToInt8# (-128#))) + I# (w8c (int8ToWord8# (intToInt8# (-56#))))\n" "  + I# (shLW8 (int8ToWord8# (intToInt8# 20#))) + I# (shRLW8 (int8ToWord8# (intToInt8# (-16#))))\n"
 "  + I# (shLW32 (int32ToWord32# (intToInt32# 100000#)))\n" "main :: IO ()\nmain = print entry\n")
EXPECTED = "-2145956129"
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
      Left e -> failWith e; Right (jar, stats) -> do BS.writeFile outJar jar; putStrLn ("linkedModules=" ++ show stats)
"""
CHECK = """import java.io.*; import java.util.*; import java.util.jar.*;
public class LoaderCheck {
  static class L extends ClassLoader { L() { super(LoaderCheck.class.getClassLoader()); } }
  public static void main(String[] a) throws Exception { L l = new L(); int ok = 0;
    try (JarFile j = new JarFile(a[0])) { Enumeration<JarEntry> es = j.entries();
      while (es.hasMoreElements()) { JarEntry e = es.nextElement(); if (!e.getName().endsWith(".class")) continue;
        String name = e.getName().replace('/', '.').replaceAll("\\\\.class$", ""); Class.forName(name, true, l); ok++; } }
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
class NarrowFloatTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w276s9a-"); cls.work = Path(cls.tmp.name)
        cls.bin, cls.libdir = build_harness(); cls.java = find_java(); assert cls.java, "java (Temurin 25) not found"
        cls.ghc = pinned_ghc(); cls.shims = cls.work / "shims"; cls.shims.mkdir(); cls.hits = cls.work / "hits.log"
        for tool in ("ghc", "javac", "java", "python3"): shim = cls.shims / tool; shim.write_text(f"#!/bin/sh\necho hit >> {cls.hits}\nexit 99\n", encoding="utf-8"); shim.chmod(0o755)
        src = cls.work / "LoaderCheck.java"; src.write_text(CHECK, encoding="utf-8")
        cls.checkdir = cached_javac([src], javac_bin=str(Path(cls.java).with_name("javac")))
    @classmethod
    def tearDownClass(cls) -> None: cls.tmp.cleanup()
    def link(self, tag: str, mode: str, entry: str = "entry"):
        srcdir = self.work / f"src-{tag}"; srcdir.mkdir(exist_ok=True)
        (srcdir / "Lib.hs").write_text(LIB, encoding="utf-8"); (srcdir / "Main.hs").write_text(MAIN, encoding="utf-8")
        out = self.work / f"{tag}.jar"; env = dict(os.environ, PATH=f"{self.shims}:{os.environ['PATH']}")
        return run([str(self.bin), self.libdir, mode, entry, str(self.work / f"wd-{tag}"), str(out), str(srcdir / "Lib.hs"), str(srcdir / "Main.hs")], self.work, timeout=300, env=env), out
    def verify_all(self, jar: Path):
        return run([self.java, "-Xverify:all", "-cp", f"{self.checkdir}:{jar}", "LoaderCheck", str(jar)], self.work, timeout=120)
    def test_regression_narrow_float_jar(self) -> None:
        proc, jar = self.link("regression", "link"); self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:])
        out = run([self.java, "-Xverify:all", "-jar", str(jar)], self.work, timeout=120)
        self.assertEqual(out.returncode, 0, out.stderr[-1000:]); self.assertEqual(out.stdout.strip(), EXPECTED)
        chk = self.verify_all(jar); self.assertEqual(chk.returncode, 0, chk.stderr[-1000:]); self.assertTrue(chk.stdout.startswith("VERIFY-OK "), chk.stdout)
    def test_positive_matches_native_poisoned_path(self) -> None:
        srcdir = self.work / "src-native"; srcdir.mkdir(exist_ok=True)
        (srcdir / "Lib.hs").write_text(LIB, encoding="utf-8"); (srcdir / "Main.hs").write_text(MAIN, encoding="utf-8")
        nat = run([self.ghc, "-O1", "Main.hs", "Lib.hs", "-o", str(self.work / "native")], srcdir, timeout=300); self.assertEqual(nat.returncode, 0, nat.stderr[-1000:])
        expected = run([str(self.work / "native")], self.work, timeout=60).stdout.strip(); self.assertEqual(expected, EXPECTED)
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
