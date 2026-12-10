#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (w273-s9c): typed ByteArray#/Array# primops in-process triad.
Regression: read/writeInt64Array#/Word64#/Double#/Float# and As* spellings
lowered to stubs/xor/one-byte loads; copy/clone/resize/shrink/set were
no-ops. Positive: -Xverify:all + classloader (Loader.check-style) force
load matches the native oracle; emitJarBytesChecked dual-pack agrees.
Negative: bad entry, dropped Lib, checked bad entry, corrupt bytes."""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w273-s9c", ROOT / ".build/w273-s9c/harness", ROOT / ".build/w273-s9c/obj"
OWNED = [ROOT / f"native-hs/mstg/{n}" for n in ("MstgToJvmClass.hs", "InTreeMstgPipeline.hs")]
LIB = (
"{-# LANGUAGE MagicHash #-}\n{-# LANGUAGE UnboxedTuples #-}\nmodule Lib where\nimport GHC.Exts\n{-# NOINLINE arrI64 #-}\narrI64 :: Int\narrI64 = I# (case newByteArray# 16# realWorld# of\n  (# s1, ba #) -> case writeInt64Array# ba 0# (intToInt64# 40#) s1 of\n    s2 -> case writeInt64Array# ba 1# (intToInt64# 2#) s2 of\n      s3 -> case readInt64Array# ba 0# s3 of\n        (# _, v0 #) -> case readInt64Array# ba 1# s3 of\n          (# _, v1 #) -> int64ToInt# (plusInt64# v0 v1))\n{-# NOINLINE arrW64 #-}\narrW64 :: Int\narrW64 = I# (case newByteArray# 16# realWorld# of\n  (# s1, ba #) -> case writeWord64Array# ba 0# (int64ToWord64# (intToInt64# 41#)) s1 of\n    s2 -> case readWord64Array# ba 0# s2 of\n      (# _, v #) -> int64ToInt# (word64ToInt64# v))\n{-# NOINLINE arrD #-}\narrD :: Int\narrD = I# (case newByteArray# 16# realWorld# of\n  (# s1, ba #) -> case writeDoubleArray# ba 0# 3.5## s1 of\n    s2 -> case writeDoubleArray# ba 1# 2.0## s2 of\n      s3 -> case readDoubleArray# ba 0# s3 of\n        (# _, v0 #) -> case readDoubleArray# ba 1# s3 of\n          (# _, v1 #) -> double2Int# (v0 +## v1))\n{-# NOINLINE arrF #-}\narrF :: Int\narrF = I# (case newByteArray# 16# realWorld# of\n  (# s1, ba #) -> case writeFloatArray# ba 0# 4.0# s1 of\n    s2 -> case writeFloatArray# ba 1# 1.0# s2 of\n      s3 -> case readFloatArray# ba 0# s3 of\n        (# _, v0 #) -> case readFloatArray# ba 1# s3 of\n"
"          (# _, v1 #) -> float2Int# (plusFloat# v0 v1))\n{-# NOINLINE arrIdx #-}\narrIdx :: Int\narrIdx = I# (case newByteArray# 32# realWorld# of\n  (# s1, ba #) -> case writeInt64Array# ba 0# (intToInt64# 30#) s1 of\n    s2 -> case writeDoubleArray# ba 1# 6.0## s2 of\n      s3 -> case writeFloatArray# ba 2# (int2Float# 7#) s3 of\n        s4 -> case unsafeFreezeByteArray# ba s4 of\n          (# _, fba #) -> int64ToInt# (indexInt64Array# fba 0#) +# double2Int# (indexDoubleArray# fba 1#) +# float2Int# (indexFloatArray# fba 2#))\n{-# NOINLINE byteAs #-}\nbyteAs :: Int\nbyteAs = I# (case newByteArray# 48# realWorld# of\n  (# s1, ba #) -> case writeWord8ArrayAsInt# ba 0# 16909060# s1 of\n    s2 -> case writeWord8ArrayAsFloat# ba 8# 2.0# s2 of\n      s3 -> case writeWord8ArrayAsDouble# ba 16# 5.0## s3 of\n        s4 -> case writeWord8ArrayAsWord# ba 24# (int2Word# 300#) s4 of\n          s5 -> case writeWord8ArrayAsInt64# ba 32# (intToInt64# 77#) s5 of\n            s6 -> case setByteArray# ba 40# 3# 67# s6 of\n              s7 -> case unsafeFreezeByteArray# ba s7 of\n                (# _, fba #) -> indexWord8ArrayAsInt# fba 0# +# float2Int# (indexWord8ArrayAsFloat# fba 8#) +# double2Int# (indexWord8ArrayAsDouble# fba 16#) +# word2Int# (indexWord8ArrayAsWord# fba 24#) +# int64ToInt# (indexWord8ArrayAsInt64# fba 32#) +# word2Int# (word8ToWord# (indexWord8Array# fba 42#)))\n{-# NOINLINE byteResize #-}\n"
"byteResize :: Int\nbyteResize = I# (case newByteArray# 10# realWorld# of\n  (# s1, ba #) -> case shrinkMutableByteArray# ba 4# s1 of\n    s2 -> case resizeMutableByteArray# ba 9# s2 of\n      (# s5, ba2 #) -> case getSizeofMutableByteArray# ba2 s5 of\n        (# s6, n2 #) -> case getSizeofMutableByteArray# ba s6 of\n          (# _, n1 #) -> n2 +# n1)\n{-# NOINLINE byteCopy #-}\nbyteCopy :: Int\nbyteCopy = I# (case newByteArray# 4# realWorld# of\n  (# s1, src #) -> case writeWord8Array# src 0# (wordToWord8# (int2Word# 10#)) s1 of\n    s2 -> case writeWord8Array# src 1# (wordToWord8# (int2Word# 20#)) s2 of\n      s3 -> case newByteArray# 4# s3 of\n        (# s4, dst #) -> case copyMutableByteArray# src 0# dst 0# 2# s4 of\n          s5 -> case readWord8Array# dst 1# s5 of\n            (# _, w #) -> word2Int# (word8ToWord# w))\n{-# NOINLINE copyArr #-}\ncopyArr :: Int\ncopyArr = case newArray# 2# (I# 0#) realWorld# of\n  (# s1, src #) -> case writeArray# src 0# (I# 11#) s1 of\n    s2 -> case writeArray# src 1# (I# 22#) s2 of\n      s3 -> case unsafeFreezeArray# src s3 of\n        (# s4, fsrc #) -> case newArray# 2# (I# 0#) s4 of\n          (# s5, dst #) -> case copyArray# fsrc 0# dst 0# 2# s5 of\n            s6 -> case readArray# dst 0# s6 of\n              (# _, I# v0 #) -> case readArray# dst 1# s6 of\n                (# _, I# v1 #) -> I# (v0 +# v1)\n{-# NOINLINE cloneArr #-}\ncloneArr :: Int\n"
"cloneArr = case newArray# 2# (I# 0#) realWorld# of\n  (# s1, src #) -> case writeArray# src 0# (I# 11#) s1 of\n    s2 -> case writeArray# src 1# (I# 22#) s2 of\n      s3 -> case unsafeFreezeArray# src s3 of\n        (# _, fsrc #) -> case indexArray# (cloneArray# fsrc 0# 2#) 0# of (# I# v0 #) -> case indexArray# (cloneArray# fsrc 0# 2#) 1# of (# I# v1 #) -> I# (v0 +# v1)\n"
)
MAIN = ("module Main where\nimport Lib\n" "entry :: Int\n"
        "entry = arrI64 + arrW64 + arrD + arrF + arrIdx + byteAs + byteResize + byteCopy + copyArr + cloneArr\n"
        "main :: IO ()\nmain = print entry\n")
HARNESS = r"""module Main (main) where
import qualified Data.ByteString as BS
import InTreeMstgPipeline (CompiledModule (..), InTreeConfig (..), defaultInTreeConfig, compileHsToMstg, emitJarBytesChecked)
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
    Right mods
      | mode == "checked" -> case filter (\c -> cmName c == "Lib") mods of
          [lib] -> case emitJarBytesChecked (cmOptimized lib) entry of
            Left e -> failWith e
            Right jar -> do BS.writeFile outJar jar; putStrLn "checked=1"
          _ -> failWith "checked: Lib module missing"
      | otherwise -> case linkModulesJar (defaultLinkSpec entry) (if mode == "drop" then filter (\c -> cmName c /= "Lib") mods else mods) of
          Left e -> failWith e
          Right (jar, stats) -> do BS.writeFile outJar jar; putStrLn ("linkedModules=" ++ show stats)
"""
CHECK = r"""import java.io.*; import java.util.*; import java.util.jar.*;
public class VerifyAll {
  static class L extends ClassLoader { L() { super(VerifyAll.class.getClassLoader()); } }
  public static void main(String[] a) throws Exception { L l = new L(); int ok = 0;
    try (JarFile j = new JarFile(a[0])) {
      Enumeration<JarEntry> es = j.entries();
      while (es.hasMoreElements()) { JarEntry e = es.nextElement(); if (!e.getName().endsWith(".class")) continue;
        String name = e.getName().replace('/', '.').replaceAll("\\.class$", ""); Class.forName(name, true, l); ok++;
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
class TypedPrimopTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w273s9c-"); cls.work = Path(cls.tmp.name)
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
    def run_jar(self, jar: Path):
        return run([self.java, "-Xverify:all", "-jar", str(jar)], self.work, timeout=120)
    def test_regression_typed_primops_jar(self) -> None:
        proc, jar = self.link("regression", "link"); self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:])
        out = self.run_jar(jar)
        self.assertEqual(out.returncode, 0, out.stderr[-1000:]); self.assertEqual(out.stdout.strip(), "16909746")
        chk = self.verify_all(jar); self.assertEqual(chk.returncode, 0, chk.stderr[-1000:]); self.assertTrue(chk.stdout.startswith("VERIFY-OK "), chk.stdout)
    def test_positive_native_oracle_poison_checked(self) -> None:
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
        out = self.run_jar(jar); self.assertEqual(out.returncode, 0, out.stderr[-1000:]); self.assertEqual(out.stdout.strip(), expected)
        proc2, jar2 = self.link("checked", "checked", "arrI64"); self.assertEqual(proc2.returncode, 0, (proc2.stdout + proc2.stderr)[-2000:])
        out2 = self.run_jar(jar2); self.assertEqual(out2.returncode, 0, out2.stderr[-1000:]); self.assertEqual(out2.stdout.strip(), "42")
        chk2 = self.verify_all(jar2); self.assertEqual(chk2.returncode, 0, chk2.stderr[-1000:])
    def test_negative_fail_closed(self) -> None:
        for tag, mode, entry in [("badentry", "link", "nopeEntry"), ("drop", "drop", "entry"), ("checkedbad", "checked", "nopeArr")]:
            with self.subTest(case=tag):
                proc, jar = self.link(tag, mode, entry); self.assertNotEqual(proc.returncode, 0, proc.stdout[-1000:] + proc.stderr[-1000:]); self.assertFalse(jar.exists(), f"{tag}: jar written on failure")
        proc, jar = self.link("corrupt", "link"); self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:])
        bad = self.work / "corrupt.jar"; raw = bytearray(jar.read_bytes())
        with zipfile.ZipFile(jar) as zin:
            name = next(n for n in zin.namelist() if n.endswith("LibMain.class")); data = zin.read(name)
        at = bytes(raw).find(data); self.assertGreaterEqual(at, 0); raw[at + 20:at + 22] = b"\xff\xff"; bad.write_bytes(bytes(raw))
        chk = self.verify_all(bad); self.assertNotEqual(chk.returncode, 0, chk.stdout[-500:])
if __name__ == "__main__": unittest.main()
