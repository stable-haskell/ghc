#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (w279-s8a): in-process JVM BigNat word-pair + ByteArray primops triad.
Regression: addWordC#/subWordC#/plusWord2#/timesInt2#/quotRemWord2#, compareByteArrays#,
isByteArrayPinned# and copy*ByteArray*Addr# lowered to verified zero stubs.
Positive: -Xverify:all jar + LoaderCheck match native oracle on poisoned PATH.
Negative: bad entry/drop/corrupt fail closed."""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w279-s8a", ROOT / ".build/w279-s8a/harness", ROOT / ".build/w279-s8a/obj"
OWNED = [ROOT / f"native-hs/mstg/{n}" for n in ("MstgToJvmClass.hs", "JvmClosureLower.hs")]
LIB = '{-# LANGUAGE MagicHash, UnboxedTuples #-}\nmodule Lib where\nimport GHC.Exts\n{-# NOINLINE aw1 #-}\naw1 = I# (case addWordC# 18446744073709551615## 1## of (# w, c #) -> word2Int# w +# c *# 1000000#)\n{-# NOINLINE aw2 #-}\naw2 = I# (case addWordC# 5## 7## of (# w, c #) -> word2Int# w +# c *# 1000000#)\n{-# NOINLINE sw1 #-}\nsw1 = I# (case subWordC# 0## 1## of (# w, c #) -> word2Int# w +# c *# 1000000#)\n{-# NOINLINE sw2 #-}\nsw2 = I# (case subWordC# 10## 3## of (# w, c #) -> word2Int# w +# c *# 1000000#)\n{-# NOINLINE pw1 #-}\npw1 = I# (case plusWord2# 18446744073709551615## 1## of (# hi, lo #) -> word2Int# hi *# 1000000# +# word2Int# lo)\n{-# NOINLINE pw2 #-}\npw2 = I# (case plusWord2# 5## 7## of (# hi, lo #) -> word2Int# hi *# 1000000# +# word2Int# lo)\n{-# NOINLINE ti1 #-}\nti1 = I# (case timesInt2# 1000# 2000# of (# f, hi, lo #) -> lo +# hi *# 1000# +# f *# 1000000#)\n{-# NOINLINE ti2 #-}\nti2 = I# (case timesInt2# (-3#) 4# of (# f, hi, lo #) -> lo +# hi *# 1000# +# f *# 1000000#)\n{-# NOINLINE qr1 #-}\nqr1 = I# (case quotRemWord2# 0## 100## 7## of (# q, r #) -> word2Int# q *# 1000# +# word2Int# r)\n{-# NOINLINE qr2 #-}\nqr2 = I# (case quotRemWord2# 1## 0## 4611686018427387904## of (# q, r #) -> word2Int# q *# 1000# +# word2Int# r)\n{-# NOINLINE of1 #-}\nof1 = I# (100# +# mulIntMayOflo# 3# 4#)\n{-# NOINLINE baOps #-}\nbaOps = I# (case newPinnedByteArray# 4# realWorld# of\n  (# s1, a #) -> case writeInt8Array# a 0# (intToInt8# 200#) s1 of\n    s2 -> case writeInt8Array# a 1# (intToInt8# 5#) s2 of\n      s3 -> case newByteArray# 4# s3 of\n        (# s4, b #) -> case writeInt8Array# b 0# (intToInt8# 199#) s4 of\n          s5 -> case writeInt8Array# b 1# (intToInt8# 5#) s5 of\n            s6 -> case unsafeFreezeByteArray# a s6 of\n              (# s7, fa #) -> case unsafeFreezeByteArray# b s7 of\n                (# s8, fb #) -> case copyMutableByteArrayNonOverlapping# a 0# b 2# 2# s8 of\n                  s9 -> case copyByteArrayToAddr# fa 0# (mutableByteArrayContents# b) 0# s9 of\n                    s10 -> case readInt8Array# b 2# s10 of\n                      (# _, cp #) -> case readInt8Array# b 0# s10 of\n                        (# _, ca #) -> compareByteArrays# fa 0# fb 0# 2# *# 100000# +# compareByteArrays# fb 0# fa 0# 2# *# 10000# +# compareByteArrays# fa 1# fb 1# 1# *# 1000# +# isByteArrayPinned# fa *# 100# +# isByteArrayPinned# fa *# 10# +# int8ToInt# cp +# int8ToInt# ca)\n{-# NOINLINE strictSum #-}\nstrictSum !x !y = I# (x +# y)\n{-# NOINLINE useLocal #-}\nuseLocal = let f !x !y = x +# y in I# (f 40# 2#)\n'
MAIN = '{-# LANGUAGE MagicHash #-}\nmodule Main where\nimport GHC.Exts\nimport Lib\n{-# NOINLINE entry #-}\nentry :: Int\nentry = aw1 + aw2 + sw1 + sw2 + pw1 + pw2 + ti1 + ti2 + qr1 + qr2 + of1 + baOps + strictSum 20# 22# + useLocal * 1000\nmain :: IO ()\nmain = print entry\n'
EXPECTED = "5149159"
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
class BigNatByteArrayTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w279s8a-"); cls.work = Path(cls.tmp.name)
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
    def test_regression_bignat_bytearray_jar(self) -> None:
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
            text = owned.read_text(encoding="utf-8"); self.assertNotIn('rawSystem "ghc"', text)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        clos = OWNED[1].read_text(encoding="utf-8"); emit = OWNED[0].read_text(encoding="utf-8")
        for n in ("bigNatWordPrimops", "quotRemWord2#", "pinnedByteArrayPrimops", "workerCallPlan"): self.assertIn(n, clos)
        for n in ("Closure.isBigNatWordPrimop", "Closure.isPinnedByteArrayPrimop", "Closure.workerCallPlan", "compareByteArrays#", "quotRemWord2"): self.assertIn(n, emit)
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
