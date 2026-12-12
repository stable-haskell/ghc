#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037: JvmEmitVerify production-ABI preflight triad (INV-QUAL-007).

Regression: the bridge gate admitted production-shaped classes by prefix
(bridge/ exemption, mstg/prod owners), so a guest-shaped class extending
bridge/rt/Code or java/lang/Object passed with no exact superclass check.
Positive (+): synthetic production guest (super ghcjvm/rts/Code, allowlisted
refs) plus named Object host; wide-Con companion, direct-worker ref, and one
real boot-archive guest (also under real Loader.check). Negative (-): bridge
super, unnamed Object host, name mismatch, Dispatcher/System refs, bad and
malformed descriptors, missing/Code-super hosts, plus malformed/truncated
inputs (8-byte header, 30-byte cut pool, bad first pool tag) and fake-host
bypass attempts (truncated listed host, listed host declaring another name),
all fail closed. Optional ghc-width leg (env GHC_JVM_EXE_GHC) runs the pinned
--rts-abi=production and default bridge entries through the same gate.
Limits: synthetic guests are header/pool-only (no methods/Code/StackMapTable),
so verifier, <clinit> and bootstrap behaviour are not claimed here; the real
Loader.check leg covers only the one boot class below; the exe:ghc leg is
env-optional; truncation cuts one synthetic guest at fixed offsets, not a fuzz corpus. Boot jar via BOOT_ARCHIVE_JAR or repo-relative .build paths.
"""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
ROOT = Path(__file__).resolve().parents[2]
HARNESS = r"""
module Main (main) where
import qualified Data.ByteString as BS
import Data.Word (Word8)
import JvmEmitVerify (verifyProductionAbiClasses)
import System.Environment (getArgs)
u2 :: Int -> [Word8]
u2 n = [fromIntegral (n `div` 256), fromIntegral (n `mod` 256)]
utf8 :: String -> [Word8]
utf8 s = 1 : u2 (length s) ++ map (fromIntegral . fromEnum) s
clsE :: Int -> [Word8]
clsE i = 7 : u2 i
ntE :: Int -> Int -> [Word8]
ntE a b = 12 : u2 a ++ u2 b
mrE :: Int -> Int -> [Word8]
mrE a b = 10 : u2 a ++ u2 b
mkClass :: String -> String -> [String] -> [String] -> [(String,String,String)] -> BS.ByteString
mkClass owner sup refs descs members = BS.pack bytes where
  us = [owner,sup] ++ refs ++ descs ++ concatMap (\(o,n,d) -> [o,n,d]) members ++ ["x"]
  ix s = length (takeWhile (/= s) us) + 1
  cn = [owner,sup] ++ refs ++ map (\(o,_,_) -> o) members
  ce s = length us + length (takeWhile (/= s) cn) + 1
  nts = [(ix "x",ix d) | d <- descs] ++ [(ix n,ix d) | (_,n,d) <- members]
  mrs = [(ce o, length us + length cn + length descs + i + 1) | (i,(o,_,_)) <- zip [0..] members]
  es = map utf8 us ++ map (clsE . ix) cn ++ map (uncurry ntE) nts ++ map (uncurry mrE) mrs
  bytes = [0xCA,0xFE,0xBA,0xBE,0,0,0,69] ++ u2 (1 + length es) ++ concat es
          ++ u2 0x21 ++ u2 (ce owner) ++ u2 (ce sup) ++ u2 0 ++ u2 0 ++ u2 0 ++ u2 0
showV :: [String] -> [(String, BS.ByteString)] -> String
showV hs cs = case verifyProductionAbiClasses hs cs of Left e -> "LEFT " ++ e; Right _ -> "RIGHT"
guest :: String -> String -> [String] -> BS.ByteString
guest o s r = mkClass o s r [] []
hostGuest :: BS.ByteString
hostGuest = guest "mstg/prod/Main$Host" "java/lang/Object" ["java/lang/Object","java/lang/System","ghcjvm/rts/Dispatcher"]
pair :: [(String, BS.ByteString)]
pair = [("mstg/prod/Main", guest "mstg/prod/Main" "ghcjvm/rts/Code" ["ghcjvm/rts/Code","ghcjvm/rts/Info","ghcjvm/rts/Fiber","java/lang/String","java/lang/Long","mstg/prod/Main$Comp"]), ("mstg/prod/Main$Host", hostGuest)]
gm :: BS.ByteString
gm = guest "mstg/prod/Main" "ghcjvm/rts/Code" ["ghcjvm/rts/Code"]
badtag :: BS.ByteString -> BS.ByteString
badtag b = BS.pack (take 10 (BS.unpack b :: [Word8]) ++ [99] ++ drop 11 (BS.unpack b))
main :: IO ()
main = do
  args <- getArgs
  inputs <- case args of
    "files" : _ : rest -> files rest
    _ -> pure []
  putStrLn (case args of
    ["pair"] -> showV ["mstg/prod/Main$Host"] pair
    ["pair-nohost"] -> showV [] pair
    ["host-missing"] -> showV ["mstg/prod/Nope$Host"] pair
    ["host-super"] -> showV ["mstg/prod/Main$Host"] [("mstg/prod/Main", gm), ("mstg/prod/Main$Host", guest "mstg/prod/Main$Host" "ghcjvm/rts/Code" ["ghcjvm/rts/Code"])]
    ["con"] -> showV [] [("hs/main/M$W", guest "hs/main/M$W" "ghcjvm/rts/Con" ["ghcjvm/rts/Con","java/lang/IndexOutOfBoundsException","ghcjvm/rts/Closure","java/lang/Object"])]
    ["bridge"] -> showV [] [("bridge/Lib", guest "bridge/Lib" "bridge/rt/Code" ["bridge/rt/Code"])]
    ["mismatch"] -> showV [] [("mstg/prod/Other", gm)]
    ["desc-bad"] -> showV [] [("mstg/prod/Main", mkClass "mstg/prod/Main" "ghcjvm/rts/Code" ["ghcjvm/rts/Code"] ["(Lghcjvm/rts/Dispatcher;)V"] [])]
    ["worker"] -> showV [] [("hs/main/A", mkClass "hs/main/A" "ghcjvm/rts/Code" ["ghcjvm/rts/Code","hs/main/B"] [] [("hs/main/B","b0$sdirect","(Lghcjvm/rts/Fiber;J)I")])]
    ["worker-bad"] -> showV [] [("hs/main/A", mkClass "hs/main/A" "ghcjvm/rts/Code" ["ghcjvm/rts/Code","hs/main/B"] [] [("hs/main/B","evil","(Lghcjvm/rts/Fiber;J)I")])]
    ["sys-ref"] -> showV [] [("mstg/prod/Main", guest "mstg/prod/Main" "ghcjvm/rts/Code" ["ghcjvm/rts/Code","java/lang/System"])]
    ["desc-malformed"] -> showV [] [("mstg/prod/Main", mkClass "mstg/prod/Main" "ghcjvm/rts/Code" ["ghcjvm/rts/Code"] ["(Lghcjvm/rts/Fiber"] [])]
    ["con-desc-ioobe"] -> showV [] [("hs/main/M$W", mkClass "hs/main/M$W" "ghcjvm/rts/Con" ["ghcjvm/rts/Con"] ["(Ljava/lang/IndexOutOfBoundsException;)V"] [])]
    ["bad-class-index"] -> showV [] [("mstg/prod/Main", BS.take (BS.length gm - 16) gm <> BS.pack [0,0] <> BS.drop (BS.length gm - 14) gm)]
    ["trunc-short"] -> showV [] [("mstg/prod/Main", BS.take 8 gm)]
    ["trunc-pool"] -> showV [] [("mstg/prod/Main", BS.take 30 gm)]
    ["badtag"] -> showV [] [("mstg/prod/Main", badtag gm)]
    ["fake-host-trunc"] -> showV ["mstg/prod/Main$Host"] [("mstg/prod/Main$Host", BS.take 30 hostGuest)]
    ["fake-host-mismatch"] -> showV ["mstg/prod/Main$Host"] [("mstg/prod/Main$Host", guest "mstg/prod/Other" "java/lang/Object" ["java/lang/Object"])]
    ("files" : csv : _) -> showV (hosts csv) inputs
    _ -> "LEFT usage")
  where
    hosts csv = if null csv then [] else csvs csv
    csvs s = case break (== ',') s of (h, []) -> [h | not (null h)]; (h, _ : r) -> h : csvs r
    files [] = pure []
    files [_] = fail "unpaired class name"
    files (n : p : ps) = do
      bytes <- BS.readFile p
      more <- files ps
      pure ((n, bytes) : more)
"""
PROBE = """import ghcjvm.rts.Loader;
import java.nio.file.*;
public class LoaderProbe {
  public static void main(String[] a) throws Exception {
    Loader.check(a[0], a[0], Files.readAllBytes(Path.of(a[1])));
    System.out.println("LOADER-OK");
  }
}
"""
def run(cmd, cwd, timeout=300, env=None):
    if sys.platform == "darwin" and Path(cmd[0]).name in ("harness", "java"):
        policy = ('(version 1)(allow default)(deny network*)(deny file-write*)'
                  f'(allow file-write* (subpath "{cwd.resolve()}") (literal "/dev/null"))'
                  '(deny file-read* (subpath "/Users"))')
        cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout, env=env)
def find_java():
    c = ([os.path.join(os.environ["JAVA_HOME"], "bin", "java")] if os.environ.get("JAVA_HOME") else [])
    return next((x for x in c + sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/java")) + [shutil.which("java") or ""] if x and Path(x).is_file()), "")
def find_ghc():
    g = sorted(glob.glob("/nix/store/*ghc-9.14.1*/bin/ghc"))
    return g[0] if g else (shutil.which("ghc") or "")
def boot_jar():
    env = os.environ.get("BOOT_ARCHIVE_JAR")
    cands = ([Path(env)] if env else []) + [ROOT / ".build/boot-archive/boot-archive.jar", ROOT / "../../boot-archive/boot-archive.jar"]
    return next((c for c in cands if c.is_file()), None)
class ProductionAbiPreflightTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = tempfile.TemporaryDirectory(prefix="abi-preflight-"); cls.addClassCleanup(cls.tmp.cleanup)
        cls.work = Path(cls.tmp.name); cls.java = find_java(); assert cls.java, "java25 not found"
        ghc = find_ghc(); assert ghc and Path(ghc).is_file(), "pinned GHC 9.14 not found"
        src = cls.work / "Main.hs"; src.write_text(HARNESS); (cls.work / "obj").mkdir()
        cls.harness = cls.work / "harness"
        r = run([ghc, "-O0", "-Wall", "-Werror", f"-i{ROOT / 'native-hs/mstg'}", "-outputdir", str(cls.work / "obj"), "-package", "bytestring", "-package", "containers", str(src), "-o", str(cls.harness)], cls.work)
        assert r.returncode == 0 and cls.harness.is_file(), (r.stdout + r.stderr)[-3000:]
    def mode(self, *args):
        p = run([str(self.harness), *args], self.work); self.assertEqual(p.returncode, 0, (p.stdout + p.stderr)[-2000:]); return p.stdout.strip()
    def test_positive_pair_con_worker(self):
        for m in ("pair", "con", "worker"): self.assertEqual(self.mode(m), "RIGHT", m)
    def test_negative_exact_regression(self):
        cases = [("bridge", "guest class bridge/Lib superclass"), ("pair-nohost", "superclass must be ghcjvm/rts/Code or ghcjvm/rts/Con, got java/lang/Object"), ("mismatch", "entry-name mismatch"), ("desc-bad", "descriptor references ghcjvm/rts/Dispatcher"), ("sys-ref", "references java/lang/System"), ("worker-bad", "references hs/main/B"), ("host-missing", "host class mstg/prod/Nope$Host missing"), ("host-super", "host class mstg/prod/Main$Host superclass must be java/lang/Object"), ("desc-malformed", "descriptor references <malformed-descriptor>"), ("con-desc-ioobe", "descriptor references java/lang/IndexOutOfBoundsException"), ("bad-class-index", "is not structurally complete"), ("trunc-short", "class file too short"), ("trunc-pool", "is not structurally complete"), ("badtag", "is not structurally complete"), ("fake-host-trunc", "is not structurally complete"), ("fake-host-mismatch", "entry-name mismatch")]
        for m, needle in cases:
            with self.subTest(mode=m): self.assertIn(needle, self.mode(m))
    def test_positive_real_boot_guest_and_loader_check(self):
        boot = boot_jar()
        if boot is None: self.skipTest("boot-archive.jar not available")
        name = "hs/ghc-internal/GHC/Internal/Bignum/Backend"
        with zipfile.ZipFile(boot) as zf: data = zf.read(name + ".class")
        f = self.work / "Boot.class"; f.write_bytes(data); self.assertEqual(self.mode("files", "", name, str(f)), "RIGHT")
        shutil.copyfile(os.environ.get("GHC_JVM_RTS_JAR", ROOT / ".build/jvm/ghc-jvm-rts.jar"), self.work / "rts.jar")
        (self.work / "LoaderProbe.java").write_text(PROBE)
        j = run([str(Path(self.java).parent / "javac"), "-cp", "rts.jar", "LoaderProbe.java"], self.work)
        self.assertEqual(j.returncode, 0, j.stderr)
        p = run([self.java, "-Xverify:all", "-Xmx192m", "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData",
                 "-cp", "rts.jar:.", "LoaderProbe", name, str(f)], self.work)
        self.assertEqual(p.returncode, 0, (p.stdout + p.stderr)[-2000:]); self.assertIn("LOADER-OK", p.stdout)
    def test_ghc_width_production_and_bridge(self):
        exe = os.environ.get("GHC_JVM_EXE_GHC", "")
        if not exe or not Path(exe).is_file(): self.skipTest("GHC_JVM_EXE_GHC not set")
        (self.work / "Lib.hs").write_text("{-# LANGUAGE MagicHash #-}\nmodule Lib where\nimport GHC.Prim (Int#, (+#))\nanswer :: Int# -> Int#\nanswer x = x +# 1#\n")
        pdir = self.work / "jarclasses"; pdir.mkdir()
        for tag, extra in (("prod", ["--rts-abi=production"]), ("bridge", [])):
            jar = self.work / f"Lib-{tag}.jar"
            p = run([exe, "--target=jvm", *extra, "--make", "-c", "-o", str(jar), "Lib.hs"], self.work, timeout=600, env=dict(os.environ))
            self.assertEqual(p.returncode, 0, (p.stdout + p.stderr)[-2000:])
            args = ["files", ""]
            with zipfile.ZipFile(jar) as zf:
                for e in zf.namelist():
                    if e.endswith(".class"):
                        f = pdir / (tag + "-" + e.replace("/", "_")); f.write_bytes(zf.read(e)); args += [e[:-6], str(f)]
            out = self.mode(*args)
            self.assertEqual(out, "RIGHT", out) if tag == "prod" else self.assertTrue(out.startswith("LEFT production-abi:"), out)
if __name__ == "__main__":
    unittest.main()
