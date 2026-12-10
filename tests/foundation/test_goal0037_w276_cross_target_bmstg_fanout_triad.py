#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w276 single-.bmstg multi-target fanout triad (INV-QUAL-007).
Regression: alpha-variant producers froze different .bmstg streams, so one
shared stream did not fan out bit-identically; loadBootModules thawed boot
modules with no canonical/lint boundary. (+) one shared canonical .bmstg
decoded once fans out byte-identical to jvm/clr/llvm-bc/wasmgc repeatedly
and from alpha variants; multi-module boot archive links reversed-identical
and runs -Xverify:all -> 177. (-) bad streams/dup/cross/unknown boot fail.
"""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
MSTG, DRV = ROOT / "native-hs/mstg", ROOT / "native-hs/driver"
BUILD, BIN, OBJ = ROOT / ".build/w276-s8d/harness", ROOT / ".build/w276-s8d/harness-bin", ROOT / ".build/w276-s8d/obj"
LIB = "module Lib where\nimport Data.List (foldl')\n{-# NOINLINE fib #-}\nfib :: Int -> Int\nfib 0 = 0\nfib 1 = 1\nfib n = fib (n - 1) + fib (n - 2)\n{-# NOINLINE total #-}\ntotal :: [Int] -> Int\ntotal xs = foldl' (+) 0 xs\n"
BOOT = "{-# LANGUAGE MagicHash #-}\nmodule BootProbeLib where\nimport GHC.Exts\n{-# NOINLINE probeAdd #-}\nprobeAdd :: Int# -> Int# -> Int#\nprobeAdd x y = x +# y\n"
MAIN = "{-# LANGUAGE MagicHash #-}\nmodule Main where\nimport GHC.Exts\nimport Lib (fib, total)\nimport BootProbeLib (probeAdd)\n{-# NOINLINE entry #-}\nentry :: Int\nentry = I# (probeAdd 100# 7#) + fib 10 + total [1, 2, 3, 4, 5]\nmain :: IO ()\nmain = print entry\n"
HARNESS = r'''
module Main (main) where
import qualified Data.ByteString as BS
import MstgAst
import MstgCodec (freezeBinary)
import PureJvmBootLinker (BootLinkStats(..), compileHsToMstg, checkDuplicateBootModules, checkMstgTargets, decodeBootModuleFile, defaultBootLinkSpec, GhcToolchain(..), linkWorkloadJar, loadBootModules)
import StgMultiTargetPipeline
import UnifiedMstgPhasePipe (decodeBmstgStreamChecked, decodeBmstgStreamCheckedSafe, encodeBmstgBytes)
import System.Directory (createDirectory, doesDirectoryExist)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath ((</>), takeFileName)
import System.IO (hPutStrLn, stderr)
failWith :: String -> IO a; failWith m = hPutStrLn stderr m >> exitFailure
both :: String -> Either String a -> IO a; both l r = case r of Left e -> failWith (l ++ ": " ++ e); Right x -> return x
isL :: Either a b -> Bool; isL (Left _) = True; isL (Right _) = False
check :: String -> Bool -> IO (); check n ok = if ok then putStrLn ("OK " ++ n) else failWith ("FAIL " ++ n)
lid :: String -> Integer -> MstgIdent; lid n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
topId :: String -> MstgIdent; topId n = MstgIdent (Just "probe") (Just "Main") "v" n Nothing Nothing
mkMod :: Integer -> MstgModule; mkMod o = MstgModule "probe" "Main" "jvm25" "3.0" [] [] [] [] []
  [MBindGroup False [MstgBind (MstgBinder (topId "entry") [MstgRep "int"] (Just False))
    (MClosure "updatable" "dont-care" [] [] (MLet False [MstgBind (MstgBinder (lid "x" o) [MstgRep "int"] (Just False))
      (MClosure "updatable" "dont-care" [] [] (MLit (NumberLit "int" "41")) (Just [MstgRep "int"]) Nothing)]
      (MVar (lid "x" o)))
      (Just [MstgRep "int"]) Nothing)]]
tgts :: [MultiTarget]; tgts = [TargetJvmJar, TargetCilDll, TargetLlvmBc, TargetWasmGc]
optsN :: PipelineOpts; optsN = PipelineOpts "entry" tgts False True
fanout :: MultiTarget -> BS.ByteString -> IO BS.ByteString; fanout t shared = both "fan" (compileBmstgStreamToTarget optsN t shared)
main :: IO (); main = do
  (mode : args) <- getArgs
  case mode of
    "fanout" -> do
      let (a, b) = (mkMod 7, mkMod 999); shared = encodeBmstgBytes a
      check "alpha-encode-identical" (shared == encodeBmstgBytes b)
      mm <- both "decode-once" =<< decodeBmstgStreamCheckedSafe shared
      check "decode-reencode-identical" (encodeBmstgBytes mm == shared)
      da <- both "da" (decodeBmstgStreamChecked (freezeBinary a)); db <- both "db" (decodeBmstgStreamChecked (freezeBinary b))
      check "decode-alpha-identical" (da == db && encodeBmstgBytes da == shared)
      mapM_ (\t -> do x1 <- fanout t shared; x2 <- fanout t shared; xb <- fanout t (encodeBmstgBytes b)
                      check ("fanout-" ++ targetName t) (x1 == x2 && x1 == xb)
                      BS.writeFile (args !! 0 </> ("a" ++ targetSuffix t)) x1) tgts
    "link" -> do
      contents <- mapM (\p -> do c <- readFile p; pure (takeFileName p, c)) (drop 4 args)
      pairs <- both "ghc" =<< compileHsToMstg (GhcToolchain (args !! 0) "-O1") (args !! 1) contents
      let bootDir = args !! 1 </> "boot-archive"
          user = [m | (n, m) <- pairs, n /= "BootProbeLib"]; spec = defaultBootLinkSpec "Main.entry"
      exists <- doesDirectoryExist bootDir; if exists then pure () else createDirectory bootDir
      mapM_ (\(n, m) -> BS.writeFile (bootDir </> (n ++ ".bmstg")) (encodeBmstgBytes m)) pairs
      loaded <- both "load-boot" =<< loadBootModules bootDir 10
      let lboot = [m | m <- loaded, mstgName m == "BootProbeLib"]
      check "boot-archive-loaded" (length loaded == 3 && length lboot == 1 && map mstgName loaded == ["BootProbeLib", "Lib", "Main"])
      (j1, s1) <- both "link1" (linkWorkloadJar spec user lboot)
      (j2, _) <- both "link2" (linkWorkloadJar spec (reverse user) (reverse lboot))
      BS.writeFile (args !! 2) j1; BS.writeFile (args !! 3) j2
      check "link-reversed-identical" (j1 == j2)
      check "link-stats" (blsBootModulesLinked s1 == 1 && blsBootModulesTotal s1 == 1)
    "neg" -> do
      let shared = encodeBmstgBytes (mkMod 7); trunc = BS.take (BS.length shared - 3) shared
      bads <- mapM decodeBmstgStreamCheckedSafe [BS.empty, trunc, shared `BS.append` BS.pack [0], BS.pack [0x58] `BS.append` BS.drop 1 shared]
      check "bad-streams-refused" (all isL bads)
      check "fanout-truncated-refused" (isL (compileBmstgStreamToTarget optsN TargetJvmJar trunc)); check "boot-archive-checked" (isL (decodeBootModuleFile "x.bmstg" trunc) && not (isL (decodeBootModuleFile "x.bmstg" shared)))
      case decodeBmstgStreamChecked shared of
        Right mm -> do
          let cross = mm { mstgName = "BootX", mstgTarget = "clr10" }
              unk = mm { mstgName = "BootY", mstgTarget = "bogus" }
          check "dup-boot-refused" (isL (checkDuplicateBootModules [mm, mm]))
          check "cross-target-refused" (isL (checkMstgTargets [mm, cross]))
          check "unknown-target-refused" (isL (checkMstgTargets [unk]))
          check "link-dup-boot-refused" (isL (linkWorkloadJar (defaultBootLinkSpec "Main.entry") [mm] [mm, mm]))
          check "link-cross-boot-refused" (isL (linkWorkloadJar (defaultBootLinkSpec "Main.entry") [mm] [cross]))
        Left e -> failWith ("neg-decode: " ++ e)
    _ -> failWith ("unknown mode " ++ mode)
'''
def run(cmd, timeout=1200, inp=None, env=None): return subprocess.run(cmd, capture_output=True, timeout=timeout, input=inp, env=env)  # bounded
def pinned_ghc() -> str:
    if os.environ.get("PINNED_GHC"): return os.environ["PINNED_GHC"]
    hits = sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc")); return hits[-1] if hits else shutil.which("ghc") or ""
def build() -> str:
    ghc = pinned_ghc(); assert ghc, "pinned GHC 9.14 not found"
    libdir = run([ghc, "--print-libdir"], 60).stdout.decode().strip()
    owned = [MSTG / "UnifiedMstgPhasePipe.hs", MSTG / "StgMultiTargetPipeline.hs", DRV / "PureJvmBootLinker.hs", Path(__file__)]
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in owned):
        return libdir
    BUILD.parent.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    src = OBJ / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    dirs = [ROOT / "native-hs" / d for d in ("driver", "mstg", "clr", "codegen", "declscc", "frontend-tools", "ghcd", "jstg", "llvm", "native-cli", "plan", "wasmgc")] + [ROOT / "frontend/src"]
    pkgs = [x for p in ("base", "bytestring", "containers", "directory", "filepath", "process", "unix", "ghc", "ghc-boot", "time") for x in ("-package", p)]
    r = run([ghc, "--make", "-O1", "-Wall", "-Werror", "-Wcompat", "-Wno-error=pattern-namespace-specifier", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
             "-threaded", "-rtsopts", "-hide-all-packages", *pkgs, *[f"-i{d}" for d in dirs],
             "-main-is", "Main", str(src), "-outputdir", str(OBJ), "-o", str(BIN)], 3600)
    assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode(errors="ignore")
    return libdir
class CrossTargetBmstgFanoutTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.libdir = build(); cls.tmp = Path(tempfile.mkdtemp(prefix="w276-s8d-")); cls.java = shutil.which("java") or ""; assert cls.java
    @classmethod
    def tearDownClass(cls): shutil.rmtree(cls.tmp, ignore_errors=True)
    def harness(self, *a, inp=None):
        r = run([str(BIN), *a], 900, inp=inp); self.assertEqual(r.returncode, 0, r.stderr[-2000:]); return r  # noqa
    def test_regression_alpha_shared_stream_fanout(self):
        magic = {"a.jar": b"PK\x03\x04", "a.dll": b"MZ", "a.bc": b"BC\xc0\xde", "a.wasm": b"\x00asm"}
        out = self.harness("fanout", str(self.tmp))
        for name, m in magic.items(): self.assertEqual((self.tmp / name).read_bytes()[:len(m)], m, name)
        for marker in (b"alpha-encode-identical", b"decode-reencode-identical", b"decode-alpha-identical", b"fanout-jvm-jar", b"fanout-cil-dll", b"fanout-llvm-bc", b"fanout-wasm-gc"): self.assertIn(b"OK " + marker, out.stdout)
    def test_positive_multimodule_boot_archive_link(self):
        src = self.tmp / "src"; src.mkdir(exist_ok=True)
        for name, text in (("Lib.hs", LIB), ("BootProbeLib.hs", BOOT), ("Main.hs", MAIN)): (src / name).write_text(text, encoding="utf-8")
        j1, j2 = self.tmp / "a.jar", self.tmp / "b.jar"
        out = self.harness("link", self.libdir, str(self.tmp / "mstg"), str(j1), str(j2),
                           str(src / "Lib.hs"), str(src / "BootProbeLib.hs"), str(src / "Main.hs"))
        for marker in (b"boot-archive-loaded", b"link-reversed-identical", b"link-stats"): self.assertIn(b"OK " + marker, out.stdout)
        self.assertEqual(j1.read_bytes(), j2.read_bytes())
        runj = run([self.java, "-Xverify:all", "-jar", str(j1)], 300); self.assertEqual(runj.returncode, 0, runj.stderr[-2000:])
        self.assertEqual(runj.stdout.decode().strip(), "177")
        jp = self.tmp / "JavaProbe.java"; jp.write_text("final class JavaProbe { public static void main(String[] a) { System.out.println(Probe.class.getSimpleName()); } }\nfinal class Probe {}\n", encoding="utf-8")
        cp = cached_javac([jp])
        self.assertEqual(run([self.java, "-cp", str(cp), "JavaProbe"], 120).stdout.decode().strip(), "Probe")
    def test_negative_fail_closed(self):
        out = self.harness("neg")
        for marker in (b"bad-streams-refused", b"fanout-truncated-refused", b"boot-archive-checked", b"dup-boot-refused", b"cross-target-refused", b"unknown-target-refused", b"link-dup-boot-refused", b"link-cross-boot-refused"): self.assertIn(b"OK " + marker, out.stdout)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__": unittest.main()
