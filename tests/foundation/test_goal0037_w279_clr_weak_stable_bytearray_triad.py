#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W279 triad (INV-QUAL-007): CLR mkWeak#/deRefWeak#/makeStablePtr#/copyByteArray#/setByteArray#.
Regression: deRefWeak# rode the RTS DeRefPair carrier (target, alive) while GHC 9.14 returns
(# State#, Int# alive, a #), so the alive binder unboxed the target lane (sim: unbox.any VNull)
and makeStablePtr# called HsStablePtr.StableNew whose RTS body threw the native sentinel on a
real CLR. Positive: real .hs entries sim-evaluate (weak alive+dead, stable deref+eq, BA fill/copy/
index readback), the dll verifies (PeCliVerifier), and the IO program runs under dotnet ==
native oracle ("ok-83"). Negative: truncated dll and unknown sim method fail closed."""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
FLAGS = ["-Wall", "-Werror", "-Wno-error=pattern-namespace-specifier", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
_JAVA_FIRST: list[str] = []
def find_tool(env, which, default):
    if not _JAVA_FIRST:
        d = ROOT / ".build/w279-s9c/javaprobe"; d.mkdir(parents=True, exist_ok=True); s = d / "Probe.java"; s.write_text("public class Probe {}\n", encoding="utf-8"); cached_javac([s]); _JAVA_FIRST.append("java")
    e = os.environ.get(env, ""); hits = sorted(glob.glob(default))
    return e if e and Path(e).is_file() else (hits[0] if hits else shutil.which(which))
def find_ghc():
    pin = "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"
    return pin if Path(pin).is_file() else find_tool("PINNED_GHC914", "ghc", "/nix/store/*ghc-9.14*/bin/ghc")
def find_dotnet(): return find_tool("DOTNET", "dotnet", "/nix/store/*dotnet-sdk-wrapped-10*/bin/dotnet")
HS_ENTRIES = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Entries where
import GHC.Exts; import GHC.Types (Int(..))
fin :: State# RealWorld -> (# State# RealWorld, Int #); fin s = (# s, I# 33# #)
entryWeak :: Int
entryWeak = case mkWeak# (I# 11#) (I# 22#) fin realWorld# of (# s1, wk #) -> case deRefWeak# wk s1 of (# s2, alive, _tv #) -> case finalizeWeak# wk s2 of (# s3, _ran, _fin2 #) -> case deRefWeak# wk s3 of (# _s4, alive2, _tv2 #) -> I# (alive +# alive2)
entryStable :: Int
entryStable = case makeStablePtr# (I# 9#) realWorld# of (# s1, sp #) -> case deRefStablePtr# sp s1 of (# s2, v #) -> case eqStablePtr# sp sp of b -> case v of I# n -> I# (n +# b)
entryBA :: Int
entryBA = case newByteArray# 16# realWorld# of (# s1, marr #) -> case setByteArray# marr 2# 3# 65# s1 of s2 -> case unsafeFreezeByteArray# marr s2 of (# s3, barr #) -> case newByteArray# 16# s3 of (# s4, marr2 #) -> case copyByteArray# barr 2# marr2 5# 3# s4 of s5 -> case unsafeFreezeByteArray# marr2 s5 of (# _s6, barr2 #) -> case indexWord8Array# barr2 5# of w -> I# (word2Int# (word8ToWord# w))
"""
HS_MAIN = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where
import GHC.Exts; import GHC.Internal.Types (IO(..), Int(..))
import System.Exit (exitFailure)
fin :: State# RealWorld -> (# State# RealWorld, () #); fin s = (# s, () #)
weakVal :: IO Int
weakVal = IO $ \s0 -> case mkWeak# (I# 42#) (I# 7#) fin s0 of (# s1, w #) -> case deRefWeak# w s1 of (# s2, alive, v #) -> case v of I# n -> (# s2, I# (alive +# n) #)
stableVal :: IO Int
stableVal = IO $ \s0 -> case makeStablePtr# (I# 9#) s0 of (# s1, sp #) -> case deRefStablePtr# sp s1 of (# s2, v #) -> case eqStablePtr# sp sp of b -> case v of I# n -> (# s2, I# (n +# b) #)
runBA :: IO Int
runBA = IO $ \s0 -> case newByteArray# 16# s0 of (# s1, marr #) -> case setByteArray# marr 2# 3# 65# s1 of s2 -> case unsafeFreezeByteArray# marr s2 of (# s3, barr #) -> case newByteArray# 16# s3 of (# s4, marr2 #) -> case copyByteArray# barr 2# marr2 5# 3# s4 of s5 -> case unsafeFreezeByteArray# marr2 s5 of (# s6, barr2 #) -> case indexWord8Array# barr2 5# of w -> (# s6, I# (word2Int# (word8ToWord# w)) #)
main :: IO ()
main = do a <- weakVal; b <- stableVal; c <- runBA; if a + b + c == 83 then putStrLn "ok-83" else exitFailure
"""
PROBE_HS = r"""module Main (main) where
import Control.Monad (unless); import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf); import qualified Data.ByteString as BS
import System.Environment (getArgs); import System.Exit (exitFailure)
import System.FilePath (takeDirectory); import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)
import CilDllWriter (writeRuntimeConfig); import CilSimOracle (OracleValue (..), evalMethod)
import InTreeMstgPipeline (CompiledModule (..), InTreeConfig (..), compileHsToMstg, defaultInTreeConfig)
import MstgToCilDll (mstgToDll, mstgModulesToDllEntry); import PeCliVerifier (verifyDll)
rep :: IORef Int -> String -> Bool -> String -> IO ()
rep ref nm ok dt = do modifyIORef' ref (\n -> if ok then n else n + 1); putStrLn ("W279 " ++ nm ++ " " ++ (if ok then "PASS " else "FAIL ") ++ take 180 dt)
cfgP :: FilePath -> FilePath; cfgP p = take (length p - 4) p ++ ".runtimeconfig.json"
isRef :: Either String OracleValue -> Bool; isRef (Right (VRef _)) = True; isRef _ = False
main :: IO ()
main = do
  hSetBuffering stdout LineBuffering; ref <- newIORef (0 :: Int)
  [entriesHs, mainHs, dllOut, libdir, workDir] <- getArgs
  let cfgE = (defaultInTreeConfig workDir) { itcEntry = "entryWeak", itcOptPasses = Just [], itcLint = False, itcVerifyCommute = False, itcLibdir = Just libdir, itcGhcArgs = ["-O1", "-i" ++ takeDirectory entriesHs] }
  ce <- compileHsToMstg cfgE [entriesHs]
  case ce of
    Left e -> rep ref "r-stgtomstg" False e
    Right [cm] -> case mstgToDll (cmDirect cm) of
      Left e -> rep ref "r-dll" False e
      Right dll -> do
        rep ref "r-dll" (BS.length dll > 1000) ("bytes=" ++ show (BS.length dll))
        case verifyDll dll of { Left e -> rep ref "p-verify" False e; Right _ -> rep ref "p-verify" True "" }
        rep ref "p-sim-weak" (isRef (evalMethod dll "entryWeak" [])) (show (evalMethod dll "entryWeak" []))
        rep ref "p-sim-stable" (isRef (evalMethod dll "entryStable" [])) (show (evalMethod dll "entryStable" []))
        rep ref "p-sim-ba" (isRef (evalMethod dll "entryBA" [])) (show (evalMethod dll "entryBA" []))
        case verifyDll (BS.take 120 dll) of { Left e -> rep ref "n-truncated" ("unexpected end of file" `isInfixOf` e) e; Right _ -> rep ref "n-truncated" False "ok" }
        case evalMethod dll "noSuchEntry" [] of { Left e -> rep ref "n-missing-method" True (take 80 e); Right v -> rep ref "n-missing-method" False (show v) }
    Right cms -> rep ref "r-stgtomstg" False ("modules=" ++ show (length cms))
  let cfgM = (defaultInTreeConfig workDir) { itcEntry = "main", itcOptPasses = Just [], itcLint = False, itcVerifyCommute = False, itcLibdir = Just libdir, itcGhcArgs = ["-O1", "-i" ++ takeDirectory mainHs] }
  cm2 <- compileHsToMstg cfgM [mainHs]
  case cm2 of
    Left e -> rep ref "r-main-dll" False e
    Right cms2 -> case mstgModulesToDllEntry "main" "W279WeakStable" (map cmDirect cms2) of
      Left e -> rep ref "r-main-dll" False e
      Right dll -> do BS.writeFile dllOut dll; writeFile (cfgP dllOut) (writeRuntimeConfig "W279WeakStable"); rep ref "r-main-dll" (BS.length dll > 1000) "bytes"
  readIORef ref >>= \f -> putStrLn ("W279 SUMMARY failures=" ++ show f) >> unless (f == 0) (hPutStrLn stderr "w279-probe: FAILURES" >> exitFailure)
"""
EXPECTED = ["r-dll", "p-verify", "p-sim-weak", "p-sim-stable", "p-sim-ba", "n-truncated", "n-missing-method", "r-main-dll"]; EXPECTED_STDOUT = "ok-83\n"
def _run(cmd, env, timeout, cwd=None): return subprocess.run(cmd, cwd=str(cwd or ROOT), env=env, text=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=timeout)
class SourceTests(unittest.TestCase):
    def test_owned_wiring_and_no_banned_scan(self):
        j = (ROOT / "native-hs/clr/JstgToCil.hs").read_text(encoding="utf-8")
        for n in ("lowerDeRefWeak", "valueTuple2Item2", "patchStablePtr", "stableNewMethod", "deRefWeak Lane Order"): self.assertIn(n, j)
        self.assertEqual(find_banned_git_log_s([Path(__file__), ROOT / "native-hs/clr/JstgToCil.hs"]), [])
class RuntimeTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w279-s9c-")); cls.obj = ROOT / ".build/w279-s9c/obj"; cls.bin = ROOT / ".build/w279-s9c/bin/w279-probe"; cls.obj.mkdir(parents=True, exist_ok=True); cls.bin.parent.mkdir(parents=True, exist_ok=True)
        cls.addClassCleanup(shutil.rmtree, cls.tmp, ignore_errors=True)
        probe = cls.tmp / "W279Probe.hs"; probe.write_text(PROBE_HS, encoding="utf-8"); cls.entries = cls.tmp / "Entries.hs"; cls.entries.write_text(HS_ENTRIES, encoding="utf-8"); cls.main_hs = cls.tmp / "Main.hs"; cls.main_hs.write_text(HS_MAIN, encoding="utf-8")
        cls.env = dict(os.environ); cls.ghc = find_ghc(); cls.ghc_ok = bool(cls.ghc and Path(cls.ghc).is_file()); cls.dotnet = find_dotnet()
        _sdk = "/Applications/Xcode.app/Contents/Developer/Platforms/MacOSX.platform/Developer/SDKs/MacOSX.sdk"; cls.env["LIBRARY_PATH"] = _sdk + "/usr/lib:" + os.environ.get("LIBRARY_PATH", ""); cls.env["NIX_CFLAGS_LINK"] = "-isysroot " + _sdk + " " + os.environ.get("NIX_CFLAGS_LINK", ""); cls.env["SDKROOT"] = _sdk
        cls.libdir = _run([cls.ghc, "--print-libdir"], cls.env, 60).stdout.strip() if cls.ghc_ok else ""
        cls.dll = cls.tmp / "W279WeakStable.dll"; cls.work = cls.tmp / "ghcwork"
        pkgs = ["-package", "base", "-package", "bytestring", "-package", "containers", "-package", "directory", "-package", "filepath", "-package", "process", "-package", "unix", "-package", "ghc", "-package", "ghc-boot"]
        cls.build = _run([cls.ghc, "--make", "-O1", *FLAGS, "-hide-all-packages", *pkgs, "-inative-hs/clr", "-inative-hs/mstg", "-inative-hs/jstg", "-inative-hs/codegen", "-inative-hs/llvm", "-inative-hs/wasmgc", "-inative-hs/declscc", "-inative-hs/ghcd", "-inative-hs/driver", "-inative-hs/native-cli", "-inative-hs/plan", "-ifrontend/src", "-i" + str(cls.tmp), str(probe), "-outputdir", str(cls.obj), "-o", str(cls.bin)], cls.env, 2400) if cls.ghc_ok else None
        cls.out = _run([str(cls.bin), str(cls.entries), str(cls.main_hs), str(cls.dll), cls.libdir, str(cls.work)], cls.env, 900).stdout if cls.build and cls.build.returncode == 0 else ""
        cls.native_out, cls.native_err = "", "no ghc"
        if cls.ghc_ok:
            exe = cls.tmp / "native-main"; b = _run([cls.ghc, "-O0", "-o", str(exe), str(cls.main_hs)], cls.env, 600, cwd=cls.tmp); cls.native_out = _run([str(exe)], cls.env, 120, cwd=cls.tmp).stdout if b.returncode == 0 else ""; cls.native_err = b.stderr[-2000:]
        cls.dotnet_run = None
        if cls.dotnet and cls.dll.is_file():
            env = dict(cls.env, DOTNET_CLI_TELEMETRY_OPTOUT="1", DOTNET_NOLOGO="1", DOTNET_CLI_HOME=str(cls.tmp / "dnhome"), DOTNET_SKIP_FIRST_TIME_EXPERIENCE="1"); cls.dotnet_run = _run([cls.dotnet, str(cls.dll)], env, 600, cwd=cls.tmp)
    def test_probe_builds_strict_and_passes(self):
        self.assertTrue(_JAVA_FIRST and self.ghc_ok, "javac probe / GHC 9.14 unavailable")
        self.assertEqual(self.build.returncode, 0, msg=self.build.stderr[-16000:] + self.build.stdout[-4000:])
        self.assertIn("W279 SUMMARY failures=0", self.out); self.assertNotIn(" FAIL", self.out)
        for name in EXPECTED: self.assertIn(f"W279 {name} PASS", self.out)
        self.assertTrue(self.dll.is_file() and self.dll.read_bytes()[:2] == b"MZ")
    def test_dotnet_stdout_matches_native_oracle(self):
        self.assertEqual(self.native_out, EXPECTED_STDOUT, msg=self.native_err)
        self.assertIsNotNone(self.dotnet, "no dotnet available"); self.assertIsNotNone(self.dotnet_run); self.assertEqual(self.dotnet_run.returncode, 0, msg=self.dotnet_run.stdout[-2000:] + self.dotnet_run.stderr[-2000:]); self.assertEqual(self.dotnet_run.stdout, self.native_out)
if __name__ == "__main__": unittest.main()
