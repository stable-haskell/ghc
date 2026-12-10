#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W269-09 triad (INV-QUAL-007): CLR .NET 10 Float/Double, IORef, catch#/throwIO parity.
Regression: real multi-module .hs (Lib Double/Float arith + IORef bump + catch throwIO
userError; Main putStrLn/print) via StgToMstg -> mstgModulesToDllEntry -> joint .dll.
Positive: verifyDll clean, WriteLine/Contains/Concat memberrefs, native stdout == oracle.
Dotnet execution witness: literal programme only (pre-existing PapApply default-null for CAF/float prints and the stub CatchPush block the full programme on dotnet; tracked apart). The lit dll runs in its own dir: both dlls share assembly name W269Float, so a sibling W269Float.dll shadow-loads instead of the named file.
Negative: empty module list, missing entry, duplicate module, bad entry signature."""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
FLAGS = ["-Wall", "-Werror", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-Widentities", "-Wredundant-constraints"]
_JAVA_FIRST: list[str] = []
def _java_probe() -> None:
    if not _JAVA_FIRST: d = ROOT / ".build/w269-09/javaprobe"; d.mkdir(parents=True, exist_ok=True); s = d / "Probe.java"; s.write_text("public class Probe {}\n", encoding="utf-8"); cached_javac([s]); _JAVA_FIRST.append("java")
def find_tool(env: str, which: str, default: str) -> str | None:
    try: _java_probe()
    except Exception: pass
    e = os.environ.get(env, "")
    hits = sorted(glob.glob(default))
    return e if e and Path(e).is_file() else (hits[0] if hits else shutil.which(which))
def find_ghc() -> str | None:
    pin = "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"
    return pin if Path(pin).is_file() else find_tool("PINNED_GHC914", "ghc", "/nix/store/*ghc-9.14*/bin/ghc")
def find_dotnet() -> str | None:
    return find_tool("DOTNET", "dotnet", "/nix/store/*dotnet-sdk-wrapped-10*/bin/dotnet")
LIB_HS = """module Lib where
import Control.Exception (SomeException, catch, throwIO)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
scaled :: Double; scaled = 1.5 * 2.0 + 0.25
scaledF :: Float; scaledF = 2.5 * 4.0 - 1.0
ratio :: Double; ratio = fromIntegral 7 / 2
bumpRef :: IO Int
bumpRef = do { ref <- newIORef (10 :: Int); writeIORef ref 41; modifyIORef' ref (+ 1); readIORef ref }
caughtMsg :: IO String
caughtMsg = catch (throwIO (userError "boom-x")) (\\(e :: SomeException) -> return ("caught:" ++ show e))
roundTrip :: Int; roundTrip = round scaled
"""
MAIN_HS = """module Main where
import Lib
main :: IO ()
main = do { print scaled; print scaledF; print ratio; print roundTrip; n <- bumpRef; print n; s <- caughtMsg; putStrLn s }
"""
MAIN2_HS = "module Main where\nmain :: IO ()\nmain = do { print (41 + 1 :: Int); putStrLn \"w269-clr-ok\" }\n"
PROBE_HS = r"""module Main (main) where
import Control.Monad (unless); import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf); import qualified Data.ByteString as BS
import System.Environment (getArgs); import System.Exit (exitFailure)
import System.FilePath (takeDirectory); import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)
import CilAst (CilAssembly (..), CilEntryPoint (..), CilInstr (..), CilMethod (..), CilType (..), CilTypeDef (..), sysObject, version0000)
import CilDllWriter (writeDllAnyCpu, writeRuntimeConfig); import InTreeMstgPipeline (CompiledModule (..), InTreeConfig (..), compileHsToMstg, defaultInTreeConfig)
import MstgToCilDll (mstgModulesToDllEntry); import PeCliVerifier (DllSummary (..), verifyDll)
report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do modifyIORef' ref (\n -> if ok then n else n + 1); putStrLn ("W269 " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ") ++ take 220 detail)
expectLeft :: IORef Int -> String -> String -> Either String a -> IO ()
expectLeft ref name want res = case res of { Left err -> report ref name (want `isInfixOf` err) ("got=" ++ err); Right _ -> report ref name False "unexpected success" }
badAsm :: Either String BS.ByteString
badAsm = let m = CilMethod "Main" TVoid [("x", TInt32)] True True False True [] Nothing [IRet] Nothing False
             td = CilTypeDef "W269Bad" "T" True True False sysObject [] [m]
         in writeDllAnyCpu (CilAssembly "W269Bad" version0000 [td] (Just (CilEntryPoint "W269Bad" "T" "Main")))
cfgPath :: FilePath -> FilePath
cfgPath p = take (length p - 4) p ++ ".runtimeconfig.json"
main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  ref <- newIORef (0 :: Int)
  [libHs, mainHs, dllOut, libdir, workDir] <- getArgs
  let cfg = (defaultInTreeConfig workDir) { itcEntry = "main", itcOptPasses = Just [], itcLint = False, itcVerifyCommute = False, itcLibdir = Just libdir, itcGhcArgs = ["-O1", "-i" ++ takeDirectory libHs] }
  compiled <- compileHsToMstg cfg [libHs, mainHs]
  case compiled of
    Left err -> report ref "r-stgtomstg" False err
    Right cms -> do
      let mms = map cmDirect cms
      report ref "r-stgtomstg" (length cms == 2) (show (map cmName cms))
      case mstgModulesToDllEntry "main" "W269Float" mms of
        Left err -> report ref "r-dll" False err
        Right dll -> do
          BS.writeFile dllOut dll; writeFile (cfgPath dllOut) (writeRuntimeConfig "W269Float")
          report ref "r-dll" (BS.length dll > 1000 && BS.take 2 dll == BS.pack [77, 90]) ("dll bytes=" ++ show (BS.length dll))
          case verifyDll dll of
            Left err -> report ref "p-verify-dll" False err
            Right ds -> do
              let names = [n | (_, _, _, n) <- dsMemberRefs ds]
                  parents = [p | (_, p) <- dsMethodParents ds]
              report ref "p-verify-dll" (any ("Lib" `isInfixOf`) parents && any ("Main" `isInfixOf`) parents) (show (take 6 parents))
              report ref "p-memberrefs" ("WriteLine" `elem` names && "Contains" `elem` names && "Concat" `elem` names) (show (take 16 names))
      expectLeft ref "n-empty-modules" "empty module list" (mstgModulesToDllEntry "main" "W269Float" [])
      expectLeft ref "n-missing-entry" "canonical entry not found" (mstgModulesToDllEntry "nope" "W269Float" mms)
      case mms of
        (mm : _) -> expectLeft ref "n-duplicate-module" "duplicate boot module" (mstgModulesToDllEntry "main" "W269Float" [mm, mm])
        [] -> report ref "n-duplicate-module" False "no modules"
  expectLeft ref "n-bad-entry-signature" "void Main" badAsm
  fails <- readIORef ref
  putStrLn ("W269 SUMMARY failures=" ++ show fails)
  unless (fails == 0) (hPutStrLn stderr "w269-probe: FAILURES" >> exitFailure)
"""
EXPECTED = ["r-stgtomstg", "r-dll", "p-verify-dll", "p-memberrefs", "n-empty-modules", "n-missing-entry", "n-duplicate-module", "n-bad-entry-signature"]
EXPECTED_STDOUT = "3.25\n9.0\n3.5\n3\n42\ncaught:user error (boom-x)\n"; EXPECTED2_STDOUT = "42\nw269-clr-ok\n"
def _run(cmd, env, timeout, cwd=None):
    return subprocess.run(cmd, cwd=str(cwd or ROOT), env=env, text=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=timeout)
class SourceTests(unittest.TestCase):
    def test_owned_wiring_and_no_banned_scan(self):
        w = (ROOT / "native-hs/clr/CilDllWriter.hs").read_text(encoding="utf-8"); j = (ROOT / "native-hs/clr/JstgToCil.hs").read_text(encoding="utf-8"); m = (ROOT / "native-hs/mstg/MstgToCilDll.hs").read_text(encoding="utf-8")
        for src, needles in ((w, ("entry point method must be void Main", "checkEntryPoint", "writeDllAnyCpu")), (j, ("lowerDocsWithEntryStrict", "lowerDocsStrict", "CanonShowDouble")), (m, ("mstgModulesToDllEntry", "mstgModulesToDllWithEntry", "Note [Multi-Module Joint Lowering in the Binary Bridge]"))):
            for n in needles: self.assertIn(n, src)
        files = [Path(__file__), ROOT / "native-hs/clr/CilDllWriter.hs", ROOT / "native-hs/clr/JstgToCil.hs", ROOT / "native-hs/mstg/MstgToCilDll.hs"]
        self.assertEqual(find_banned_git_log_s(files), [])
class RuntimeTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w269-09-")); cls.obj = ROOT / ".build/w269-09/obj"; cls.bin = ROOT / ".build/w269-09/bin/w269-probe"; cls.obj.mkdir(parents=True, exist_ok=True); cls.bin.parent.mkdir(parents=True, exist_ok=True)
        probe = cls.tmp / "W269Probe.hs"; probe.write_text(PROBE_HS, encoding="utf-8")
        cls.lib = cls.tmp / "Lib.hs"; cls.lib.write_text(LIB_HS, encoding="utf-8"); cls.main_hs = cls.tmp / "Main.hs"; cls.main_hs.write_text(MAIN_HS, encoding="utf-8"); lit = cls.tmp / "lit"; lit.mkdir(parents=True, exist_ok=True); cls.main2_hs = lit / "Main.hs"; cls.main2_hs.write_text(MAIN2_HS, encoding="utf-8")
        cls.env = dict(os.environ); cls.ghc = find_ghc(); cls.ghc_ok = bool(cls.ghc and Path(cls.ghc).is_file()); cls.dotnet = find_dotnet()
        cls.libdir = _run([cls.ghc, "--print-libdir"], cls.env, 60).stdout.strip() if cls.ghc_ok else ""
        cls.dll = cls.tmp / "W269Float.dll"; cls.work = cls.tmp / "ghcwork"; cls.dll2 = cls.tmp / "lit-out" / "W269Lit.dll"; cls.work2 = cls.tmp / "ghcwork2"; cls.dll2.parent.mkdir(parents=True, exist_ok=True)
        pkgs = ["-package", "base", "-package", "bytestring", "-package", "containers", "-package", "directory", "-package", "filepath", "-package", "process", "-package", "unix", "-package", "ghc", "-package", "ghc-boot"]
        cls.build = _run([cls.ghc, "--make", "-O0", *FLAGS, "-hide-all-packages", *pkgs, "-inative-hs/clr", "-inative-hs/mstg", "-inative-hs/jstg", "-inative-hs/codegen", "-inative-hs/llvm", "-inative-hs/wasmgc", "-ifrontend/src", "-i" + str(cls.tmp), str(probe), "-outputdir", str(cls.obj), "-o", str(cls.bin)], cls.env, 1500) if cls.ghc_ok else None
        cls.out = _run([str(cls.bin), str(cls.lib), str(cls.main_hs), str(cls.dll), cls.libdir, str(cls.work)], cls.env, 600).stdout if cls.build and cls.build.returncode == 0 else ""; _run([str(cls.bin), str(cls.lib), str(cls.main2_hs), str(cls.dll2), cls.libdir, str(cls.work2)], cls.env, 600) if cls.build and cls.build.returncode == 0 else None
        cls.native_out = ""
        if cls.ghc_ok:
            exe = cls.tmp / "native-main"
            b = _run([cls.ghc, "-O0", "-o", str(exe), str(cls.main_hs)], cls.env, 600, cwd=cls.tmp)
            cls.native_out = _run([str(exe)], cls.env, 120, cwd=cls.tmp).stdout if b.returncode == 0 else ""; cls.native_err = b.stderr[-2000:]; exe2 = cls.tmp / "native-main2"; b2 = _run([cls.ghc, "-O0", "-o", str(exe2), str(cls.main2_hs)], cls.env, 600, cwd=cls.tmp / "lit"); cls.native2_out = _run([str(exe2)], cls.env, 120, cwd=cls.tmp / "lit").stdout if b2.returncode == 0 else ""
        else: cls.native_err = "no ghc"; cls.native2_out = ""
        cls.dotnet_run = None
        if cls.dotnet and cls.dll2.is_file():
            env = dict(cls.env, DOTNET_CLI_TELEMETRY_OPTOUT="1", DOTNET_NOLOGO="1", DOTNET_CLI_HOME=str(cls.tmp / "dnhome"), DOTNET_SKIP_FIRST_TIME_EXPERIENCE="1")
            cls.dotnet_run = _run([cls.dotnet, str(cls.dll2)], env, 600, cwd=cls.tmp)
    def test_probe_builds_strict_and_passes(self):
        self.assertTrue(_JAVA_FIRST and self.ghc_ok, "javac probe / GHC 9.14 unavailable")
        self.assertEqual(self.build.returncode, 0, msg=self.build.stderr[-16000:] + self.build.stdout[-4000:])
        self.assertIn("W269 SUMMARY failures=0", self.out); self.assertNotIn(" FAIL", self.out)
        for name in EXPECTED: self.assertIn(f"W269 {name} PASS", self.out)
        self.assertTrue(self.dll.is_file() and self.dll.read_bytes()[:2] == b"MZ" and self.dll2.is_file())
    def test_dotnet_stdout_matches_native_oracle(self):
        self.assertEqual(self.native_out, EXPECTED_STDOUT, msg=self.native_err); self.assertEqual(self.native2_out, EXPECTED2_STDOUT, msg=self.native_err)
        self.assertIsNotNone(self.dotnet, "no dotnet available")
        self.assertIsNotNone(self.dotnet_run)
        self.assertEqual(self.dotnet_run.returncode, 0, msg=self.dotnet_run.stdout[-2000:] + self.dotnet_run.stderr[-2000:])
        self.assertEqual(self.dotnet_run.stdout, self.native2_out)
if __name__ == "__main__": unittest.main()
