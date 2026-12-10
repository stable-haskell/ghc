#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W271-7c triad (INV-QUAL-007): CLR tail. emission + PAP saturation.
Regression: opaque Pap over-application in PapApplyK (total > target arity) yielded null instead of saturating the exact prefix call and applying the remainder through a terminal tail. PapApplyE hop.
Positive: saturating PapApply hop and terminal tail. call/ret shapes verify via PeCliVerifier and run under dotnet == native oracle.
Negative: truncated dll, bad entry, and tail. inside a protected range fail closed."""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s, resolve_javac
ROOT = Path(__file__).resolve().parents[2]
FLAGS = ["-Wall", "-Werror", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-Widentities", "-Wredundant-constraints"]
_JAVA_FIRST: list[str] = []
def find_tool(env: str, which: str, default: str) -> str | None:
    _JAVA_FIRST.append("java")
    try: resolve_javac()
    except Exception: pass
    e = os.environ.get(env, "")
    hits = sorted(glob.glob(default))
    return e if e and Path(e).is_file() else (hits[0] if hits else shutil.which(which))
def find_ghc() -> str | None:
    pin = "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"
    return pin if Path(pin).is_file() else find_tool("PINNED_GHC914", "ghc", "/nix/store/*ghc-9.14*/bin/ghc")
def find_dotnet() -> str | None:
    return find_tool("DOTNET", "dotnet", "/nix/store/*dotnet-sdk-wrapped-10*/bin/dotnet")
HS_PROGRAM = """module Main where
import System.Exit (exitFailure)
{-# NOINLINE loop #-}
loop :: Int -> Int -> Int
loop n acc = case n of 0 -> acc; _ -> loop (n-1) (acc+n)
{-# NOINLINE go #-}
go :: Int -> Int -> Int
go n acc = case n of 0 -> acc; _ -> go (n-1) (acc+1)
{-# NOINLINE applyLoop #-}
applyLoop :: (Int -> Int -> Int) -> Int -> Int
applyLoop f n = f n 0
{-# NOINLINE double #-}
double :: Int -> Int
double n = n * 2
{-# NOINLINE applyTwice #-}
applyTwice :: (Int -> Int) -> Int -> Int
applyTwice f x = f (f x)
main :: IO ()
main = if applyTwice double 21 == 84 && loop 100000 0 == 5000050000 && applyLoop go 200000 == 200000 then putStrLn "ok" else exitFailure
"""
PROBE_HS = r"""module Main (main) where
import Control.Monad (unless); import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf); import qualified Data.ByteString as BS
import System.Environment (getArgs); import System.Exit (exitFailure)
import System.FilePath (takeDirectory); import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)
import CilAst (CilAssembly (..), CallSite (..), CilInstr (..), CilMethod (..), CilTypeDef (..)); import CilDllWriter (writeRuntimeConfig); import InTreeMstgPipeline (CompiledModule (..), InTreeConfig (..), compileHsToMstg, defaultInTreeConfig)
import MstgToCilDll (mstgModulesToCilAssemblyEntry, mstgModulesToDllEntry); import PeCliVerifier (DecodedInstr (..), DllSummary (..), MethodBodyInfo (..), OpEffect (..), checkTailCallRanges, verifyDll)
report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do modifyIORef' ref (\n -> if ok then n else n + 1); putStrLn ("W271 " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ") ++ take 180 detail)
expectLeft :: IORef Int -> String -> String -> Either String a -> IO ()
expectLeft ref name want res = case res of { Left err -> report ref name (want `isInfixOf` err) ("got=" ++ err); Right _ -> report ref name False "unexpected success" }
mkI :: Int -> String -> DecodedInstr
mkI off n = DecodedInstr off n 1 Nothing [] True (EffFixed 0 0)
cfgPath :: FilePath -> FilePath
cfgPath p = take (length p - 4) p ++ ".runtimeconfig.json"
main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  ref <- newIORef (0 :: Int)
  [hsFile, dllOut, libdir, workDir] <- getArgs
  let cfg = (defaultInTreeConfig workDir) { itcEntry = "main", itcOptPasses = Just [], itcLint = False, itcVerifyCommute = False, itcLibdir = Just libdir, itcGhcArgs = ["-O1", "-i" ++ takeDirectory hsFile] }
  compiled <- compileHsToMstg cfg [hsFile]
  case compiled of
    Left err -> report ref "r-stgtomstg" False err
    Right cms -> do
      let mms = map cmDirect cms
      report ref "r-stgtomstg" (length cms == 1) (show (map cmName cms))
      case mstgModulesToDllEntry "main" "W271TailPap" mms of
        Left err -> report ref "r-dll" False err
        Right dll -> do
          BS.writeFile dllOut dll; writeFile (cfgPath dllOut) (writeRuntimeConfig "W271TailPap")
          report ref "r-dll" (BS.length dll > 1000 && BS.take 2 dll == BS.pack [77, 90]) ("dll bytes=" ++ show (BS.length dll))
          case verifyDll dll of
            Left err -> report ref "p-verify-dll" False err
            Right ds -> do
              let mdefs = [n | (_, _, _, n) <- dsMethodDefs ds]
                  hasTail = any (\b -> any (\(a, c, r) -> diName a == "tail." && diName c `elem` ["call", "callvirt"] && diName r == "ret") (zip3 (mbiInstrs b) (drop 1 (mbiInstrs b)) (drop 2 (mbiInstrs b)))) (dsMethodBodies ds)
              report ref "p-verify-dll" True ""
              report ref "p-tail-shape" hasTail "tail. call ret sequence"
              report ref "p-papapply" ("PapApply3" `elem` mdefs && "PapApply1" `elem` mdefs) (show (take 8 mdefs))
              case mstgModulesToCilAssemblyEntry "main" "W271TailPap" mms of { Left err -> report ref "r-saturate-il" False err; Right asm -> report ref "r-saturate-il" (any (\m -> metName m == "PapApply3" && any (\i -> case i of { ITail (ICall s) -> csMethod s `elem` ["PapApply1", "PapApply2"]; _ -> False }) (metBody m)) (concatMap tdMethods (caTypes asm))) "ITail PapApply saturation hop" }
          expectLeft ref "n-truncated-dll" "unexpected end of file" (verifyDll (BS.take 120 dll))
      expectLeft ref "n-bad-entry" "canonical entry not found" (mstgModulesToDllEntry "nope" "W271TailPap" mms)
  expectLeft ref "n-tail-protected" "protected" (checkTailCallRanges 0x2000 [(20, 10)] [mkI 22 "tail.", mkI 24 "call", mkI 29 "ret"])
  fails <- readIORef ref
  putStrLn ("W271 SUMMARY failures=" ++ show fails)
  unless (fails == 0) (hPutStrLn stderr "w271-probe: FAILURES" >> exitFailure)
"""
EXPECTED = ["r-stgtomstg", "r-dll", "p-verify-dll", "p-tail-shape", "p-papapply", "r-saturate-il", "n-truncated-dll", "n-bad-entry", "n-tail-protected"]; EXPECTED_STDOUT = "ok\n"
def _run(cmd, env, timeout, cwd=None):
    return subprocess.run(cmd, cwd=str(cwd or ROOT), env=env, text=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=timeout)
class SourceTests(unittest.TestCase):
    def test_owned_wiring_and_no_banned_scan(self):
        j = (ROOT / "native-hs/clr/JstgToCil.hs").read_text(encoding="utf-8")
        for n in ("saturatePapApply", "lowerPapApplyMethods", "ITail (ICall site)", "extTail"):
            self.assertIn(n, j)
        self.assertEqual(find_banned_git_log_s([Path(__file__), ROOT / "native-hs/clr/JstgToCil.hs"]), [])
class RuntimeTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w271-7c-")); cls.obj = ROOT / ".build/w271-7c/obj"; cls.bin = ROOT / ".build/w271-7c/bin/w271-probe"; cls.obj.mkdir(parents=True, exist_ok=True); cls.bin.parent.mkdir(parents=True, exist_ok=True)
        probe = cls.tmp / "W271Probe.hs"; probe.write_text(PROBE_HS, encoding="utf-8")
        cls.main_hs = cls.tmp / "Main.hs"; cls.main_hs.write_text(HS_PROGRAM, encoding="utf-8")
        cls.env = dict(os.environ); cls.ghc = find_ghc(); cls.ghc_ok = bool(cls.ghc and Path(cls.ghc).is_file()); cls.dotnet = find_dotnet()
        cls.libdir = _run([cls.ghc, "--print-libdir"], cls.env, 60).stdout.strip() if cls.ghc_ok else ""
        cls.dll = cls.tmp / "W271TailPap.dll"; cls.work = cls.tmp / "ghcwork"
        pkgs = ["-package", "base", "-package", "bytestring", "-package", "containers", "-package", "directory", "-package", "filepath", "-package", "process", "-package", "unix", "-package", "ghc", "-package", "ghc-boot"]
        cls.build = _run([cls.ghc, "--make", "-O0", *FLAGS, "-hide-all-packages", *pkgs, "-inative-hs/clr", "-inative-hs/mstg", "-inative-hs/jstg", "-inative-hs/codegen", "-inative-hs/llvm", "-inative-hs/wasmgc", "-inative-hs/declscc", "-inative-hs/ghcd", "-inative-hs/driver", "-inative-hs/native-cli", "-inative-hs/plan", "-ifrontend/src", "-i" + str(cls.tmp), str(probe), "-outputdir", str(cls.obj), "-o", str(cls.bin)], cls.env, 1500) if cls.ghc_ok else None
        cls.out = _run([str(cls.bin), str(cls.main_hs), str(cls.dll), cls.libdir, str(cls.work)], cls.env, 600).stdout if cls.build and cls.build.returncode == 0 else ""
        cls.native_out = ""
        if cls.ghc_ok:
            exe = cls.tmp / "native-main"
            b = _run([cls.ghc, "-O0", "-o", str(exe), str(cls.main_hs)], cls.env, 600, cwd=cls.tmp)
            cls.native_out = _run([str(exe)], cls.env, 120, cwd=cls.tmp).stdout if b.returncode == 0 else ""; cls.native_err = b.stderr[-2000:]
        else: cls.native_err = "no ghc"
        cls.dotnet_run = None
        if cls.dotnet and cls.dll.is_file():
            env = dict(cls.env, DOTNET_CLI_TELEMETRY_OPTOUT="1", DOTNET_NOLOGO="1", DOTNET_CLI_HOME=str(cls.tmp / "dnhome"), DOTNET_SKIP_FIRST_TIME_EXPERIENCE="1")
            cls.dotnet_run = _run([cls.dotnet, str(cls.dll)], env, 600, cwd=cls.tmp)
    def test_probe_builds_strict_and_passes(self):
        self.assertTrue(_JAVA_FIRST and self.ghc_ok, "javac probe / GHC 9.14 unavailable")
        self.assertEqual(self.build.returncode, 0, msg=self.build.stderr[-16000:] + self.build.stdout[-4000:])
        self.assertIn("W271 SUMMARY failures=0", self.out); self.assertNotIn(" FAIL", self.out)
        for name in EXPECTED: self.assertIn(f"W271 {name} PASS", self.out)
        self.assertTrue(self.dll.is_file() and self.dll.read_bytes()[:2] == b"MZ")
    def test_dotnet_stdout_matches_native_oracle(self):
        self.assertEqual(self.native_out, EXPECTED_STDOUT, msg=self.native_err)
        self.assertIsNotNone(self.dotnet, "no dotnet available")
        self.assertIsNotNone(self.dotnet_run)
        self.assertEqual(self.dotnet_run.returncode, 0, msg=self.dotnet_run.stdout[-2000:] + self.dotnet_run.stderr[-2000:])
        self.assertEqual(self.dotnet_run.stdout, self.native_out)
if __name__ == "__main__": unittest.main()
