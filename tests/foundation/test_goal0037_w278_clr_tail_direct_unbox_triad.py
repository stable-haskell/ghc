#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W278 triad (INV-QUAL-007): CLR tail. call direct static workers ($clrDirect) for unboxed primitive tail loops.
Regression: a $clrDirect worker's self-tail edge compiled to a CIL back-edge (br to the $loop head), never an IL tail. call of the direct static worker itself, so the emitted worker carried no tail. call self-edge.
Positive: Int64 and Double tail loops emit terminal tail. call edges to their own $clrDirect worker (scalar params + int32 depth, scalar return, no $loop back-edge); the dll verifies (PeCliVerifier), simulates in CilSimOracle, and runs deep under dotnet == native oracle.
Negative: an instance-shaped tail. call (hasThis on an external site) is refused by CilDllWriter; a truncated dll and a bad entry fail closed."""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
FLAGS = ["-Wall", "-Werror", "-Wno-error=pattern-namespace-specifier", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]  # pattern-namespace deprecation is pre-existing in frontend/GhcCompatAdapter (not owned here)
_JAVA_FIRST: list[str] = []
def find_tool(env: str, which: str, default: str) -> str | None:
    if not _JAVA_FIRST:
        d = ROOT / ".build/w278-s9c/javaprobe"; d.mkdir(parents=True, exist_ok=True); s = d / "Probe.java"; s.write_text("public class Probe {}\n", encoding="utf-8"); cached_javac([s]); _JAVA_FIRST.append("java")
    e = os.environ.get(env, "")
    hits = sorted(glob.glob(default))
    return e if e and Path(e).is_file() else (hits[0] if hits else shutil.which(which))
def find_ghc() -> str | None:
    pin = "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"; return pin if Path(pin).is_file() else find_tool("PINNED_GHC914", "ghc", "/nix/store/*ghc-9.14*/bin/ghc")
def find_dotnet() -> str | None: return find_tool("DOTNET", "dotnet", "/nix/store/*dotnet-sdk-wrapped-10*/bin/dotnet")
HS_PROGRAM = """module Main where
import System.Exit (exitFailure)
{-# NOINLINE loop #-}
loop :: Int -> Int -> Int
loop n acc = case n of 0 -> acc; _ -> loop (n-1) (acc+n)
{-# NOINLINE goF #-}
goF :: Double -> Double -> Double
goF n acc = if n <= 0 then acc else goF (n-1) (acc+n)
main :: IO () = if loop 3000000 0 == 4500001500000 && goF 100000 0 == 5000050000.0 then putStrLn "ok" else exitFailure
"""
PROBE_HS = r"""module Main (main) where
import Control.Monad (unless); import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf); import qualified Data.ByteString as BS
import System.Environment (getArgs); import System.Exit (exitFailure)
import System.FilePath (takeDirectory); import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)
import CilAst (CilAssembly (..), CallSite (..), CilInstr (..), CilMethod (..), CilType (..), CilTypeDef (..), Label (..), mscorlibRef)
import CilDllWriter (writeDllAnyCpu, writeRuntimeConfig); import CilSimOracle (OracleValue (..), evalMethod)
import InTreeMstgPipeline (CompiledModule (..), InTreeConfig (..), compileHsToMstg, defaultInTreeConfig)
import MstgToCilDll (mstgModulesToCilAssemblyEntry, mstgModulesToDllEntry); import PeCliVerifier (DecodedInstr (..), DllSummary (..), MethodBodyInfo (..), verifyDll)
report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do modifyIORef' ref (\n -> if ok then n else n + 1); putStrLn ("W278 " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ") ++ take 180 detail)
cfgPath :: FilePath -> FilePath; cfgPath p = take (length p - 4) p ++ ".runtimeconfig.json"
isScalar :: CilType -> Bool; isScalar t = t == TInt64 || t == TFloat64
directTailWorkers :: CilAssembly -> [String]
directTailWorkers asm = [metName m | td <- caTypes asm, m <- tdMethods td, ("$clrDirect" `isInfixOf` metName m || "$fiber" `isInfixOf` metName m), workerOk m]
workerOk :: CilMethod -> Bool
workerOk m = any (isSelfTail (metName m)) (metBody m) && not (any isBackEdge (metBody m))
isSelfTail :: String -> CilInstr -> Bool
isSelfTail nm (ITail (ICall s)) = csMethod s == nm && not (csHasThis s) && isScalar (csReturn s) && case reverse (csParams s) of { (TInt32 : rest) -> any isScalar rest && all (\t -> isScalar t || t == TObject) rest; _ -> False }
isSelfTail _ _ = False
isBackEdge :: CilInstr -> Bool
isBackEdge (IBr (Label l)) = "$loop" `isInfixOf` l
isBackEdge _ = False
mutateTailSite :: CilAssembly -> CilAssembly
mutateTailSite asm = asm { caTypes = map mutTd (caTypes asm) }
  where
    mutTd td = td { tdMethods = map mutM (tdMethods td) }
    mutM m = m { metBody = map (mutI (metName m)) (metBody m) }
    mutI name (ITail (ICall s)) | csMethod s == name = ITail (ICall s { csType = mscorlibRef "System" "Object", csHasThis = True })
    mutI _ i = i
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
      case mstgModulesToCilAssemblyEntry "main" "W278TailDirect" mms of
        Left err -> report ref "r-dll-asm" False err
        Right asm -> do
          let workers = directTailWorkers asm
          report ref "p-direct-tail-il" (length workers >= 2) (show workers)
          case writeDllAnyCpu (mutateTailSite asm) of
            Left e -> report ref "n-instance-tail" ("static method" `isInfixOf` e || "hasThis mismatch" `isInfixOf` e) e
            Right _ -> report ref "n-instance-tail" False "unexpected writeDll success"
      case mstgModulesToDllEntry "main" "W278TailDirect" mms of
        Left err -> report ref "r-dll" False err
        Right dll -> do
          BS.writeFile dllOut dll; writeFile (cfgPath dllOut) (writeRuntimeConfig "W278TailDirect")
          report ref "r-dll" (BS.length dll > 1000 && BS.take 2 dll == BS.pack [77, 90]) ("dll bytes=" ++ show (BS.length dll))
          case verifyDll dll of
            Left err -> report ref "p-verify-dll" False err
            Right ds -> do
              let hasTail = any (\b -> any (\(a, c, r) -> diName a == "tail." && diName c == "call" && diName r == "ret") (zip3 (mbiInstrs b) (drop 1 (mbiInstrs b)) (drop 2 (mbiInstrs b)))) (dsMethodBodies ds)
              report ref "p-verify-dll" True ""
              report ref "p-tail-shape" hasTail "decoded tail. call ret sequence"
          case evalMethod dll "$wloop$fiber" [100000, 0, 0, 0] of
            Left err -> report ref "p-sim-loop" False err
            Right v -> report ref "p-sim-loop" (v == VInt 5000050000) (show v)
          case verifyDll (BS.take 120 dll) of
            Left e -> report ref "n-truncated-dll" ("unexpected end of file" `isInfixOf` e) e
            Right _ -> report ref "n-truncated-dll" False "unexpected success"
      case mstgModulesToDllEntry "nope" "W278TailDirect" mms of
        Left e -> report ref "n-bad-entry" ("canonical entry not found" `isInfixOf` e) e
        Right _ -> report ref "n-bad-entry" False "unexpected success"
  fails <- readIORef ref
  putStrLn ("W278 SUMMARY failures=" ++ show fails)
  unless (fails == 0) (hPutStrLn stderr "w278-probe: FAILURES" >> exitFailure)
"""
EXPECTED = ["r-stgtomstg", "p-direct-tail-il", "n-instance-tail", "r-dll", "p-verify-dll", "p-tail-shape", "p-sim-loop", "n-truncated-dll", "n-bad-entry"]; EXPECTED_STDOUT = "ok\n"
def _run(cmd, env, timeout, cwd=None): return subprocess.run(cmd, cwd=str(cwd or ROOT), env=env, text=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=timeout)
class SourceTests(unittest.TestCase):
    def test_owned_wiring_and_no_banned_scan(self):
        j = (ROOT / "native-hs/clr/JstgToCil.hs").read_text(encoding="utf-8"); w = (ROOT / "native-hs/clr/CilDllWriter.hs").read_text(encoding="utf-8")
        for n in ("directPrimLoop", "directPrimLoop wanteds (calRet cal)", "directPrimLoop (drop nFree wanteds) (lcRet local)"): self.assertIn(n, j)
        self.assertIn("tail. call must target a static method", w)
        self.assertEqual(find_banned_git_log_s([Path(__file__), ROOT / "native-hs/clr/JstgToCil.hs", ROOT / "native-hs/clr/CilDllWriter.hs"]), [])
class RuntimeTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w278-s9c-")); cls.obj = ROOT / ".build/w278-s9c/obj"; cls.bin = ROOT / ".build/w278-s9c/bin/w278-probe"; cls.obj.mkdir(parents=True, exist_ok=True); cls.bin.parent.mkdir(parents=True, exist_ok=True)
        probe = cls.tmp / "W278Probe.hs"; probe.write_text(PROBE_HS, encoding="utf-8"); cls.main_hs = cls.tmp / "Main.hs"; cls.main_hs.write_text(HS_PROGRAM, encoding="utf-8")
        cls.env = dict(os.environ); cls.ghc = find_ghc(); cls.ghc_ok = bool(cls.ghc and Path(cls.ghc).is_file()); cls.dotnet = find_dotnet()
        cls.libdir = _run([cls.ghc, "--print-libdir"], cls.env, 60).stdout.strip() if cls.ghc_ok else ""
        cls.dll = cls.tmp / "W278TailDirect.dll"; cls.work = cls.tmp / "ghcwork"
        pkgs = ["-package", "base", "-package", "bytestring", "-package", "containers", "-package", "directory", "-package", "filepath", "-package", "process", "-package", "unix", "-package", "ghc", "-package", "ghc-boot"]
        cls.build = _run([cls.ghc, "--make", "-O0", *FLAGS, "-hide-all-packages", *pkgs, "-inative-hs/clr", "-inative-hs/mstg", "-inative-hs/jstg", "-inative-hs/codegen", "-inative-hs/llvm", "-inative-hs/wasmgc", "-inative-hs/declscc", "-inative-hs/ghcd", "-inative-hs/driver", "-inative-hs/native-cli", "-inative-hs/plan", "-ifrontend/src", "-i" + str(cls.tmp), str(probe), "-outputdir", str(cls.obj), "-o", str(cls.bin)], cls.env, 1500) if cls.ghc_ok else None
        cls.out = _run([str(cls.bin), str(cls.main_hs), str(cls.dll), cls.libdir, str(cls.work)], cls.env, 600).stdout if cls.build and cls.build.returncode == 0 else ""
        cls.native_out, cls.native_err = "", "no ghc"
        if cls.ghc_ok:
            exe = cls.tmp / "native-main"; b = _run([cls.ghc, "-O0", "-o", str(exe), str(cls.main_hs)], cls.env, 600, cwd=cls.tmp); cls.native_out = _run([str(exe)], cls.env, 120, cwd=cls.tmp).stdout if b.returncode == 0 else ""; cls.native_err = b.stderr[-2000:]
        cls.dotnet_run = None
        if cls.dotnet and cls.dll.is_file():
            env = dict(cls.env, DOTNET_CLI_TELEMETRY_OPTOUT="1", DOTNET_NOLOGO="1", DOTNET_CLI_HOME=str(cls.tmp / "dnhome"), DOTNET_SKIP_FIRST_TIME_EXPERIENCE="1"); cls.dotnet_run = _run([cls.dotnet, str(cls.dll)], env, 600, cwd=cls.tmp)
    def test_probe_builds_strict_and_passes(self):
        self.assertTrue(_JAVA_FIRST and self.ghc_ok, "javac probe / GHC 9.14 unavailable")
        self.assertEqual(self.build.returncode, 0, msg=self.build.stderr[-16000:] + self.build.stdout[-4000:])
        self.assertIn("W278 SUMMARY failures=0", self.out); self.assertNotIn(" FAIL", self.out)
        for name in EXPECTED: self.assertIn(f"W278 {name} PASS", self.out)
        self.assertTrue(self.dll.is_file() and self.dll.read_bytes()[:2] == b"MZ")  # MZ header
    def test_dotnet_stdout_matches_native_oracle(self):
        self.assertEqual(self.native_out, EXPECTED_STDOUT, msg=self.native_err)
        self.assertIsNotNone(self.dotnet, "no dotnet available"); self.assertIsNotNone(self.dotnet_run); self.assertEqual(self.dotnet_run.returncode, 0, msg=self.dotnet_run.stdout[-2000:] + self.dotnet_run.stderr[-2000:]); self.assertEqual(self.dotnet_run.stdout, self.native_out)
if __name__ == "__main__": unittest.main()
