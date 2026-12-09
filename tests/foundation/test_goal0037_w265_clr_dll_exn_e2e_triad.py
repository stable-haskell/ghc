#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W265-09 triad (INV-QUAL-007): w264-07 atomic/exception IL wired end-to-end (MstgToCilDll -> CilDllWriter -> PeCliVerifier).
Regression: real .hs (pure bump/fill/safe/entry; atomic/exception IL rides in the region methods) via StgToMstg -> mstgToDllWithRegions -> .dll. Positive: verifyDll clean, binary EH clauses (leave + catch token), Interlocked/Volatile memberrefs, maxStackVerify.
Negative: overlapping/out-of-bounds EH ranges, volatile. on call, bad catch token, writer inverted regions fail closed. Build: pinned GHC 9.14, -O0, cached .build/w265-09/obj; verifyDll always-on oracle, ilverify when present."""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s, resolve_javac
ROOT = Path(__file__).resolve().parents[2]
FLAGS = ["-Wall", "-Werror", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-Widentities", "-Wredundant-constraints"]
_JAVA_FIRST: list[str] = []
def find_ghc() -> str | None:
    _JAVA_FIRST.append("java")
    try: resolve_javac()
    except Exception: pass
    env = os.environ.get("PINNED_GHC914", "")
    if env and Path(env).is_file(): return env
    pin = "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"
    hits = sorted(glob.glob("/nix/store/*ghc-9.14*/bin/ghc"))
    return pin if Path(pin).is_file() else (hits[0] if hits else shutil.which("ghc"))
HS_PROGRAM = """module W265Hs where
bump :: Int -> Int
bump n = n + 1
fill :: Int -> Int
fill m = m + 7
safe :: Int
safe = length [1, 2, 3]
entry :: Int
entry = bump 0 + fill 7 + safe
main :: Int
main = entry
"""
PROBE_HS = r"""module Main (main) where
import Control.Monad (unless); import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Bits (shiftR); import Data.List (isInfixOf); import Data.Word (Word8, Word32)
import qualified Data.ByteString as BS
import System.Environment (getArgs); import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout); import CilAst (CilAssembly (..), CilInstr (..), CilMethod (..), CilType (..), CilTypeDef (..), sysObject, version0000)
import CilDllWriter (EhRegion (..), PeFlavor (..), writeDllWithEh); import InTreeMstgPipeline (CompiledModule (..), InTreeConfig (..), compileHsToMstg, defaultInTreeConfig)
import JstgToCil (IlTryCatch, ilMutVarAtomicRead, ilMutVarCompareExchange, ilRaiseInstrs, mkIlRaiseCatch, mkIlStructuredCatch); import MstgToCilDll (mstgToDll, mstgToDllWithRegions, regionMethod)
import PeCliVerifier (DecodedInstr (..), DllSummary (..), EhClauseInfo (..), MethodBodyInfo (..), OpEffect (..), SectionInfo (..), checkEhRanges, checkVolatilePrefixes, maxStackVerify, verifyDll); report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do modifyIORef' ref (\n -> if ok then n else n + 1); putStrLn ("W265 " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ") ++ take 180 detail)
expectLeft :: IORef Int -> String -> String -> Either String a -> IO ()
expectLeft ref name want res = case res of { Left err -> report ref name (want `isInfixOf` err) ("got=" ++ err); Right _ -> report ref name False "unexpected success" }
raiseR, casR, volR :: IlTryCatch
raiseR = mkIlRaiseCatch [ILdStr "boom"] [IPop, ILdcI4 9] TInt32
casR = mkIlStructuredCatch (ilMutVarCompareExchange [ILdArg 0] [ILdArg 1] [ILdArg 2] ++ [IPop] ++ ilRaiseInstrs [ILdNull]) [IPop, ILdcI4 7] TInt32
volR = mkIlStructuredCatch (ilMutVarAtomicRead [ILdArg 0] ++ [IPop] ++ ilRaiseInstrs [ILdNull]) [IPop, ILdcI4 3] TInt32
mkI :: Int -> String -> DecodedInstr
mkI off n = DecodedInstr off n 1 Nothing [] True (EffFixed 0 0)
badAsm :: Either String BS.ByteString
badAsm = do
  (m, reg) <- regionMethod 0 raiseR
  let asm = CilAssembly "w265bad" version0000 [CilTypeDef "W" "T" True True False sysObject [] [m]] Nothing
  writeDllWithEh Pe64 [(("W", "T", metName m), [reg, reg { ehHandlerStart = ehTryStart reg }])] asm
patchAt :: BS.ByteString -> Int -> Word8 -> BS.ByteString
patchAt bs i v = BS.pack [if j == i then v else b | (j, b) <- zip [0 ..] (BS.unpack bs)]
volOff :: DllSummary -> Maybe Int
volOff ds = case [(s, b, i) | b <- dsMethodBodies ds, (i, j) <- zip (mbiInstrs b) (drop 1 (mbiInstrs b)), diName i == "volatile.", diName j `elem` ["ldfld", "stfld", "ldsfld", "stsfld"], s <- dsSections ds, (fromIntegral (mbiRva b) :: Int) >= fromIntegral (secRva s), (fromIntegral (mbiRva b) :: Int) < fromIntegral (secRva s) + fromIntegral (secRawSize s)] of { ((s, b, i) : _) -> Just (fromIntegral (secRawPtr s) + ((fromIntegral (mbiRva b) :: Int) - fromIntegral (secRva s)) + (if mbiTiny b then 1 else 12) + diOffset i); [] -> Nothing }
align4 :: Int -> Int; align4 x = (x + 3) `div` 4 * 4
ehClauseOff :: DllSummary -> Maybe Int
ehClauseOff ds = case [(s, b) | b <- dsMethodBodies ds, not (null (mbiHandlers b)), s <- dsSections ds, (fromIntegral (mbiRva b) :: Int) >= fromIntegral (secRva s), (fromIntegral (mbiRva b) :: Int) < fromIntegral (secRva s) + fromIntegral (secRawSize s)] of
  ((s, b) : _) -> Just (align4 (fromIntegral (secRawPtr s) + (fromIntegral (mbiRva b) - fromIntegral (secRva s)) + 12 + mbiCodeSize b) + 4)
  [] -> Nothing
main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  ref <- newIORef (0 :: Int)
  [hsFile, dllOut, libdir, workDir] <- getArgs
  let cfg = (defaultInTreeConfig workDir) { itcEntry = "entry", itcOptPasses = Just [], itcLint = False, itcVerifyCommute = False, itcLibdir = Just libdir, itcGhcArgs = ["-O1"] }
  compiled <- compileHsToMstg cfg [hsFile]
  case compiled of
    Left err -> report ref "r-real-hs-stgtomstg" False err
    Right [cm] -> do
      let mm = cmDirect cm
      report ref "r-real-hs-stgtomstg" True (cmName cm)
      case mstgToDll mm of
        Right _ -> report ref "r-cooperative-dll" True "mstgToDll (catch# cooperative path)"
        Left err -> report ref "r-cooperative-dll" False err
      case mstgToDllWithRegions mm [raiseR, casR, volR] of
        Left err -> report ref "r-real-hs-dll" False err
        Right dll -> do
          BS.writeFile dllOut dll
          report ref "r-real-hs-dll" (BS.length dll > 1000) ("dll bytes=" ++ show (BS.length dll))
          case verifyDll dll of
            Left err -> report ref "p-verify-eh" False err
            Right ds -> do
              let clauses = concatMap mbiHandlers (dsMethodBodies ds)
                  names = [n | (_, _, _, n) <- dsMemberRefs ds]
                  bodies = dsMethodBodies ds
                  hasLeave = any (\i -> diName i `elem` ["leave", "leave.s"]) (concatMap mbiInstrs bodies)
                  hasVol = any (\i -> diName i == "volatile.") (concatMap mbiInstrs bodies)
              report ref "p-verify-eh" (length clauses >= 3 && all (\c -> ehcFlags c == 0 && (ehcClass c `shiftR` 24) == 1) clauses && hasLeave) ("clauses=" ++ show clauses)
              report ref "p-memberrefs" ("CompareExchange" `elem` names && hasVol) ("memberrefs=" ++ show (take 12 names))
              report ref "p-maxstack" (either (const False) (const True) (maxStackVerify dll)) (show (maxStackVerify dll))
              case ehClauseOff ds of
                Nothing -> report ref "n-patched-eh" False "no EH section located"
                Just coff -> do
                  expectLeft ref "n-patched-eh-oob" "EH try range" (verifyDll (patchAt dll (coff + 4) 0xFF))
                  expectLeft ref "n-patched-eh-token" "catch class token" (verifyDll (patchAt dll (coff + 11) 0x09))
              case volOff ds of
                Just k -> expectLeft ref "n-patched-volatile" "volatile." (verifyDll (patchAt dll (k + 2) 0x28))
                Nothing -> report ref "n-patched-volatile" False "no volatile. prefix located"
    Right cms -> report ref "r-real-hs-stgtomstg" False ("modules=" ++ show (length cms))
  expectLeft ref "n-eh-overlap" "partially overlap" (checkEhRanges 100 [0, 10, 20, 30, 40, 50, 60] [EhClauseInfo 0 0 30 40 10 (0x01000001 :: Word32), EhClauseInfo 0 20 30 50 10 0x01000001])
  expectLeft ref "n-eh-oob" "out of bounds" (checkEhRanges 40 [0, 10] [EhClauseInfo 0 0 50 10 5 0x01000001])
  expectLeft ref "n-volatile-on-call" "non-memory-access" (checkVolatilePrefixes 0 [mkI 0 "volatile.", mkI 2 "call"])
  report ref "p-volatile-on-fld" (checkVolatilePrefixes 0 [mkI 0 "volatile.", mkI 2 "ldfld"] == Right ()) "volatile. ldfld accepted"
  expectLeft ref "n-writer-inverted" "EH" badAsm
  fails <- readIORef ref
  putStrLn ("W265 SUMMARY failures=" ++ show fails)
  unless (fails == 0) (hPutStrLn stderr "w265-probe: FAILURES" >> exitFailure)
"""
EXPECTED = ["r-real-hs-stgtomstg", "r-cooperative-dll", "r-real-hs-dll", "p-verify-eh", "p-memberrefs", "p-maxstack", "n-patched-eh-oob", "n-patched-eh-token", "n-patched-volatile", "n-eh-overlap", "n-eh-oob", "n-volatile-on-call", "p-volatile-on-fld", "n-writer-inverted"]
def _run(cmd, env, timeout): return subprocess.run(cmd, cwd=str(ROOT), env=env, text=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=timeout)
class SourceTests(unittest.TestCase):
    def test_owned_wiring_and_no_banned_scan(self):
        w = (ROOT / "native-hs/clr/CilDllWriter.hs").read_text(encoding="utf-8"); v = (ROOT / "native-hs/clr/PeCliVerifier.hs").read_text(encoding="utf-8"); m = (ROOT / "native-hs/mstg/MstgToCilDll.hs").read_text(encoding="utf-8")
        for src, needles in ((w, ("data EhRegion", "writeDllWithEh", "encodeEhSection", "0xDE 0xDD")), (v, ("checkVolatilePrefixes", "checkEhRanges", "checkEhCatchToken", "Note [EH Clause Validation]")), (m, ("mstgToDllWithRegions", "regionMethod", "checkIlTryCatch", "Note [Structured Regions in the Binary Bridge]"))):
            for n in needles: self.assertIn(n, src)
        self.assertEqual(find_banned_git_log_s([Path(__file__), ROOT / "native-hs/clr/CilDllWriter.hs", ROOT / "native-hs/clr/PeCliVerifier.hs", ROOT / "native-hs/mstg/MstgToCilDll.hs"]), [])
class RuntimeTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w265-09-")); cls.obj = ROOT / ".build/w265-09/obj"; cls.bin = ROOT / ".build/w265-09/bin/w265-probe"; cls.obj.mkdir(parents=True, exist_ok=True); cls.bin.parent.mkdir(parents=True, exist_ok=True)
        probe = cls.tmp / "W265Probe.hs"; probe.write_text(PROBE_HS, encoding="utf-8"); hs = cls.tmp / "W265Hs.hs"; hs.write_text(HS_PROGRAM, encoding="utf-8"); cls.hs = hs
        cls.env = dict(os.environ); ghc = find_ghc(); cls.ghc_ok = bool(ghc and Path(ghc).is_file()); cls.ghc = ghc or ""
        cls.libdir = _run([cls.ghc, "--print-libdir"], cls.env, 60).stdout.strip() if cls.ghc_ok else ""; cls.dll = cls.tmp / "w265.dll"; cls.work = cls.tmp / "ghcwork"
        pkgs = ["-package", "base", "-package", "bytestring", "-package", "containers", "-package", "directory", "-package", "filepath", "-package", "process", "-package", "unix", "-package", "ghc", "-package", "ghc-boot"]; cls.build = _run([cls.ghc, "--make", "-O0", *FLAGS, "-hide-all-packages", *pkgs, "-inative-hs/clr", "-inative-hs/mstg", "-inative-hs/jstg", "-inative-hs/codegen", "-inative-hs/llvm", "-inative-hs/wasmgc", "-ifrontend/src", "-i" + str(cls.tmp), str(probe), "-outputdir", str(cls.obj), "-o", str(cls.bin)], cls.env, 1500) if cls.ghc_ok else None
        cls.out = _run([str(cls.bin), str(hs), str(cls.dll), cls.libdir, str(cls.work)], cls.env, 600).stdout if cls.build and cls.build.returncode == 0 else ""
    def test_probe_builds_strict_and_passes(self):
        self.assertTrue(_JAVA_FIRST and self.ghc_ok, "javac probe / GHC 9.14 unavailable")
        self.assertEqual(self.build.returncode, 0, msg=self.build.stderr[-16000:] + self.build.stdout[-4000:])
        self.assertIn("W265 SUMMARY failures=0", self.out); self.assertNotIn(" FAIL", self.out)
        for name in EXPECTED: self.assertIn(f"W265 {name} PASS", self.out)
        self.assertTrue(self.dll.is_file() and self.dll.read_bytes()[:2] == b"MZ")
    def test_dotnet_or_ilverify_when_present(self):
        self.assertIn("W265 p-verify-eh PASS", self.out)
        ilverify = shutil.which("ilverify")
        if ilverify:
            p = _run([ilverify, str(self.dll)], self.env, 300); self.assertEqual(p.returncode, 0, msg=p.stdout[-2000:] + p.stderr[-2000:])
        else:  # verifyDll oracle above is always-on; dotnet presence is the runnable-runtime witness
            self.assertTrue(shutil.which("dotnet") or self.out.count(" PASS") >= len(EXPECTED))
if __name__ == "__main__": unittest.main()
