#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W275 triad (INV-QUAL-007): CLR MutVar#/MVar#/Array#/ByteArray# + Int64#/Word64#/Double# arith & shifts.
Regression: real .hs (casMutVar#, MVar put/take/try*/isEmpty/read, Array freeze/clone/index, ByteArray
Int64/Double lanes, Int64/Word64/Double arith+shifts) via StgToMstg->mstgToDll; Ast spellings
uncheckedShiftL/RL/RALWord64#, divInt64#/divWord64#, sameByteArray#, mulInt64MayOflo# had no lowering,
and 64-bit shifts coerced the Int# count to i8 (CIL shl/shr take i4), so IL was invalid.
Positive: PE verify, deterministic double-write bytes, arith/shift instr names decoded, Ast lower+verify. Negative: 1-arg divInt64#/shiftWord64#/sameByteArray#/mulInt64MayOflo#/plusDouble#, 2-arg takeMVar# refuse."""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
_JAVA_FIRST: list[str] = []
def _java_probe() -> None:
    if not _JAVA_FIRST: d = ROOT / ".build/w275s7a/javaprobe"; d.mkdir(parents=True, exist_ok=True); s = d / "Probe.java"; s.write_text("public class Probe {}\n", encoding="utf-8"); cached_javac([s]); _JAVA_FIRST.append("java")
def find_tool(env, which, default):
    try: _java_probe()
    except Exception: pass
    e = os.environ.get(env, ""); hits = sorted(glob.glob(default))
    return e if e and Path(e).is_file() else (hits[0] if hits else shutil.which(which))
def find_ghc():
    pin = "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"
    return pin if Path(pin).is_file() else find_tool("PINNED_GHC914", "ghc", "/nix/store/*ghc-9.14*/bin/ghc")
HS_PROGRAM = """
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module W275Hs where
import GHC.Exts; import GHC.Prim; import Data.Bits; import Data.Int; import Data.Word
mvEntry :: Int; mvEntry = case newMutVar# (I# 40#) realWorld# of (# s1, mv #) -> case writeMutVar# mv (I# 41#) s1 of s2 -> case atomicSwapMutVar# mv (I# 42#) s2 of (# s3, old #) -> case casMutVar# mv old (I# 43#) s3 of (# s4, _flag, prev #) -> case readMutVar# mv s4 of (# _s5, cur #) -> cur + prev + old
mvarEntry :: Int; mvarEntry = case newMVar# realWorld# of (# s0, m #) -> case putMVar# m (I# 20#) s0 of s1 -> case tryPutMVar# m (I# 99#) s1 of (# s2, ok1 #) -> case isEmptyMVar# m s2 of (# s3, e1 #) -> case readMVar# m s3 of (# s4, v1 #) -> case takeMVar# m s4 of (# s5, v2 #) -> case tryTakeMVar# m s5 of (# s6, ok2, _v3 #) -> case putMVar# m (I# 1#) s6 of s7 -> case tryReadMVar# m s7 of (# _s8, ok3, v4 #) -> I# ok1 + I# e1 + v1 + v2 + I# ok2 + I# ok3 + v4
arrEntry :: Int; arrEntry = runRW# (\\s1 -> case newArray# 3# (I# 11#) s1 of (# s2, a #) -> case writeArray# a 1# (I# 42#) s2 of s3 -> case cloneMutableArray# a 1# 2# s3 of (# s4, b #) -> case readArray# b 0# s4 of (# s5, v #) -> v + case freezeArray# a 0# 3# s5 of (# s6, f #) -> case indexArray# (cloneArray# f 1# 2#) 1# of (# w #) -> w + I# (sizeofMutableArray# a))
baEntry :: Int; baEntry = runRW# (\\s1 -> case newByteArray# 32# s1 of (# s2, ba #) -> case writeWord8Array# ba 0# (wordToWord8# 65##) s2 of s3 -> case writeInt64Array# ba 1# (intToInt64# 42#) s3 of s4 -> case writeDoubleArray# ba 2# 3.5## s4 of s5 -> case readInt64Array# ba 1# s5 of (# s6, v #) -> case readDoubleArray# ba 2# s6 of (# s7, d #) -> case unsafeFreezeByteArray# ba s7 of (# s8, fba #) -> I# (int64ToInt# v) + I# (double2Int# d) + I# (case indexWord8Array# fba 0# of w -> word2Int# (word8ToWord# w)) + I# (case indexInt64Array# fba 1# of w -> int64ToInt# w) + I# (sizeofByteArray# fba))
i64Entry :: Int64 -> Int64; i64Entry a = ((a + 7) * 3 - negate a .&. 4095) `quot` 5 + a `rem` 100000 + ((a `shiftL` 2) `shiftR` 1) .&. 255
w64Entry :: Word64 -> Word64; w64Entry a = ((a + 7) * 3) .&. complement a `quot` 5 + a `rem` 100000 + ((a `shiftL` 3) `shiftR` 1) .&. 255; dEntry :: Double -> Double; dEntry a = (a + 2.0) * 3.0 - a / 2.0 + negate a
entry :: Int; entry = mvEntry + mvarEntry + arrEntry + baEntry + fromIntegral (i64Entry 12345 `mod` 1000) + fromIntegral (w64Entry 305419896 `mod` 1000) + truncate (dEntry 16.0)
"""
PROBE_HS = r"""module Main (main) where
import Control.Monad (unless); import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf); import qualified Data.ByteString as BS
import System.Environment (getArgs); import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)
import CilAst (CilAssembly (..), CilMethod (..), CilTypeDef (..)); import CilDllWriter (writeDllAnyCpu)
import InTreeMstgPipeline (CompiledModule (..), compileHsToMstg, defaultInTreeConfig, InTreeConfig (..))
import JstgToCil (lowerDocWithName)
import Jstg.Ast (AstArg (..), AstBind (..), AstBinder (..), AstDoc (..), AstExpr (..), AstIdent (..), AstItem (..), AstLiteral (..), AstOperation (..), AstRep (..), AstRhs (..), Entity (..))
import MstgToCilDll (mstgToDll); import PeCliVerifier (DecodedInstr (..), DllSummary (..), MethodBodyInfo (..), verifyDll)
report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do modifyIORef' ref (if ok then id else (+1)); putStrLn ("W275 " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ") ++ take 180 detail)
expectLeft :: IORef Int -> String -> String -> Either String a -> IO ()
expectLeft ref name want res = case res of { Left err -> report ref name (want `isInfixOf` err) ("got=" ++ err); Right _ -> report ref name False "ok" }
gId :: String -> AstIdent; gId n = AstIdent BindingEntity (Just "clr-kernels") (Just "Kernels") "v" n Nothing Nothing
topB :: String -> AstBinder; topB n = AstBinder (gId n) [AstRep "lifted"] (Just True)
iArg :: Integer -> AstArg; iArg k = AstLitArg (NumberLiteral "int" (show k))
i64Arg :: Integer -> AstArg; i64Arg k = AstLitArg (NumberLiteral "int64" (show k))
dArg :: String -> AstArg; dArg h = AstLitArg (DoubleBits h)
docOf :: AstBind -> AstDoc; docOf b = AstDoc "2.2-draft" "clr-kernels" "Kernels" [] [AstBindGroup False [b]] [] [] []
primBind :: String -> String -> [AstArg] -> [AstRep] -> AstBind
primBind n p a r = AstBind (topB n) (AstClosure "reentrant" "current" [] [] (AstOp (PrimOp p) a r Nothing) (Just r) Nothing)
iRep, i64Rep, dRep :: [AstRep]; iRep = [AstRep "int"]; i64Rep = [AstRep "int64"]; dRep = [AstRep "double"]
checkAst :: IORef Int -> String -> String -> AstDoc -> IO ()
checkAst ref name want doc = case lowerDocWithName "W275" doc of
  Left e -> report ref name False e
  Right asm -> if want `isInfixOf` show asm then case writeDllAnyCpu asm of
    { Left e -> report ref name False e; Right dll -> case verifyDll dll of { Left e -> report ref name False e; Right _ -> report ref name (writeDllAnyCpu asm == Right dll) "verify+deterministic" } }
    else report ref name False ("missing " ++ want ++ " in " ++ take 160 (show asm))
checkShift :: IORef Int -> AstDoc -> IO ()
checkShift ref doc = case lowerDocWithName "W275" doc of
  Left e -> report ref "p-shift-count-i4" False e
  Right asm -> let body = concatMap metBody [m | td <- caTypes asm, m <- tdMethods td, metName m == "sl64"]; ws = words (map (\c -> if c `elem` ",()[]{}" then ' ' else c) (show body)); before a b = length (fst (break (== a) ws)) < length (fst (break (== b) ws)) in report ref "p-shift-count-i4" ("ConvI4" `elem` ws && before "ConvI4" "IShl") (show body)
main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  ref <- newIORef (0 :: Int)
  [hsFile, _dllOut, libdir, workDir] <- getArgs
  let cfg = (defaultInTreeConfig workDir) { itcEntry = "entry", itcOptPasses = Just [], itcLint = False, itcVerifyCommute = False, itcLibdir = Just libdir, itcGhcArgs = ["-O1"] }
  compiled <- compileHsToMstg cfg [hsFile]
  case compiled of
    Left err -> report ref "r-real-hs-stgtomstg" False err
    Right [cm] -> do
      report ref "r-real-hs-stgtomstg" True (cmName cm)
      case mstgToDll (cmDirect cm) of
        Left err -> report ref "r-real-hs-dll" False err
        Right dll -> do
          report ref "r-real-hs-dll" True "mstgToDll"
          report ref "p-deterministic" (mstgToDll (cmDirect cm) == Right dll) "bytes-equal"
          case verifyDll dll of
            Left err -> report ref "p-real-hs-verify" False err
            Right ds -> do
              let names = [diName i | b <- dsMethodBodies ds, i <- mbiInstrs b]
              report ref "p-real-hs-verify" (BS.length dll > 1000) ("instrs=" ++ show (length names))
              report ref "p-arith-names" (all (`elem` names) ["add","sub","mul","div","rem","div.un","rem.un","and","or","xor","not","neg"]) ("missing=" ++ show [n | n <- ["add","sub","mul","div","rem","div.un","rem.un","and","or","xor","not","neg"], not (n `elem` names)])
              report ref "p-shift-names" (all (`elem` names) ["shl","shr","shr.un"]) ("missing=" ++ show [n | n <- ["shl","shr","shr.un"], not (n `elem` names)])
    Right cms -> report ref "r-real-hs-stgtomstg" False (show (length cms))
  let posDocs = [ ("p-shiftL-w64", "IShl", docOf (primBind "slw" "uncheckedShiftLWord64#" [i64Arg 8, iArg 1] i64Rep))
                , ("p-shiftRL-w64", "IShrUn", docOf (primBind "srw" "uncheckedShiftRLWord64#" [i64Arg 8, iArg 1] i64Rep))
                , ("p-shiftRA-w64", "IShrUn", docOf (primBind "sraw" "uncheckedShiftRAWord64#" [i64Arg 8, iArg 1] i64Rep))
                , ("p-div-i64", "IDiv", docOf (primBind "di" "divInt64#" [i64Arg 8, i64Arg 2] i64Rep))
                , ("p-div-w64", "IDivUn", docOf (primBind "dw" "divWord64#" [i64Arg 8, i64Arg 2] i64Rep))
                , ("p-muloflo-i64", "IMul", docOf (primBind "mof" "mulInt64MayOflo#" [i64Arg 8, i64Arg 2] i64Rep))
                , ("p-sameba", "ICeq", docOf (primBind "sba" "sameByteArray#" [iArg 1, iArg 2] iRep))
                , ("p-chk-w64", "IAddOvfUn", docOf (primBind "cw" "checkedAddWord64#" [i64Arg 8, i64Arg 2] i64Rep))
                , ("p-div-double", "IDiv", docOf (primBind "dd" "divideDouble#" [dArg "3ff0000000000000", dArg "4000000000000000"] dRep)) ]
  mapM_ (\(nm, want, doc) -> checkAst ref nm want doc) posDocs
  checkShift ref (docOf (primBind "sl64" "uncheckedShiftL64#" [i64Arg 8, iArg 1] i64Rep))
  expectLeft ref "n-div-i64-arity" "divInt64#" (lowerDocWithName "W275" (docOf (primBind "bdi" "divInt64#" [i64Arg 1] i64Rep)))
  expectLeft ref "n-shift-w64-arity" "uncheckedShiftLWord64#" (lowerDocWithName "W275" (docOf (primBind "bsl" "uncheckedShiftLWord64#" [i64Arg 1] i64Rep)))
  expectLeft ref "n-sameba-arity" "sameByteArray#" (lowerDocWithName "W275" (docOf (primBind "bsba" "sameByteArray#" [iArg 1] iRep)))
  expectLeft ref "n-muloflo-arity" "mulInt64MayOflo#" (lowerDocWithName "W275" (docOf (primBind "bmof" "mulInt64MayOflo#" [i64Arg 1] i64Rep)))
  expectLeft ref "n-plusdouble-arity" "plusDouble#" (lowerDocWithName "W275" (docOf (primBind "bpd" "plusDouble#" [dArg "3ff0000000000000"] dRep)))
  expectLeft ref "n-takemvar-arity" "takeMVar#" (lowerDocWithName "W275" (docOf (primBind "btm" "takeMVar#" [iArg 1, iArg 2] [AstRep "lifted"])))
  fails <- readIORef ref
  putStrLn ("W275 SUMMARY failures=" ++ show fails)
  unless (fails == 0) (hPutStrLn stderr "w275-probe: FAILURES" >> exitFailure)
"""
EXPECTED = ["r-real-hs-stgtomstg", "r-real-hs-dll", "p-deterministic", "p-real-hs-verify", "p-arith-names", "p-shift-names", "p-shiftL-w64", "p-shiftRL-w64", "p-shiftRA-w64", "p-div-i64", "p-div-w64", "p-muloflo-i64", "p-sameba", "p-chk-w64", "p-div-double", "p-shift-count-i4", "n-div-i64-arity", "n-shift-w64-arity", "n-sameba-arity", "n-muloflo-arity", "n-plusdouble-arity", "n-takemvar-arity"]
def _run(cmd, env, timeout): return subprocess.run(cmd, cwd=str(ROOT), env=env, text=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=timeout)
class SourceTests(unittest.TestCase):
    def test_owned_wiring_and_no_banned_scan(self):
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        j = (ROOT / "native-hs/clr/JstgToCil.hs").read_text(encoding="utf-8")
        for n in ('"uncheckedShiftLWord64#"', '"uncheckedShiftRLWord64#"', '"divInt64#"', '"divWord64#"', '"sameByteArray#"', '"mulInt64MayOflo#"'): self.assertIn(n, j)
class RuntimeTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w275s7a-")); cls.obj = ROOT / ".build/w275s7a/obj"; cls.bin = ROOT / ".build/w275s7a/bin/w275-probe"
        cls.obj.mkdir(parents=True, exist_ok=True); cls.bin.parent.mkdir(parents=True, exist_ok=True)
        cls.addClassCleanup(shutil.rmtree, cls.tmp, ignore_errors=True)
        probe = cls.tmp / "W275Probe.hs"; probe.write_text(PROBE_HS, encoding="utf-8"); hs = cls.tmp / "W275Hs.hs"; hs.write_text(HS_PROGRAM, encoding="utf-8")
        cls.env = dict(os.environ)
        try: _java_probe()
        except Exception: pass
        cls.ghc = find_ghc(); cls.ghc_ok = bool(cls.ghc and Path(cls.ghc).is_file())
        _sdk = "/Applications/Xcode.app/Contents/Developer/Platforms/MacOSX.platform/Developer/SDKs/MacOSX.sdk"; cls.env["LIBRARY_PATH"] = _sdk + "/usr/lib:" + os.environ.get("LIBRARY_PATH", ""); cls.env["NIX_CFLAGS_LINK"] = "-isysroot " + _sdk + " " + os.environ.get("NIX_CFLAGS_LINK", ""); cls.env["SDKROOT"] = _sdk
        cls.libdir = _run([cls.ghc, "--print-libdir"], cls.env, 60).stdout.strip() if cls.ghc_ok else ""
        cls.work = cls.tmp / "ghcwork"; pkgs = ["-package", "base", "-package", "bytestring", "-package", "containers", "-package", "directory", "-package", "filepath", "-package", "process", "-package", "unix", "-package", "ghc", "-package", "ghc-boot"]
        cls.build = _run([cls.ghc, "--make", "-O0", *FLAGS, "-Wno-pattern-namespace-specifier", "-hide-all-packages", *pkgs, "-inative-hs/clr", "-inative-hs/mstg", "-inative-hs/jstg", "-inative-hs/codegen", "-inative-hs/llvm", "-inative-hs/wasmgc", "-inative-hs/declscc", "-inative-hs/driver", "-inative-hs/ghcd", "-inative-hs/plan", "-inative-hs/native-cli", "-inative-hs/frontend-tools", "-ifrontend/src", "-i" + str(cls.tmp), str(probe), "-outputdir", str(cls.obj), "-o", str(cls.bin)], cls.env, 2400) if cls.ghc_ok else None
        cls.out = _run([str(cls.bin), str(hs), "-", cls.libdir, str(cls.work)], cls.env, 900).stdout if cls.build and cls.build.returncode == 0 else ""
    def test_probe_builds_strict_and_passes(self):
        self.assertTrue(_JAVA_FIRST and self.ghc_ok, "javac probe / GHC 9.14 unavailable")
        self.assertEqual(self.build.returncode, 0, msg=self.build.stderr[-16000:] + self.build.stdout[-4000:])
        self.assertIn("W275 SUMMARY failures=0", self.out); self.assertNotIn(" FAIL", self.out)
        for name in EXPECTED: self.assertIn(f"W275 {name} PASS", self.out)
if __name__ == "__main__": unittest.main()
