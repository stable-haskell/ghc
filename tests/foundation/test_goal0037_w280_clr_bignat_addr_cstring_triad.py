#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W280 triad (INV-QUAL-007): CLR Addr#/CString# rodata + Word64 unsigned ops.
Regression: indexCharOffAddr# on a string literal refused ("string literal
address") and read a 4-byte Char lane; StringLiteral bytes rode Latin-1 ldstr.
Positive: real .hs (indexChar/Word8OffAddr#, eqAddr# self, Word64 shiftR/shiftL
and maxBound<1) via StgToMstg -> mstgToDll verifies (shr.un/shl/clt.un present);
hand asm ShrUn/CltUn/CgtUn/Shl simulate exact unsigned results.
Negative: odd-hex StringLiteral doc and stack-underflowing asm fail closed."""
from __future__ import annotations
import glob, os, shutil, subprocess, tempfile, unittest
from pathlib import Path
import sys; sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s, resolve_javac
ROOT = Path(__file__).resolve().parents[2]; FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-Wno-pattern-namespace-specifier"]
_JAVA_FIRST: list[str] = []
def find_ghc() -> str:  # probe javac availability like sibling triads
    _JAVA_FIRST.append("java")
    try: resolve_javac()
    except Exception: pass
    e = os.environ.get("PINNED_GHC914", "")
    hits = sorted(glob.glob("/nix/store/*ghc-9.14*/bin/ghc"))
    return e if e and Path(e).is_file() else (hits[-1] if hits else shutil.which("ghc") or "")
AB = "A" + chr(0xE9) + "B"
HS_PROGRAM = """{-# LANGUAGE MagicHash #-}
module W280Hs where
import Data.Bits
import Data.Word
import GHC.Exts
{-# NOINLINE chAt #-}
chAt :: Int# -> Addr# -> Int#
chAt i a = ord# (indexCharOffAddr# a i)
{-# NOINLINE w8At #-}
w8At :: Int# -> Addr# -> Int#
w8At i a = word2Int# (word8ToWord# (indexWord8OffAddr# a i))
{-# NOINLINE selfEq #-}
selfEq :: Addr# -> Int#
selfEq a = eqAddr# a a
entry :: Int
entry = I# (chAt 1# \"AB\"# +# w8At 3# \"AB\"# +# selfEq \"hello\"#)
  + fromIntegral (((maxBound :: Word64) `shiftR` 63) .&. 1)
  + wlt maxBound
  + fromIntegral (((1 :: Word64) `shiftL` 40) `shiftR` 40)
{-# NOINLINE wlt #-}
wlt :: Word64 -> Int
wlt x = if x < 1 then 100 else 0
main :: Int
main = entry
""".replace('"AB"', '"' + AB + '"')
PROBE_HS = r"""module Main (main) where
import Control.Monad (unless); import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf); import qualified Data.ByteString as BS
import System.Environment (getArgs); import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)
import CilAst (CilAssembly (..), CilInstr (..), CilMethod (..), CilType (..), CilTypeDef (..), sysObject, version0000)
import CilDllWriter (writeDllAnyCpu); import CilSimOracle (OracleValue (..), evalMethod)
import InTreeMstgPipeline (CompiledModule (..), InTreeConfig (..), compileHsToMstg, defaultInTreeConfig)
import Jstg.Ast (AstBind (..), AstBinder (..), AstDoc (..), AstIdent (..), AstItem (..), AstLiteral (..), AstRep (..), AstRhs (..), AstExpr (..), Entity (..))
import JstgToCil (lowerDoc)
import MstgToCilDll (mstgToDll); import PeCliVerifier (DecodedInstr (..), DllSummary (..), MethodBodyInfo (..), verifyDll)
report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do modifyIORef' ref (if ok then id else (+1)); putStrLn ("W280 " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ") ++ take 180 detail)
expectLeft :: IORef Int -> String -> String -> Either String a -> IO ()
expectLeft ref name want res = case res of { Left err -> report ref name (want `isInfixOf` err) ("got=" ++ err); Right _ -> report ref name False "unexpected success" }
expectVal :: IORef Int -> String -> OracleValue -> Either String OracleValue -> IO ()
expectVal ref name want res = report ref name (res == Right want) (show res)
binM :: String -> CilInstr -> CilMethod; binM n i = CilMethod n TInt64 [("x",TInt64),("y",TInt64)] True True False True [] Nothing [ILdArg 0, ILdArg 1, i, IRet] Nothing False
chkAsm :: CilAssembly; chkAsm = CilAssembly "W280Chk" version0000 [CilTypeDef "W280" "Chk" True True False sysObject []
  [ binM "ShrUn" IShrUn, binM "Shl" IShl, binM "CltUn" ICltUn, binM "CgtUn" ICgtUn ]] Nothing
badAsm :: CilAssembly; badAsm = CilAssembly "W280Bad" version0000 [CilTypeDef "W280" "Bad" True True False sysObject []
  [CilMethod "Bad" TInt64 [] True True False True [] Nothing [IShrUn, IRet] Nothing False]] Nothing
badDoc :: AstDoc; badDoc = AstDoc "2.2" "W280Bad" "Bad" []
  [AstBindGroup True [AstBind (AstBinder (AstIdent BindingEntity Nothing Nothing "" "bad" Nothing Nothing) [AstRep "addr"] Nothing)
    (AstClosure "reentrant" "current" [] [] (AstLit (StringLiteral "z")) (Just [AstRep "addr"]) Nothing)]]
  [] [] []
maxI64 :: Integer; maxI64 = 9223372036854775807
main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  ref <- newIORef (0 :: Int)
  [hsFile, dllOut, libdir, workDir] <- getArgs
  let cfg = (defaultInTreeConfig workDir) { itcEntry = "entry", itcOptPasses = Just [], itcLint = False, itcVerifyCommute = False, itcLibdir = Just libdir, itcGhcArgs = ["-O1"] }
  expectLeft ref "n-bad-hex-literal" "bad string literal hex" (lowerDoc badDoc)
  compiled <- compileHsToMstg cfg [hsFile]
  case compiled of
    Left err -> report ref "r-real-hs-stgtomstg" False err
    Right [cm] -> do
      report ref "r-real-hs-stgtomstg" True (cmName cm)
      case mstgToDll (cmDirect cm) of
        Left err -> report ref "r-real-hs-dll" False err
        Right dll -> do
          report ref "r-real-hs-dll" True "mstgToDll"
          BS.writeFile dllOut dll
          case verifyDll dll of
            Left err -> report ref "p-real-hs-verify" False err
            Right ds -> do
              let names = [diName i | b <- dsMethodBodies ds, i <- mbiInstrs b]
              report ref "p-real-hs-verify" (BS.length dll > 1000) (show (length names))
              report ref "r-unsigned-names" (all (`elem` names) ["shr.un", "shl", "clt.un"]) ("missing=" ++ show [n | n <- ["shr.un", "shl", "clt.un"], not (n `elem` names)])
    Right cms -> report ref "r-real-hs-stgtomstg" False (show (length cms))
  case writeDllAnyCpu chkAsm of
    Left err -> report ref "p-word64-dll" False err
    Right dll -> do
      report ref "p-word64-dll" (BS.length dll > 500) "bytes"
      case verifyDll dll of
        Left err -> report ref "p-word64-verify" False err
        Right ds -> do
          let names = [diName i | b <- dsMethodBodies ds, i <- mbiInstrs b]
          report ref "p-word64-verify" (all (`elem` names) ["shr.un", "shl", "clt.un", "cgt.un"]) (show names)
      expectVal ref "p-shrun-highbit" (VInt maxI64) (evalMethod dll "ShrUn" [-1, 1])
      expectVal ref "p-shl" (VInt 1099511627776) (evalMethod dll "Shl" [1, 40])
      expectVal ref "p-cltun-neg1" (VInt 0) (evalMethod dll "CltUn" [-1, 1])
      expectVal ref "p-cgtun-neg1" (VInt 1) (evalMethod dll "CgtUn" [-1, 1])
  expectLeft ref "n-stack-underflow" "stack underflow" (writeDllAnyCpu badAsm)
  fails <- readIORef ref
  putStrLn ("W280 SUMMARY failures=" ++ show fails)
  unless (fails == 0) (hPutStrLn stderr "w280-probe: FAILURES" >> exitFailure)
"""
EXPECTED = ["n-bad-hex-literal", "r-real-hs-stgtomstg", "r-real-hs-dll", "p-real-hs-verify", "r-unsigned-names", "p-word64-dll", "p-word64-verify", "p-shrun-highbit", "p-shl", "p-cltun-neg1", "p-cgtun-neg1", "n-stack-underflow"]
def _run(cmd, env, timeout): return subprocess.run(cmd, cwd=str(ROOT), env=env, text=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=timeout)
class SourceTests(unittest.TestCase):
    def test_owned_wiring_and_no_banned_scan(self):
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        for f, needles in (("native-hs/clr/JstgToCil.hs", ("staticRodataInstrs", "decodeUtf8Bytes", "uncheckedShiftRLWord#", "ltWord32#", "CanonUnpackUtf8")), ("native-hs/clr/CilAst.hs", ("staticRodataInstrs",))):
            src = (ROOT / f).read_text(encoding="utf-8")
            for n in needles: self.assertIn(n, src, f)
class RuntimeTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w280s9c-")); cls.obj = ROOT / ".build/w280s9c/obj"; cls.bin = ROOT / ".build/w280s9c/bin/w280-probe"
        cls.obj.mkdir(parents=True, exist_ok=True); cls.bin.parent.mkdir(parents=True, exist_ok=True)
        cls.addClassCleanup(shutil.rmtree, cls.tmp, ignore_errors=True)
        probe = cls.tmp / "W280Probe.hs"; probe.write_text(PROBE_HS, encoding="utf-8"); hs = cls.tmp / "W280Hs.hs"; hs.write_text(HS_PROGRAM, encoding="utf-8")
        cls.env = dict(os.environ); cls.ghc = find_ghc(); cls.ghc_ok = bool(cls.ghc and Path(cls.ghc).is_file())
        _sdk = "/Applications/Xcode.app/Contents/Developer/Platforms/MacOSX.platform/Developer/SDKs/MacOSX.sdk"; cls.env["LIBRARY_PATH"] = _sdk + "/usr/lib:" + os.environ.get("LIBRARY_PATH", ""); cls.env["NIX_CFLAGS_LINK"] = "-isysroot " + _sdk + " " + os.environ.get("NIX_CFLAGS_LINK", ""); cls.env["SDKROOT"] = _sdk
        cls.libdir = _run([cls.ghc, "--print-libdir"], cls.env, 60).stdout.strip() if cls.ghc_ok else ""; cls.dll = cls.tmp / "w280.dll"; cls.work = cls.tmp / "ghcwork"
        pkgs = [x for p in "base bytestring containers directory filepath process unix ghc ghc-boot".split() for x in ("-package", p)]; incs = [f"-i{ROOT / d}" for d in ("native-hs/clr", "native-hs/mstg", "native-hs/jstg", "native-hs/codegen", "native-hs/llvm", "native-hs/wasmgc", "native-hs/declscc", "native-hs/driver", "native-hs/ghcd", "native-hs/plan", "native-hs/native-cli", "native-hs/frontend-tools", "frontend/src")]
        cls.build = _run([cls.ghc, "--make", "-O0", *FLAGS, "-hide-all-packages", *pkgs, *incs, "-i" + str(cls.tmp), str(probe), "-outputdir", str(cls.obj), "-o", str(cls.bin)], cls.env, 1500) if cls.ghc_ok else None; cls.out = _run([str(cls.bin), str(hs), str(cls.dll), cls.libdir, str(cls.work)], cls.env, 600).stdout if cls.build and cls.build.returncode == 0 else ""
    def test_probe_builds_strict_and_passes(self):
        self.assertTrue(_JAVA_FIRST and self.ghc_ok, "javac probe / GHC 9.14 unavailable")
        self.assertEqual(self.build.returncode, 0, msg=self.build.stderr[-16000:] + self.build.stdout[-4000:])
        self.assertIn("W280 SUMMARY failures=0", self.out); self.assertNotIn(" FAIL", self.out)
        for name in EXPECTED: self.assertIn(f"W280 {name} PASS", self.out)
        self.assertTrue(self.dll.is_file() and self.dll.read_bytes()[:2] == b"MZ")  # MZ dll magic
if __name__ == "__main__": unittest.main()
