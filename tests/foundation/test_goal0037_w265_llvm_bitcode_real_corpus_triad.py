# SPDX-License-Identifier: Apache-2.0  # Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w265-08 triad: real GHC 9.14 -> MSTG -> LLVM bitcode.
Regression: mutual recursion (evenI/oddI + local where-rec), strict ADT CAF
(Box), Int64/Word64 shifts/comparisons via StgToMstg -> MstgBridge.toJstgDoc
-> MstgToLlvmBitcode.lowerDocWith -> LlvmBitcodeWriter.encodeModule.
Positive (+): llvm-bcanalyzer + opt -passes=verify clean, llc/clang -c compile,
Int64 bitwise primops lower+verify. Negative (-): truncated/garbage .bc fails
opt/bcanalyzer; i32-to-i64 arg skew flagged by LlvmIrQualityAudit; call-arity
mismatch refused by writer; truncated .mstg fails lowerer. Producer uses --no-dmstg-lint (Int64 eta binder-rep drift is outside the owned LLVM lane).
"""
from __future__ import annotations
import glob, os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; CACHE = ROOT / ".build" / "w265-08-test"
SAMPLE_HS = '''module Sample where
import Data.Int (Int64)
import Data.Word (Word64)
import Data.Bits (shiftL, shiftR, xor, (.&.), complement, rotateL, popCount)
data Box = Box !Int64 !Word64
cafVal :: Int64; cafVal = 4660 + 42
cafBox :: Box; cafBox = Box cafVal 99
evenI :: Int64 -> Int64; evenI n = if n <= 0 then 1 else oddI (n - 1)
oddI :: Int64 -> Int64; oddI n = if n <= 0 then 0 else evenI (n - 1)
localRec :: Int64 -> Int64; localRec n = e n where
  e k = if k <= 0 then 1 else o (k - 1)
  o k = if k <= 0 then 0 else e (k - 1)
ops :: Int64 -> Word64 -> Int64; ops a w = (a `shiftL` 3) + fromIntegral (w `shiftR` 2) + fromIntegral (w .&. 255)
unbox :: Box -> Int64; unbox (Box a w) = a + fromIntegral w
result :: Int64; result = unbox cafBox + evenI 10 + oddI 7 + localRec 9 + ops cafVal 1024
wordOps :: Word64 -> Word64; wordOps w = (w `shiftL` 5) `xor` (w `shiftR` 7) + complement w + fromIntegral (rotateL w 3) + fromIntegral (popCount w)'''
HARNESS_HS = r'''
module Main (main) where
import Control.Exception (ErrorCall, evaluate, try)
import qualified Data.ByteString as BS
import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import LlvmIrQualityAudit (auditModuleQuality)
import Jstg.Ast
import MstgBridge (toJstgDoc)
import MstgCodec (thawText)
import MstgToLlvmBitcode (lowerDocWith, stripDeadMetadataBinds)
import System.Environment (getArgs)
import System.Exit (exitFailure)
i64, i32 :: LlvmType; i64 = TyInt 64; i32 = TyInt 32
failWith :: String -> IO a; failWith e = putStrLn e >> exitFailure
low :: FilePath -> FilePath -> IO ()
low inp outp = do
  mm <- (either failWith pure . thawText) =<< BS.readFile inp
  doc <- either failWith pure (toJstgDoc mm)
  case stripDeadMetadataBinds [doc] of
    [doc'] -> either failWith
                (\m -> BS.writeFile outp (encodeModule m) >> putStrLn "BC-WROTE") (lowerDocWith Nothing doc')
    _ -> failWith "STRIP-LEFT"
rep64 :: AstRep; rep64 = AstRep "int64"
topId :: String -> AstIdent; topId n = AstIdent BindingEntity (Just "Test") (Just "Main") "" n Nothing Nothing
lit64 :: Integer -> AstArg; lit64 n = AstLitArg (NumberLiteral "int64" (show n))
op64 :: String -> [AstArg] -> AstExpr; op64 p as = AstOp (PrimOp p) as [rep64] Nothing
mkBind :: String -> [AstBinder] -> AstExpr -> AstBind
mkBind n args body = AstBind (AstBinder (topId n) [] Nothing)
  (AstClosure "static" "" [] args body (Just [rep64]) Nothing)
primDoc :: AstDoc
primDoc = AstDoc "2.2-draft" "Test" "Main" [] [AstBindGroup False
    [ mkBind "bAnd" [] (op64 "andInt64#" [lit64 6, lit64 7])
    , mkBind "bOr" [] (op64 "orInt64#" [lit64 1, lit64 2])
    , mkBind "bXor" [AstBinder (AstIdent BindingEntity Nothing Nothing "" "s" Nothing (Just 50)) [rep64] Nothing] (op64 "xorInt64#" [AstVar (AstIdent BindingEntity Nothing Nothing "" "s" Nothing (Just 50)), lit64 3])
    , mkBind "bNot" [] (op64 "notInt64#" [lit64 3])
    , mkBind "main" [AstBinder (AstIdent BindingEntity Nothing Nothing "" "s" Nothing (Just 50)) [] Nothing]
        (AstApp (topId "bXor") [AstVar (AstIdent BindingEntity Nothing Nothing "" "s" Nothing (Just 50))])]]
  [] [] []
mkF :: String -> [(LlvmType, [LlvmAttr])] -> LlvmType -> [LlvmBlock] -> LlvmFunc
mkF n ps r b = LlvmFunc n LExternal VDefault CCC r ps [] [] Nothing Nothing UANone Nothing (Just b)
mkM :: [LlvmFunc] -> LlvmModule; mkM fs = LlvmModule "arm64-apple-macosx14.0.0" "" "t" [] [] fs False
tgt :: LlvmFunc; tgt = mkF "tgt" [(i64, [])] i64 [LlvmBlock "entry" [IRet (Just (i64, ValArg 0))]]
callMod :: LlvmType -> [LlvmValue] -> LlvmModule
callMod ty args = mkM [tgt, mkF "caller" [] i64 [LlvmBlock "entry"
  [ICall TailNone CCC ty (ValGlobal "tgt") args [], IRet (Just (i64, ValTmp 0))]]]
skewMod, arityMod :: LlvmModule
skewMod = callMod (TyFun i64 [i64] False) [ValConst (ConstInt i32 3)]
arityMod = callMod (TyFun i64 [i64, i64] False) [ValConst (ConstInt i64 3)]
main :: IO ()
main = do
  args <- getArgs
  case args of
    ["low", i, o] -> low i o
    ["prim64", o] -> case lowerDocWith Nothing primDoc of
      Left e -> failWith ("LOWER-LEFT: " ++ e)
      Right m -> BS.writeFile o (encodeModule m) >> putStrLn "BC-WROTE"
    ["audit"] -> case auditModuleQuality skewMod of
      Left es -> mapM_ (putStrLn . show) es >> exitFailure
      Right () -> putStrLn "AUDIT-CLEAN"
    ["arity"] -> do
      r <- try (evaluate (BS.length (encodeModule arityMod))) :: IO (Either ErrorCall Int)
      case r of
        Left e -> putStrLn (show e) >> exitFailure
        Right _ -> putStrLn "ARITY-CLEAN"
    _ -> failWith "usage: low|prim64|audit|arity"'''
_BUILT: dict[str, str] = {}
def _run(a, t=600): return subprocess.run(a, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, timeout=t, cwd=str(ROOT))
def _ghc() -> str:
    for c in [os.environ.get("PINNED_GHC")] + sorted(glob.glob("/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc")) + [shutil.which("ghc")]:
        if c and Path(c).is_file() and "9.14" in _run([c, "--version"], 60).stdout.decode(): return c
    raise unittest.SkipTest("no pinned GHC 9.14")
def _tool(n: str) -> str:
    for d in sorted(glob.glob("/nix/store/*-llvm-21.1.8/bin")):
        if (Path(d) / n).is_file(): return str(Path(d) / n)
    return shutil.which(n) or (_ for _ in ()).throw(unittest.SkipTest(n))
def _build(k: str, argv: list[str]) -> Path:
    if k not in _BUILT:
        obj = CACHE / ("obj-" + k); obj.mkdir(parents=True, exist_ok=True); (CACHE / "bin").mkdir(parents=True, exist_ok=True)
        out = CACHE / "bin" / k; p = _run(argv + ["-outputdir", str(obj), "-o", str(out)])
        assert p.returncode == 0, f"build {k} failed:\n{p.stdout.decode()[-3000:]}"
        _BUILT[k] = str(out)
    return Path(_BUILT[k])
def _bins() -> tuple[Path, Path]:
    g = _ghc(); CACHE.mkdir(parents=True, exist_ok=True); src = CACHE / "Harness.hs"; src.write_text(HARNESS_HS)
    prod = _build("stg-to-mstg", [g, "--make", "-O0", "-Wall", "-Werror", "-threaded", "-rtsopts", "-package", "ghc", "-package", "ghc-boot", "-package", "base", "-package", "bytestring", "-package", "containers", "-package", "directory", "-package", "filepath", "-inative-hs/mstg", "-inative-hs/jstg", "-ifrontend/src", "-main-is", "Main", str(ROOT / "native-hs/mstg/StgToMstgDriver.hs")])
    low = _build("low", [g, "--make", "-O0", "-Wall", "-Werror", "-threaded", "-rtsopts", "-inative-hs/llvm", "-inative-hs/mstg", "-inative-hs/jstg", "-inative-hs/codegen", "-main-is", "Main", str(src)])
    return prod, low
class W265LlvmTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.prod, cls.low = _bins(); cls.work = Path(tempfile.mkdtemp(prefix="w265-08-"))
        (cls.work / "Sample.hs").write_text(SAMPLE_HS); mstg = cls.work / "mstg-out"; mstg.mkdir()
        lib = str(Path(_ghc()).parent.parent / "lib")
        p = _run([str(cls.prod), str(cls.work / "Sample.hs"), "--target", "llvm-phaseB", "--mstg-out", str(mstg), "-no-link", "--no-dmstg-lint", "--ghc-libdir", lib, "-O2"], 300)
        assert p.returncode == 0, p.stdout.decode()[-2000:]
        cls.mstg = next(mstg.glob("*.mstg")); cls.bc = cls.work / "sample.bc"
        p = _run([str(cls.low), "low", str(cls.mstg), str(cls.bc)], 300); assert p.returncode == 0, p.stdout.decode()[-2000:]
    def test_regression_real_corpus(self):
        self.assertTrue(self.bc.read_bytes().startswith(b"BC\xc0\xde"))
        dis = _run([_tool("llvm-dis"), str(self.bc), "-o", "-"], 120); self.assertEqual(dis.returncode, 0, dis.stdout.decode()[-2000:])
        for needle in ("cafVal", "cafBox", "evenI", "oddI", "Box", "mstg.forceThunk"): self.assertIn(needle, dis.stdout.decode())
    def test_positive_verify_and_compile(self):
        for argv in ([_tool("opt"), "-passes=verify", "-disable-output"], [_tool("opt"), "-passes=verify,default<O2>", "-disable-output"], [_tool("llvm-bcanalyzer")]):
            p = _run(argv + [str(self.bc)], 180); self.assertEqual(p.returncode, 0, f"{argv}:\n{p.stdout.decode()[-2000:]}")
        obj = self.work / "sample.o"; self.assertEqual(_run([_tool("llc"), "-filetype=obj", str(self.bc), "-o", str(obj)]).returncode, 0)
        clang = shutil.which("clang") or self.skipTest("no clang")
        self.assertEqual(_run([clang, "-w", "-c", str(obj), "-o", str(self.work / "c.o")]).returncode, 0)
        pbc = self.work / "prim64.bc"; self.assertEqual(_run([str(self.low), "prim64", str(pbc)]).returncode, 0)
        self.assertEqual(_run([_tool("opt"), "-passes=verify", "-disable-output", str(pbc)]).returncode, 0); dis=_run([_tool("llvm-dis"), str(pbc), "-o", "-"]).stdout.decode(); self.assertIn("and i64", dis); self.assertIn("xor i64", dis)
    def test_negative_refusals(self):
        bad = self.work / "trunc.bc"; bad.write_bytes(self.bc.read_bytes()[:64]); self.assertNotEqual(_run([_tool("opt"), "-passes=verify", "-disable-output", str(bad)]).returncode, 0)
        garb = self.work / "garb.bc"; garb.write_bytes(b"not bitcode at all"); self.assertNotEqual(_run([_tool("llvm-bcanalyzer"), str(garb)]).returncode, 0)
        p = _run([str(self.low), "audit"], 120); self.assertNotEqual(p.returncode, 0); self.assertIn("type skew", p.stdout.decode())
        p = _run([str(self.low), "arity"], 120); self.assertNotEqual(p.returncode, 0); self.assertIn("call argument count mismatch", p.stdout.decode())
        tm = self.work / "trunc.mstg"; tm.write_bytes(self.mstg.read_bytes()[:80])
        self.assertNotEqual(_run([str(self.low), "low", str(tm), str(self.work / "x.bc")], 120).returncode, 0)
if __name__ == "__main__": unittest.main()
