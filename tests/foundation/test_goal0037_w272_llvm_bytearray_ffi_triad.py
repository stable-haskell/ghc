# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w272-s10b): LLVM ByteArray#/Addr# C FFI emission.
Regression: byteArrayContents# refused (only mutable twin lowered).
Positive (+): contents GEP past 8-byte header, Addr# CCC foreign call
and Addr# return; opt -passes=verify + clang run (67/67/65).
Negative (-): scalar lane, no-ptr/arity/empty prototypes, bad arity, capi.
"""
from __future__ import annotations
import glob, os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
STRICT = ["-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-Widentities", "-Wredundant-constraints", "-Wmissing-export-lists"]
LEGS = ["R1 byteArrayContents lowers", "P1 contents policy gep", "P2 ptr foreign call lowers plain ccc", "P3 primop table pins", "P4 three ffi docs lower", "N1 scalar contents refused", "N2 bad foreign ptr calls refused", "N3 bad docs refused"]
HELPER_C = "const unsigned char *hs_identity_ptr(const unsigned char *p){return p;}\nlong hs_sum_bytes(const unsigned char *p,long n){long s=0;for(long i=0;i<n;i++)s+=p[i];return s;}\n"
PROBE = r'''
module Main (main) where
import Jstg.Ast
import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import MstgToLlvm
import MstgToLlvmBitcode (lowerDocWith)
import qualified Data.ByteString as BS
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>))
li :: Integer -> AstArg
li n = AstLitArg (NumberLiteral "int" (show n)); lw :: Integer -> AstArg
lw n = AstLitArg (NumberLiteral "word" (show n)); lid :: Integer -> String -> AstIdent
lid o n = AstIdent BindingEntity Nothing Nothing "" n Nothing (Just o); voidA :: AstArg
voidA = AstVar (AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing)
iR, uR, aR, w8R :: AstRep
iR = AstRep "int"; uR = AstRep "unlifted"; aR = AstRep "addr"; w8R = AstRep "word8"
mkDoc :: AstExpr -> AstDoc
mkDoc body = AstDoc "2.2-draft" "Test" "Main" []
  [AstBindGroup False [AstBind (AstBinder (AstIdent BindingEntity (Just "Test") (Just "Main") "" "main" Nothing Nothing) [] Nothing)
    (AstClosure "static" "" [] [AstBinder (lid 50 "s") [] Nothing] body (Just [iR]) Nothing)]] [] [] []
soloId :: AstIdent
soloId = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Prim") "d" "MkSolo#" Nothing Nothing; unitId :: AstIdent
unitId = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Prim") "d" "Unit#" Nothing Nothing
caseU :: AstRep -> AstExpr -> Integer -> (AstArg -> AstExpr) -> AstExpr
caseU rep e o k = AstCase e (AstBinder (lid o "ds") [rep] Nothing) (MultiAlt 1)
  [AstAlt (DataAlt soloId) [AstBinder (lid (o + 100) "val") [rep] Nothing] (k (AstVar (lid (o + 100) "val")))]
caseS :: AstExpr -> Integer -> (AstArg -> AstExpr) -> AstExpr
caseS e o k = AstCase e (AstBinder (lid o "s") [] Nothing) (MultiAlt 0)
  [AstAlt (DataAlt unitId) [] (k voidA)]
caseA :: AstExpr -> Integer -> (AstArg -> AstExpr) -> AstExpr
caseA e o k = AstCase e (AstBinder (lid o "addr") [aR] Nothing) (PrimAlt aR)
  [AstAlt DefaultAlt [] (k (AstVar (lid o "addr")))]
setup :: (AstArg -> AstExpr) -> AstExpr
setup k = caseU uR (AstOp (PrimOp "newByteArray#") [li 8, voidA] [uR] Nothing) 60 $ \mba ->
  caseS (AstOp (PrimOp "writeWord8Array#") [mba, li 0, lw 65, voidA] [] Nothing) 61 $ \_ ->
  caseS (AstOp (PrimOp "writeWord8Array#") [mba, li 1, lw 2, voidA] [] Nothing) 62 $ \_ -> k mba
varE :: AstArg -> AstExpr
varE (AstVar i) = AstApp i []; varE (AstLitArg l) = AstLit l; sumCall :: AstArg -> AstExpr
sumCall a = AstOp (ForeignStatic "ccall" "unsafe" "hs_sum_bytes" True) [a, li 2, voidA] [iR] Nothing
contents :: String -> AstArg -> AstExpr
contents p mba = AstOp (PrimOp p) [mba] [aR] Nothing
addrBody, barrBody, retBody :: AstExpr
addrBody = setup $ \mba -> caseA (contents "mutableByteArrayContents#" mba) 63 $ \a ->
  caseU iR (sumCall a) 64 varE
barrBody = setup $ \mba ->
  caseU uR (AstOp (PrimOp "unsafeFreezeByteArray#") [mba, voidA] [uR] Nothing) 63 $ \ba ->
  caseA (contents "byteArrayContents#" ba) 64 $ \a -> caseU iR (sumCall a) 65 varE
retBody = setup $ \mba -> caseA (contents "mutableByteArrayContents#" mba) 63 $ \a ->
  caseA (AstOp (ForeignStatic "ccall" "unsafe" "hs_identity_ptr" True) [a] [aR] Nothing) 64 $ \p ->
  caseU w8R (AstOp (PrimOp "indexWord8OffAddr#") [p, li 0] [w8R] Nothing) 65 $ \b ->
  caseU iR (AstOp (PrimOp "word8ToInt#") [b] [iR] Nothing) 66 varE
docs :: [(String, AstDoc)]
docs = [("addr", mkDoc addrBody), ("barr", mkDoc barrBody), ("addrret", mkDoc retBody)]
badContentsDoc, badForeignDoc :: AstDoc
badContentsDoc = mkDoc (AstOp (PrimOp "byteArrayContents#") [] [aR] Nothing); badForeignDoc = mkDoc (AstOp (ForeignStatic "capi" "unsafe" "hs_sum_bytes" True) [voidA] [iR] Nothing)
isLeft :: Either a b -> Bool
isLeft (Left _) = True; isLeft (Right _) = False; isRight :: Either a b -> Bool
isRight (Right _) = True; isRight (Left _) = False
ffiPtr :: ForeignCall
ffiPtr = ForeignCall "hs_sum_bytes" FfiUnsafe (TyInt 64) [TyPtr, TyInt 64]; gepOk :: Bool
gepOk = case lowerByteArrayContents (ValTmp 0) TyPtr of
  Right (IGetElementPtr True (TyInt 8) _ [ValConst (ConstInt (TyInt 64) 8)]) -> True
  _ -> False
callOk :: Bool
callOk = case foreignPtrCall ffiPtr [ValTmp 0, ValTmp 1] of
  Right (ICall TailNone CCC _ (ValGlobal "hs_sum_bytes") _ _) -> True
  _ -> False
legs :: [(String, Bool)]
legs =
  [ ("R1 byteArrayContents lowers", isRight (lowerDocWith Nothing (mkDoc barrBody)))
  , ("P1 contents policy gep", gepOk && byteArrayPayloadOffset == 8)
  , ("P2 ptr foreign call lowers plain ccc", callOk)
  , ("P3 primop table pins", byteArrayPrimopByName "byteArrayContents#" == Just BaContents
      && byteArrayPrimopByName "mutableByteArrayContents#" == Just BaMutableContents
      && not (isMutableByteArrayPrimop BaContents) && isMutableByteArrayPrimop BaMutableContents)
  , ("P4 three ffi docs lower", all isRight (map (lowerDocWith Nothing . snd) docs))
  , ("N1 scalar contents refused", isLeft (lowerByteArrayContents (ValTmp 0) (TyInt 64)))
  , ("N2 bad foreign ptr calls refused",
      isLeft (foreignPtrCall (ForeignCall "hs_x" FfiUnsafe (TyInt 64) [TyInt 64]) [ValTmp 0])
      && isLeft (foreignPtrCall ffiPtr [ValTmp 0])
      && isLeft (foreignPtrCall (ForeignCall "" FfiUnsafe (TyInt 64) [TyPtr]) [ValTmp 0]))
  , ("N3 bad docs refused", isLeft (lowerDocWith Nothing badContentsDoc)
      && isLeft (lowerDocWith Nothing badForeignDoc)) ]
runLeg :: (String, Bool) -> IO Bool
runLeg (n, ok) = putStrLn ((if ok then "PASS " else "FAIL ") ++ n) >> pure ok
main :: IO ()
main = do
  [out] <- getArgs
  rs <- mapM runLeg legs
  mapM_ (\(nm, d) -> case lowerDocWith Nothing d of
    Right m -> BS.writeFile (out </> (nm ++ ".bc")) (encodeModule m)
    Left e -> putStrLn ("LOWER-LEFT " ++ nm ++ ": " ++ e)) docs
  exitWith (if and rs then ExitSuccess else ExitFailure 1)
'''
def _find(pat, which=None):
    env = os.environ.get("PINNED_GHC" if which == "ghc" else "LLVM_BIN", "")
    if env and Path(env).is_file(): return env
    hits = sorted(glob.glob(pat)); return hits[0] if hits else (shutil.which(which) if which else None)
def _run(argv, timeout=600):
    p = subprocess.run([str(a) for a in argv], stdout=subprocess.PIPE, stderr=subprocess.STDOUT, timeout=timeout)
    return p.returncode, p.stdout.decode("utf-8", "replace")
class T(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.ghc = _find("/nix/store/*-ghc-9.14.1/bin/ghc", "ghc"); cls.opt = _find("/nix/store/*-llvm-21.1.8/bin/opt")
        cls.llc = str(Path(cls.opt).with_name("llc")) if cls.opt else None; cls.clang = _find("/nix/store/*-clang-wrapper-21.1.8/bin/clang", "clang")
        assert cls.ghc and cls.opt and cls.clang, "fast toolchain missing"
        cls.tmp = Path(tempfile.mkdtemp(prefix="w272s10b-")); (cls.tmp / "Main.hs").write_text(PROBE, encoding="utf-8")
        (cls.tmp / "helper.c").write_text(HELPER_C, encoding="utf-8"); (cls.tmp / "bc").mkdir()
        rc, out = _run([cls.ghc, *STRICT, "-outputdir", cls.tmp / "obj", "-inative-hs/llvm", "-inative-hs/jstg", "--make", cls.tmp / "Main.hs", "-o", cls.tmp / "probe"]); assert rc == 0, out
        rc, out = _run([cls.tmp / "probe", cls.tmp / "bc"]); cls.probe_out = out; assert rc == 0 and "FAIL " not in out, out
    @classmethod
    def tearDownClass(cls): shutil.rmtree(cls.tmp, ignore_errors=True)
    def test_legs(self):
        for leg in LEGS: self.assertIn("PASS " + leg, self.probe_out)
    def test_opt_verify_and_clang_run(self):
        for nm, want in [("addr", 67), ("barr", 67), ("addrret", 65)]:
            bc = self.tmp / "bc" / (nm + ".bc"); self.assertTrue(bc.is_file(), nm)
            rc, out = _run([self.opt, "-passes=verify", "-disable-output", bc]); self.assertEqual(rc, 0, out)
            rc, out = _run([self.llc, "-filetype=obj", bc, "-o", self.tmp / (nm + ".o")]); self.assertEqual(rc, 0, out)
            rc, out = _run([self.clang, "-Wall", "-Werror", self.tmp / (nm + ".o"), self.tmp / "helper.c", "-o", self.tmp / nm]); self.assertEqual(rc, 0, out)
            rc, out = _run([self.tmp / nm]); self.assertEqual(rc, want, out)
    def test_truncated_bc_refused(self):
        data = (self.tmp / "bc" / "addr.bc").read_bytes(); bad = self.tmp / "trunc.bc"; bad.write_bytes(data[:len(data)//3])
        rc, _ = _run([self.opt, "-passes=verify", "-disable-output", bad]); self.assertNotEqual(rc, 0)
if __name__ == "__main__": unittest.main()
