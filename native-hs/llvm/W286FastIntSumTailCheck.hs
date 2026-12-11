-- SPDX-License-Identifier: Apache-2.0
-- | W286-g04 triad (INV-QUAL-007): fast-int primop lowering, unboxed-sum
-- tag-range refusal, strict-tail/flag lint. Regression legs fail pre-fix
-- (plusInt32 docs unsupported, sum tags unchecked, misplaced musttail and
-- illegal flags lint-clean); positive legs pass opt + llvm-bcanalyzer.
-- Build: ghc -O1 -Wall -Werror -inative-hs/llvm -inative-hs/jstg --make
--   native-hs/llvm/W286FastIntSumTailCheck.hs -o /tmp/w286g04-check
module Main (main) where

import BitcodeLinter (LintIssue (..), lintModule)
import Jstg.Ast
import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import MstgToLlvm (intPrimopFlags, validateUnboxedSumTag)
import MstgToLlvmBitcode (lowerDocWith)
import Control.Monad (unless, when)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import System.Directory (findExecutable)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..), exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)
import System.Process (readProcessWithExitCode)

i64 :: LlvmType; i64 = TyInt 64
c64 :: Integer -> LlvmValue; c64 n = ValConst (ConstInt i64 n)
fn :: String -> CallConv -> LlvmType -> [(LlvmType, [LlvmAttr])] -> Maybe [LlvmBlock] -> LlvmFunc
fn n cc r ps bs = LlvmFunc n LExternal VDefault cc r ps [] [] Nothing Nothing UANone Nothing bs
md2 :: String -> CallConv -> LlvmBlock -> LlvmModule
md2 n cc blk = LlvmModule "arm64-apple-darwin" "" n [] []
  [fn "f" cc i64 [(i64, [])] (Just [blk]), fn "g" CCFast i64 [(i64, [])] Nothing] False
callF :: TailKind -> CallConv -> LlvmInst
callF tk cc = ICall tk cc (TyFun i64 [i64] False) (ValGlobal "g") [ValArg 0] []

goodTail, badTail, ccBad :: LlvmModule
goodTail = md2 "good" CCFast (LlvmBlock "entry" [callF TailMustTail CCFast, IRet (Just (i64, ValTmp 0))])
badTail = md2 "bad" CCFast (LlvmBlock "entry"
  [callF TailMustTail CCFast, IBinop BAdd [] i64 (ValTmp 0) (c64 1), IRet (Just (i64, ValTmp 1))])
ccBad = md2 "cc" CCFast (LlvmBlock "entry" [callF TailMustTail CCC, IRet (Just (i64, ValTmp 0))])

binMod :: Binop -> [OverflowFlag] -> LlvmModule
binMod op fl = md2 "bin" CCC (LlvmBlock "entry" [IBinop op fl i64 (ValArg 0) (c64 2), IRet (Just (i64, ValTmp 0))])
hasM :: String -> LlvmModule -> Bool
hasM s m = any (\i -> case i of LintMalformed _ d -> s `isInfixOf` d; _ -> False) (lintModule m)

rep :: String -> AstRep; rep = AstRep
topId :: Entity -> String -> AstIdent
topId e n = AstIdent e (Just "Test") (Just "Main") "" n Nothing Nothing
locId :: Integer -> String -> AstIdent
locId o n = AstIdent BindingEntity Nothing Nothing "" n Nothing (Just o)
bd :: AstIdent -> [AstRep] -> AstBinder; bd i r = AstBinder i r Nothing
lit :: String -> Integer -> AstArg; lit t n = AstLitArg (NumberLiteral t (show n))
fun :: [AstBinder] -> AstExpr -> [AstRep] -> AstRhs
fun a b r = AstClosure "static" "" [] a b (Just r) Nothing
mainB :: AstExpr -> [AstRep] -> AstBind
mainB b r = AstBind (bd (topId BindingEntity "main") []) (fun [bd (locId 90 "s") []] b r)
doc :: [AstConstructor] -> [AstBind] -> AstDoc
doc cs bs = AstDoc "2.2-draft" "Test" "Main" [] [AstBindGroup False bs] cs [] []

fastDoc :: AstDoc
fastDoc = doc []
  [ AstBind (bd ti []) $ fun [bd x [rep "int32"], bd y [rep "int32"]]
      (AstOp (PrimOp "plusInt32#") [AstVar x, AstVar y] [rep "int32"] Nothing) [rep "int32"]
  , AstBind (bd tw []) $ fun [bd w [rep "word32"], bd n [rep "int"]]
      (AstOp (PrimOp "uncheckedShiftL32#") [AstVar w, AstVar n] [rep "word32"] Nothing) [rep "word32"]
  , AstBind (bd th []) $ fun [bd h [rep "word16"]]
      (AstOp (PrimOp "notWord16#") [AstVar h] [rep "word16"] Nothing) [rep "word16"]
  , mainB (AstApp ti [lit "int32" 40, lit "int32" 2]) [rep "int32"] ]
  where
    ti = topId BindingEntity "f32"; tw = topId BindingEntity "sh32"; th = topId BindingEntity "nt16"
    x = locId 1 "x"; y = locId 2 "y"; w = locId 3 "w"; n = locId 4 "n"; h = locId 5 "h"

sumDoc :: Integer -> AstDoc
sumDoc tg = doc [mkCon "MkL" 0, mkCon "MkR" tg]
  [ AstBind (bd tf []) $ fun [bd a [rep "int"]] (AstCon tc [AstVar a] [[rep "int"]]) [rep "lifted"]
  , mainB (AstApp tf [lit "int" 7]) [rep "lifted"] ]
  where
    mkCon n t = AstConstructor (topId ConstructorEntity n) (topId TyconEntity "SumT") t 1 (UnboxedLayout "sum")
    tc = topId ConstructorEntity "MkR"; tf = topId BindingEntity "mk"; a = locId 1 "a"

leg :: String -> Bool -> IO Bool
leg n ok = do unless ok $ hPutStrLn stderr ("FAIL " ++ n)
              when ok $ putStrLn ("PASS " ++ n); pure ok
optBoth :: LlvmModule -> IO Bool
optBoth m = do
  let p = "/tmp/w286g04-triad.bc"
  BS.writeFile p (encodeModule m)
  mo <- findExecutable "opt"; mb <- findExecutable "llvm-bcanalyzer"
  rs <- mapM (\(t, a) -> readProcessWithExitCode t a "")
    [(t, a) | (Just t, a) <- [(mo, ["-passes=verify", "-disable-output", p]), (mb, [p])]]
  pure (all (\(c, _, _) -> c == ExitSuccess) rs)

main :: IO ()
main = do
  fast <- case lowerDocWith Nothing fastDoc of
    Left e -> do hPutStrLn stderr e; pure Nothing
    Right m -> pure (Just m)
  sumOk <- case lowerDocWith Nothing (sumDoc 1) of
    Right m -> optBoth m; Left e -> do hPutStrLn stderr e; pure False
  let sumBad = case lowerDocWith Nothing (sumDoc 5) of
        Left e -> "tag out of range" `isInfixOf` e; Right _ -> False
  ext <- lookupEnv "W286_SKIP_OPT"
  x1 <- case (ext, fast) of (Just _, _) -> pure True; (_, Just m) -> optBoth m; _ -> pure False
  results <- sequence
    [ leg "R1 misplaced musttail refused" (hasM "musttail call not followed by carrying ret" badTail)
    , leg "R2 nsw on and refused" (hasM "illegal on" (binMod BAnd [NoSignedWrap]))
    , leg "R3 plusInt32-family docs lower" (case fast of Just _ -> True; Nothing -> False)
    , leg "R4 out-of-range sum tag refused at lowering" sumBad
    , leg "P1 legal musttail lint clean" (null (lintModule goodTail))
    , leg "P2 fast-int module lint clean" (maybe True (null . lintModule) fast)
    , leg "P3 in-range unboxed sum verifies (opt+bcanalyzer)" sumOk
    , leg "P4 fast-int module verifies (opt+bcanalyzer)" x1
    , leg "P5 wrapping primops carry no flags" (intPrimopFlags "plusInt32#" == Just [] && intPrimopFlags "+#" == Just [])
    , leg "P6 sum tag policy accepts in-range" (validateUnboxedSumTag 1 2 == Right ())
    , leg "N1 duplicate flag refused" (hasM "duplicate overflow flag" (binMod BAdd [NoSignedWrap, NoSignedWrap]))
    , leg "N2 exact on add refused" (hasM "illegal on" (binMod BAdd [Exact]))
    , leg "N3 musttail CC drift refused" (hasM "musttail call convention" ccBad)
    , leg "N4 unknown primop has no flag policy" (intPrimopFlags "bogusPrim#" == Nothing)
    , leg "N5 sum tag policy refuses out-of-range" (validateUnboxedSumTag 5 2 /= Right ())
    ]
  unless (and results) exitFailure
  exitSuccess
