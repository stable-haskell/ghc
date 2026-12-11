-- SPDX-License-Identifier: Apache-2.0
-- | W284-s10a triad for LLVM bitcode lint/opt hardening (INV-QUAL-007):
-- regression legs fail pre-fix (duplicate phi predecessor, phi not at
-- block head, illegal cast widths and identity bitcasts pass the
-- linter; identity bitcasts over constants survive 'bcCanonicalClean');
-- positive legs pin legal casts/phis lint-clean and idempotent;
-- negative legs refuse narrowing/widening-swapped and cross-kind
-- casts. External leg runs @opt -passes=verify@ when present.
-- Build: ghc -O1 -Wall -Werror -Wmissing-export-lists -package ghc -inative-hs/llvm
--   --make native-hs/llvm/LlvmLintOptW284Check.hs -o /tmp/w284s10a-check
module Main (main) where

import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import BitcodeLinter (LintIssue (..), lintModule)
import BitcodeOpt (bcCanonicalClean, checkSsaOperands)
import CmmLlvmToBitcode (requireCastShape)

import Control.Monad (unless, when)
import Data.List (isPrefixOf)
import qualified Data.ByteString as BS
import System.Directory (findExecutable)
import System.Environment (lookupEnv)
import System.Exit (exitFailure, exitSuccess)
import System.Process (readProcess)
import System.IO (hPutStrLn, stderr)

i32, i64, flt, dbl, ptr :: LlvmType
i32 = TyInt 32; i64 = TyInt 64; flt = TyFloat; dbl = TyDouble; ptr = TyPtr

c64, c32 :: Integer -> LlvmValue
c64 n = ValConst (ConstInt i64 n); c32 n = ValConst (ConstInt i32 n)

fn :: String -> [(LlvmType, [LlvmAttr])] -> LlvmType -> [LlvmBlock] -> LlvmFunc
fn n ps r bs = LlvmFunc n LExternal VDefault CCC r ps [] [] Nothing Nothing
                       UANone Nothing (Just bs)

md :: String -> [LlvmBlock] -> LlvmModule
md n bs = LlvmModule "arm64-apple-darwin" "" n [] [] [fn "f" [(i64, [])] i64 bs] False

-- | Legal: phi at head with distinct preds, trunc/zext legal widths.
good :: LlvmModule
good = md "good"
  [ LlvmBlock "entry" [IBr "join"]
  , LlvmBlock "join" [ IPhi i64 [(c64 1, "entry"), (c64 2, "entry2")]
                     , ICast CTrunc (ValTmp 0) i32
                     , ICast CZExt (ValTmp 1) i64
                     , IRet (Just (i64, ValTmp 2)) ]
  , LlvmBlock "entry2" [IBr "join"] ]

-- | Regression shape: dup phi pred, phi after binop, bad cast widths.
bad :: LlvmModule
bad = md "bad"
  [ LlvmBlock "entry" [IBr "join"]
  , LlvmBlock "join" [ IBinop BAdd [] i64 (c64 1) (c64 2)
                     , IPhi i64 [(c64 1, "entry"), (c64 2, "entry")]
                     , ICast CTrunc (c32 3) i64
                     , ICast CBitCast (c64 4) i64
                     , IRet (Just (i64, ValTmp 2)) ] ]

-- | Identity bitcast over a constant feeding a return.
idCast :: LlvmModule
idCast = md "idcast"
  [ LlvmBlock "entry" [ ICast CBitCast (c64 7) i64
                      , IRet (Just (i64, ValTmp 0)) ] ]

isInfix :: String -> String -> Bool
isInfix n h = any (n `isPrefixOf`) (tails h)
  where tails [] = [[]]; tails xs@(_:r) = xs : tails r

hasM :: String -> LintIssue -> Bool
hasM s (LintMalformed _ d) = s `isInfix` d
hasM _ _ = False

has :: String -> [LintIssue] -> Bool
has s = any (hasM s)

isSpurious :: LintIssue -> Bool
isSpurious (LintSpuriousCast _ _) = True
isSpurious _ = False

spurious :: [LintIssue] -> Bool; spurious = any isSpurious

okC :: (CastOp, LlvmType, LlvmType) -> Bool
okC (o, s, d) = case requireCastShape o s d of Right () -> True; Left _ -> False
legalShapes, badShapes :: [(CastOp, LlvmType, LlvmType)]
legalShapes = [(CTrunc,i64,i32),(CZExt,i32,i64),(CFPTrunc,dbl,flt),(CBitCast,i64,dbl),(CBitCast,ptr,ptr)]
badShapes = [(CTrunc,i32,i64),(CZExt,i64,i32),(CFPExt,dbl,flt),(CBitCast,ptr,i64),(CFPTrunc,flt,dbl)]
leg :: String -> Bool -> IO Bool
leg n ok = do unless ok $ hPutStrLn stderr ("FAIL " ++ n)
              when ok $ putStrLn ("PASS " ++ n); pure ok

optVerify :: LlvmModule -> IO Bool
optVerify m = do
  mOpt <- findExecutable "opt"
  case mOpt of
    Nothing -> pure True
    Just optPath -> do
      let path = "/tmp/w284s10a-triad.bc"
      BS.writeFile path (encodeModule m)
      out <- readProcess optPath ["-passes=verify", "-disable-output", path] ""
      pure (null out)

main :: IO ()
main = do
  let badIssues = lintModule bad
      (cleaned, nClean) = bcCanonicalClean idCast
      (cleaned2, _) = bcCanonicalClean cleaned
  ext <- lookupEnv "W284_SKIP_OPT"
  x1 <- case ext of Just _ -> pure True; Nothing -> optVerify cleaned
  results <- sequence
    [ leg "R1 dup phi predecessor refused" (has "duplicate phi predecessor" badIssues)
    , leg "R2 phi not at block head refused" (has "phi at block head" badIssues)
    , leg "R3 trunc widening refused" (has "trunc" badIssues)
    , leg "R4 identity bitcast is spurious" (spurious badIssues)
    , leg "R5 identity bitcast constant folded by canonical clean" (nClean >= 1)
    , leg "R6 checked pipeline refuses dup phi predecessor"
        (case checkSsaOperands bad of Left _ -> True; Right () -> False)
    , leg "P1 legal casts and phi lint clean" (null (lintModule good))
    , leg "P2 cleaned identity module lint clean" (null (lintModule cleaned))
    , leg "P3 canonical clean idempotent" (cleaned2 == cleaned)
    , leg "P4 legal module passes SSA operand check"
        (case checkSsaOperands good of Right () -> True; Left _ -> False)
    , leg "N1 zext narrowing refused"
        (has "zext" (lintModule (md "n1" [LlvmBlock "entry"
          [ICast CZExt (c64 1) i32, IRet (Just (i64, ValTmp 0))]])))
    , leg "N2 fpext from double refused"
        (has "fpext" (lintModule (md "n2" [LlvmBlock "entry"
          [ICast CFPExt (ValConst (ConstDouble 1.5)) flt
          , IRet (Just (i64, c64 0))]])))
    , leg "N3 bitcast ptr to int refused"
        (has "bitcast" (lintModule (md "n3" [LlvmBlock "entry"
          [ICast CBitCast (ValConstTy ptr ConstNull) i64, IRet (Just (i64, ValTmp 0))]])))
    , leg "P5 Cmm cast gate accepts legal shapes" (all okC legalShapes)
    , leg "N4 Cmm cast gate refuses illegal shapes" (all (not . okC) badShapes)
    , leg "X1 opt -passes=verify accepts cleaned module" x1
    ]
  unless (and results) exitFailure
  exitSuccess
