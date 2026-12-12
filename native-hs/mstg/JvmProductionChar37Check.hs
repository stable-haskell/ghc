-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for production char-literal lowering (slot char37):
-- (R) regression: @MCase@ over a word with a @CharLit \"97\"@ arm was
-- refused as a \"non-numeric case literal\" (boot census:
-- GHC.Internal.Unicode.Char.UnicodeData.Simple*CaseMapping);
-- (+) max\/surrogate\/NUL char words, a boxed char tail via the
-- pinned @C#@ row, a @C#@ constructor char argument, a literal
-- char scrutinee, and an arm binder bound to the char literal;
-- (-) out-of-range, over-wide, non-canonical, signed, and
-- single-character spellings, plus non-char case literals, fail
-- closed. Char# rides the word lane: canonical decimal, 0..1114111.
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionChar37Check.hs
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import MstgAst
import JvmProductionLower (lowerProductionArchive)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, moduleName :: String
unitName = "ghc-internal"
moduleName = "GHC.Internal.Char37Check"

top :: String -> MstgIdent
top name = MstgIdent (Just unitName) (Just moduleName) "v" name Nothing Nothing

loc :: String -> Integer -> MstgIdent
loc name ord = MstgIdent Nothing Nothing "v" name Nothing (Just ord)

charBox :: MstgIdent
charBox = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "C#" Nothing Nothing

argB :: String -> [String] -> Integer -> MstgBinder
argB name reps ord = MstgBinder (loc name ord) (map MstgRep reps) Nothing

xId, cId :: MstgIdent
xId = loc "x" 1; cId = loc "c" 9

fun :: [MstgBinder] -> [String] -> MstgExpr -> MstgBind
fun args res body = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
  (MClosure "reentrant" "dont-care" [] args body (Just (map MstgRep res)) Nothing)

mkMod :: MstgBind -> MstgModule
mkMod b = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [b]] }

-- Every case here is a non-entry shape (a @Word#@ argument, and
-- word\/lifted results in most cases), so it goes through
-- 'lowerProductionArchive', which lowers whole modules with no
-- launcher gate. 'lowerProductionProgram' accepts only an
-- @Int# -> Int#@ entry and would refuse each case here on its
-- entry shape before any char-literal lowering ran; the
-- char-literal products and refusals under test are the same on
-- both paths.
run :: MstgExpr -> [MstgBinder] -> [String] -> Either String ()
run body args res = case lowerProductionArchive [mkMod (fun args res body)] of
  Left why -> Left why
  Right _ -> Right ()

bad :: String -> MstgExpr -> [MstgBinder] -> [String] -> Either String ()
bad needle body args res = case run body args res of
  Left why ->
    if needle `isInfixOf` why
      then Right ()
      else Left ("expected refusal containing " ++ show needle
                 ++ ", got: " ++ why)
  Right () ->
    Left ("expected refusal containing " ++ show needle
          ++ ", but the program lowered")

one :: MstgLit -> MstgExpr
one _lit = MLit (NumberLit "int" "1")

zero :: MstgExpr
zero = MLit (NumberLit "int" "0")

-- Word case on x with one literal arm plus default.
wordCase :: MstgLit -> MstgExpr
wordCase lit = MCase (MVar xId) (argB "s" ["word"] 7) (MPrimAlt (MstgRep "word"))
  [MstgAlt (MLitAlt lit) [] (one lit), MstgAlt MDefaultAlt [] zero]

xArg :: [MstgBinder]
xArg = [argB "x" ["word"] 1]

checks :: [(String, Either String ())]
checks =
  [ -- (R) CharLit 97 case arm (census failure) now lowers.
    ("R-case-char97", run (wordCase (CharLit "97")) xArg ["int"])
    -- (+) literal char scrutinee against a CharLit arm.
  , ("+case-lit-scrut",
      run (MCase (MLit (CharLit "97")) (argB "s" ["word"] 7)
        (MPrimAlt (MstgRep "word"))
        [ MstgAlt (MLitAlt (CharLit "97")) [] (one (CharLit "97"))
        , MstgAlt MDefaultAlt [] zero]) xArg ["int"])
    -- (+) arm binder bound to the char literal, returned as word.
  , ("+case-arm-binder",
      run (MCase (MVar xId) (argB "s" ["word"] 7) (MPrimAlt (MstgRep "word"))
        [ MstgAlt (MLitAlt (CharLit "97")) [argB "c" ["word"] 9] (MVar cId)
        , MstgAlt MDefaultAlt [] zero]) xArg ["word"])
    -- (+) char word tails: max, surrogate, NUL.
  , ("+tail-max", run (MLit (CharLit "1114111")) xArg ["word"])
  , ("+tail-surrogate", run (MLit (CharLit "55296")) xArg ["word"])
  , ("+tail-nul", run (MLit (CharLit "0")) xArg ["word"])
    -- (+) boxed char tail through pinned C#, and C# constructor arg.
  , ("+tail-boxed", run (MLit (CharLit "65")) xArg ["lifted"])
  , ("+con-arg", run (MCon charBox [MLitArg (CharLit "55296")]) xArg ["lifted"])
    -- (-) char bounds and spellings fail closed in every owned lane.
  , ("-case-above-max", bad "char literal" (wordCase (CharLit "1114112")) xArg ["int"])
  , ("-tail-leading-zero", bad "char literal" (MLit (CharLit "065")) xArg ["word"])
  , ("-tail-negzero", bad "char literal" (MLit (CharLit "-0")) xArg ["word"])
  , ("-tail-single-char", bad "char literal" (MLit (CharLit "a")) xArg ["word"])
  , ("-tail-overwide", bad "char literal" (MLit (CharLit "99999999")) xArg ["word"])
  , ("-con-arg-above-max", bad "char literal"
      (MCon charBox [MLitArg (CharLit "1114112")]) xArg ["lifted"])
  , ("-boxed-above-max", bad "char literal" (MLit (CharLit "1114112")) xArg ["lifted"])
    -- (-) non-char literals are not widened into a word case.
  , ("-case-string-lit", bad "non-numeric case literal" (wordCase (StringLit "61")) xArg ["int"])
  ]

failuresOf :: [(String, Either String ())] -> [(String, String)]
failuresOf [] = []
failuresOf ((name, Left why) : rest) = (name, why) : failuresOf rest
failuresOf ((_name, Right ()) : rest) = failuresOf rest

main :: IO ()
main = do
  let failures = failuresOf checks
  mapM_ (\(name, why) -> hPutStrLn stderr ("FAIL " ++ name ++ ": " ++ why)) failures
  unless (null failures) exitFailure
  putStrLn "JvmProductionChar37Check: ok"
