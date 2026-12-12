-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for production word-case lowering (slot wordcases37).
-- (R) regression: multi-arm word cases encoded a dead goto to a
-- label at @code_length@ (and left a word on the stack at the
-- branch target), so valid programs were refused at encode time,
-- and the register-return (@MApp@) path left the case binder
-- unbound; (+) scrutinee-once dispatch with the binder live in
-- every arm/default, the @MApp@ continuation binder, reference
-- results, CharLit arms, and full signed\/unsigned 64-bit literal
-- shapes; (-) out-of-range 64-bit spellings, unsupported literal
-- types, and invalid nested-case scrutinees fail closed. Standalone:
-- ghc --make -inative-hs/mstg -inative-hs/driver -inative-hs/jstg
-- JvmProductionWordcases37Check.hs (not run this wave).
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import MstgAst
import JvmProductionLower (lowerProductionArchive, lowerProductionProgram)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, moduleName :: String
unitName = "main"
moduleName = "WordcasesCheck"

entryName :: String
entryName = moduleName ++ ".entry"

top :: String -> MstgIdent
top name = MstgIdent (Just unitName) (Just moduleName) "v" name Nothing Nothing

loc :: String -> Integer -> MstgIdent
loc name ord = MstgIdent Nothing Nothing "v" name Nothing (Just ord)

xId, sId, cId :: MstgIdent
xId = loc "x" 1; sId = loc "s" 7; cId = loc "c" 9

argB :: String -> [String] -> Integer -> MstgBinder
argB name reps ord = MstgBinder (loc name ord) (map MstgRep reps) Nothing

fun :: [MstgBinder] -> [String] -> MstgExpr -> MstgBind
fun args res body = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
  (MClosure "reentrant" "dont-care" [] args body (Just (map MstgRep res)) Nothing)

fBind :: MstgBind
fBind = MstgBind (MstgBinder (top "f") [MstgRep "lifted"] Nothing)
  (MClosure "reentrant" "caf" [] [argB "x" ["int"] 1] (MVar xId)
    (Just [MstgRep "int"]) Nothing)

mkMod :: [MstgBind] -> MstgModule
mkMod binds = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False binds] }

-- 'lowerProductionProgram' accepts only an @Int# -> Int#@ entry, so
-- it gates the two genuine entry cases below (@R-primop-scrut@ and
-- @+app-binder@) before any word-case lowering runs. Every other
-- case here is a non-entry @Word#@ shape (word argument and\/or a
-- word\/lifted result) and goes through 'lowerProductionArchive',
-- which lowers whole modules with no launcher gate; the word-case
-- products and refusals under test are the same on both paths.
runBinds :: [MstgBind] -> Either String ()
runBinds binds = case lowerProductionProgram [mkMod binds] entryName of
  Left why -> Left why
  Right _ -> Right ()

runArchiveBinds :: [MstgBind] -> Either String ()
runArchiveBinds binds = case lowerProductionArchive [mkMod binds] of
  Left why -> Left why
  Right _ -> Right ()

run :: MstgExpr -> [MstgBinder] -> [String] -> Either String ()
run body args res = runBinds [fun args res body]

runA :: MstgExpr -> [MstgBinder] -> [String] -> Either String ()
runA body args res = runArchiveBinds [fun args res body]

runApp :: MstgExpr -> Either String ()
runApp body = runBinds [fBind, fun [argB "x" ["int"] 1] ["int"] body]

bad :: String -> Either String () -> Either String ()
bad needle outcome = case outcome of
  Left why ->
    if needle `isInfixOf` why
      then Right ()
      else Left ("expected refusal containing " ++ show needle
                 ++ ", got: " ++ why)
  Right () ->
    Left ("expected refusal containing " ++ show needle
          ++ ", but the program lowered")

num :: String -> String -> MstgLit
num typ raw = NumberLit typ raw

lit0, lit1, lit2 :: MstgExpr
lit0 = MLit (num "int" "0"); lit1 = MLit (num "int" "1"); lit2 = MLit (num "int" "2")

altL :: MstgLit -> MstgExpr -> MstgAlt
altL lit body = MstgAlt (MLitAlt lit) [] body

altD :: MstgExpr -> MstgAlt
altD body = MstgAlt MDefaultAlt [] body

wc :: MstgExpr -> [MstgAlt] -> MstgExpr
wc scrut alts = MCase scrut (argB "s" ["word"] 7) (MPrimAlt (MstgRep "word")) alts

varCase :: MstgLit -> MstgExpr
varCase lit = wc (MVar xId) [altL lit lit1, altD lit0]

xWord, xInt :: [MstgBinder]
xWord = [argB "x" ["word"] 1]; xInt = [argB "x" ["int"] 1]

checks :: [(String, Either String ())]
checks =
  [ -- (R) two literal arms plus default on a variable scrutinee.
    ("R-two-arm-var", runA (wc (MVar xId) [altL (num "int" "1") lit1, altL (num "int" "2") lit2, altD lit0]) xWord ["int"])
  , ("R-primop-scrut", run (wc (MOp (MPrimOp "+#") [MVarArg xId, MLitArg (num "int" "1")] [MstgRep "int"] Nothing) [altL (num "int" "2") lit1, altD lit0]) xInt ["int"])
    -- (+) case binder live in the matched arm and in the default.
  , ("+binder-arms", runA (wc (MVar xId) [altL (num "word" "5") (MVar sId), altD (MVar sId)]) xWord ["word"])
    -- (+) literal-arm binder bound to the matched value.
  , ("+alt-binder", runA (wc (MVar xId) [MstgAlt (MLitAlt (num "word" "5")) [argB "c" ["word"] 9] (MVar cId), altD lit0]) xWord ["word"])
    -- (+) reference (boxed) results from word-case arms.
  , ("+ref-result", runA (varCase (num "int" "1")) xWord ["lifted"])
    -- (+) full 64-bit shapes: unsigned max, signed extremes, >32-bit word.
  , ("+word64-max", runA (wc (MLit (num "word64" "18446744073709551615")) [altL (num "word64" "18446744073709551615") lit1, altD lit0]) xWord ["int"])
  , ("+int64-min", runA (varCase (num "int64" "-9223372036854775808")) xWord ["int"])
  , ("+int64-max", runA (varCase (num "int64" "9223372036854775807")) xWord ["int"])
  , ("+word-above-int32", runA (varCase (num "word" "4294967296")) xWord ["int"])
  , ("+narrow-word8", runA (wc (MLit (num "word8" "200")) [altL (num "word8" "200") lit1, altD lit0]) xWord ["int"])
    -- (+) CharLit arms and scrutinee retained.
  , ("+charlit-arm", runA (varCase (CharLit "97")) xWord ["int"])
  , ("+charlit-scrut", runA (wc (MLit (CharLit "97")) [altL (CharLit "97") lit1, altD lit0]) xWord ["int"])
    -- (+) register-return scrutinee: binder bound at matched and default arms.
  , ("+app-binder", runApp (wc (MApp (top "f") [MVarArg xId]) [altL (num "int" "3") (MVar sId), altD (MVar sId)]))
    -- (-) out-of-range spellings refuse instead of truncating.
  , ("-word64-over", bad "bad case literal" (runA (varCase (num "word64" "18446744073709551616")) xWord ["int"]))
  , ("-int64-over", bad "bad case literal" (runA (varCase (num "int64" "9223372036854775808")) xWord ["int"]))
  , ("-int64-under", bad "bad case literal" (runA (varCase (num "int64" "-9223372036854775809")) xWord ["int"]))
  , ("-word64-negative", bad "bad case literal" (runA (varCase (num "word64" "-1")) xWord ["int"]))
  , ("-scrut-lit-over", bad "bad case literal" (runA (wc (MLit (num "word64" "18446744073709551616")) [altL (num "word64" "1") lit1, altD lit0]) xWord ["int"]))
  , ("-double-lit", bad "bad case literal" (runA (varCase (num "double" "1")) xWord ["int"]))
  , ("-string-lit", bad "non-numeric case literal" (runA (varCase (StringLit "1")) xWord ["int"]))
  , ("+nested-case", runA (wc (wc (MVar xId) [altD lit0]) [altD lit1]) xWord ["int"])
  , ("-nested-literal", bad "bad case literal" (runA (wc (wc (MVar xId) [altL (num "word64" "18446744073709551616") lit0]) [altD lit1]) xWord ["int"]))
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
  putStrLn "JvmProductionWordcases37Check: ok"
