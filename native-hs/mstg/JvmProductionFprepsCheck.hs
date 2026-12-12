-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for FP-compare operand representation provenance
-- (slot fpreps, Goal 0037), through the public emitter only:
-- 'lowerProductionArchive' over small modules whose bodies capture a
-- floating word in a local closure that compares it. No helper
-- exports are used; the fp-compare lane check is not relaxed.
-- Regression (probe22): @leFloat# incompatible operand int@ in
-- @$w$cenumFromTo1@ / @$fEnumFloat_$snumericEnumFromThenTo@ -- a
-- @float@ prim-case binder (@to@) captured by a local closure was
-- re-synthesized as @int@ by the loc fallback in
-- 'workerWithCaptures' because the worker env dropped its rep.
-- Case binders already record it; the same loss remained at
-- word-thunk binders and thunk capture envs, fixed upstream here.
-- Positive: float case-binder, word-thunk and thunk captures and
-- the double twin emit their compare opcode. Negative: a genuine
-- @int@ operand (direct or captured) still refuses fail-closed.
-- Standalone (not run this wave): ghc --make -inative-hs/mstg
-- -inative-hs/driver -inative-hs/jstg JvmProductionFprepsCheck.hs
module Main (main) where
import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower (lowerProductionArchive)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName, modName :: String
unitName = "main"; modName = "FprepsCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just modName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
b :: MstgIdent -> String -> MstgBinder
b i r = MstgBinder i [MstgRep r] Nothing
satI, resI, toI, xI, wI, tI, fI :: MstgIdent
satI = loc "sat" 1; resI = loc "res" 2; toI = loc "to" 0
xI = loc "x" 1; wI = loc "w" 3; tI = loc "t" 4; fI = loc "f" 5
cmpCase :: String -> MstgIdent -> MstgIdent -> MstgExpr
cmpCase cmp a cap = MCase (MOp (MPrimOp cmp) [MVarArg a, MVarArg cap]
    [MstgRep "int"] Nothing) (b resI "int") (MPrimAlt (MstgRep "int"))
  [MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "1"))]
satBind :: String -> String -> MstgIdent -> MstgIdent -> MstgBind
satBind cmp r a cap = MstgBind (b satI "lifted")
  (MClosure "reentrant" "dont-care" [cap] [b a r]
    (cmpCase cmp a cap) (Just [MstgRep "int"]) Nothing)
arithFor, cmpFor :: String -> String
arithFor "float" = "plusFloat#"; arithFor _ = "+##"
cmpFor "float" = "leFloat#"; cmpFor _ = "<=##"
litArg :: String -> MstgArg
litArg "float" = MLitArg (FloatBits "3f800000")
litArg _ = MLitArg (DoubleBits "3ff0000000000000")
mkMod :: [MstgBinder] -> String -> MstgExpr -> MstgModule
mkMod args resTy body = MstgModule
  { mstgUnit = unitName, mstgName = modName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    bind = MstgBind (b (top "entry") resTy)
      (MClosure "reentrant" "dont-care" [] args body
        (Just [MstgRep resTy]) Nothing)
regMod :: String -> MstgModule
regMod r = mkMod [b (loc "ww1" 0) r] "lifted"
  (MCase (MOp (MPrimOp (arithFor r))
      [MVarArg (loc "ww1" 0), litArg r] [MstgRep r] Nothing)
    (b toI r) (MPrimAlt (MstgRep r))
    [MstgAlt MDefaultAlt []
      (MLet False [satBind (cmpFor r) r xI toI] (MVar satI))])
wordThunkMod :: String -> MstgModule
wordThunkMod r = mkMod [b (loc "a" 0) r, b (loc "c" 0) r] "lifted"
  (MLet False
    [ MstgBind (b wI r) (MThunk (MOp (MPrimOp (arithFor r))
        [MVarArg (loc "a" 0), litArg r] [MstgRep r] Nothing))
    , satBind (cmpFor r) r (loc "c" 0) wI ]
    (MVar satI))
thunkMod :: MstgModule
thunkMod = mkMod [b fI "float"] "lifted"
  (MLet False
    [ MstgBind (b tI "lifted")
        (MClosure "updatable" "dont-care" [fI] []
          (MLet False [satBind "leFloat#" "float" xI fI] (MVar satI))
          (Just [MstgRep "lifted"]) Nothing) ]
    (MVar tI))
negMod :: MstgModule
negMod = mkMod [b (loc "a" 0) "int", b (loc "c" 0) "float"] "lifted"
  (MLet False
    [ MstgBind (b wI "int") (MThunk (MOp (MPrimOp "+#")
        [MVarArg (loc "a" 0), MVarArg (loc "a" 0)] [MstgRep "int"] Nothing))
    , satBind "leFloat#" "float" (loc "c" 0) wI ]
    (MVar satI))
run :: MstgModule -> Either String [Int]
run mm = case lowerProductionArchive [mm] of
  Left why -> Left why
  Right (classes, _) -> Right
    (concatMap (map fromIntegral . BS.unpack . snd) classes)
hasBytes :: [Int] -> [Int] -> Bool
hasBytes needle hay = any (needle `prefixOf`) (tails hay)
  where
    prefixOf [] _ = True
    prefixOf (n : ns) (h : hs) = n == h && prefixOf ns hs
    prefixOf _ [] = False
    tails [] = [[]]; tails xs@(_ : r) = xs : tails r
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectOp :: String -> MstgModule -> Int -> IO ()
expectOp label mm opcode = case run mm of
  Right bytes -> unless (hasBytes [opcode] bytes)
    (failCheck (label ++ " emitted without compare opcode " ++ show opcode))
  Left why -> failCheck (label ++ " refused: " ++ why)
expectRefused :: String -> MstgModule -> String -> IO ()
expectRefused label mm needle = case run mm of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
main :: IO ()
main = do
  expectOp "probe22 leFloat# case capture" (regMod "float") 0x96
  expectOp "probe22 <=## case capture" (regMod "double") 0x98
  expectOp "float word-thunk capture" (wordThunkMod "float") 0x96
  expectOp "double word-thunk capture" (wordThunkMod "double") 0x98
  expectOp "float thunk capture" thunkMod 0x96
  expectRefused "int captured operand" negMod "incompatible operand int"
  expectRefused "int direct leFloat#"
    (mkMod [b (loc "i" 0) "int"] "int"
      (cmpCase "leFloat#" (loc "i" 0) (loc "i" 0)))
    "incompatible operand int"
  putStrLn "JvmProductionFprepsCheck: ok"
