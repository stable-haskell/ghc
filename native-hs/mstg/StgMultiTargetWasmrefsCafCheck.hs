-- SPDX-License-Identifier: Apache-2.0
-- | Cross-module CAF top-reference triad for --target=wasmgc (@-O1@
-- shape, producer-faithful dump identities): @LibB.entry = LibA.baseVal@
-- with @LibA.baseVal = 40 + 2@ folded to a home @MConRhs@ CAF
-- @baseVal__v_main_LibA_u0 = IS 42@ referenced by a bare 'MVar'.
-- Regression: whole-library and entry compiles refused with
-- @unbound variable: baseVal__v_main_LibA_u0@. Fix: nullary tops
-- (constructor CAFs included, exactly the backend @collectTops@
-- census) materialise as nullary calls in 'materializeWasmTopRefs'
-- and inside the WasmGC backend before sort inference; the @IS@
-- cell stays a lifted small-'Integer' heap value (literal field
-- untouched, no wrapping). Positive: case scrutinee over the CAF,
-- genuine top exports preserved, shadowed locals never rewritten.
-- Negative: parameterized top as a bare value, unknown variable and
-- string-segment references still refuse fail-closed.
module Main (main) where

import Control.Monad (unless, when)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hSetBuffering, stdout, BufferMode (..))

import MstgAst
import MstgToWasmGc (compileModule, compileWholeModule)
import StgMultiTargetPipeline (materializeWasmTopRefs)
import WasmGcAst (Instr (..), WasmExport (..), WasmFunc (..), WasmModule (..))
import WasmGcBinaryWriter (writeWasm)
import WasmGcVerifier (verifyWasmGcBytes)

newtype Tally = Tally Int
check :: IORef Tally -> String -> Bool -> IO ()
check ref name ok = do
  unless ok $ modifyIORef' ref (\(Tally n) -> Tally (n + 1))
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
expectRefusal :: IORef Tally -> String -> Either String a -> IO ()
expectRefusal ref name result = case result of
  Left err -> check ref (name ++ " (refusal: " ++ err ++ ")") True
  Right _ -> check ref (name ++ " (unexpectedly accepted)") False

ghcI :: String -> String -> String -> MstgIdent
ghcI mod_ ns name = MstgIdent (Just "ghc-internal") (Just mod_) ns name Nothing Nothing
libI :: String -> String -> MstgIdent
libI mod_ name = MstgIdent (Just "main") (Just mod_) "v" name Nothing Nothing
baseValId, entryId, incId, missingId, segId :: MstgIdent
baseValId = libI "LibA" "baseVal__v_main_LibA_u0"
entryId = libI "LibB" "entry"
incId = libI "LibB" "inc"
missingId = libI "LibA" "missingVal"
segId = MstgIdent (Just "main") (Just "LibB") "v" "$seg" Nothing (Just 0)
isC, ipC, inC, intT :: MstgIdent
isC = ghcI "GHC.Internal.Bignum.Integer" "d" "IS"
ipC = ghcI "GHC.Internal.Bignum.Integer" "d" "IP"
inC = ghcI "GHC.Internal.Bignum.Integer" "d" "IN"
intT = ghcI "GHC.Internal.Bignum.Integer" "t" "Integer"
liftedR, intR, addrR :: MstgRep
liftedR = MstgRep "lifted"
intR = MstgRep "int"
addrR = MstgRep "addr"
xB :: MstgBinder
xB = MstgBinder (localIdent "x" 0) [intR] Nothing
scrutB :: MstgBinder
scrutB = MstgBinder (localIdent "scrut" 0) [liftedR] Nothing
cafItem, incItem :: MstgItem
cafItem = MBindGroup False [MstgBind (MstgBinder baseValId [liftedR] (Just False))
  (MConRhs "caf" isC [MLitArg (NumberLit "int" "42")] Nothing)]
incItem = MBindGroup False [MstgBind (MstgBinder incId [liftedR] (Just True))
  (MClosure "updatable" "caf" [] [xB] (MVar (binderIdent xB)) (Just [liftedR]) Nothing)]
modWith :: MstgExpr -> [MstgItem] -> MstgModule
modWith body extra =
  MstgModule "main" "LibB" "wasmgc" "2.2-draft" [] []
    [MstgDataCon isC intT 1 1 (FieldReps [intR])]
    [MstgTyCon intT [(isC, 1), (ipC, 2), (inC, 3)]] []
    ([cafItem] ++ extra ++
      [MBindGroup False [MstgBind (MstgBinder entryId [liftedR] (Just True))
        (MClosure "updatable" "caf" [] [] body (Just [liftedR]) Nothing)]])
entryBodyOf :: MstgModule -> Maybe MstgExpr
entryBodyOf mm = case [body | MBindGroup _ binds <- mstgItems mm
    , MstgBind b (MClosure _ _ _ _ body _ _) <- binds, binderIdent b == entryId] of
  (body : _) -> Just body
  [] -> Nothing
exportNames :: WasmModule -> [String]
exportNames wm = [name | ExpFunc name _ <- wmExports wm]
isLiftedIS :: WasmModule -> Bool
isLiftedIS wm = any bodyOk (map wfBody (wmFuncs wm))
  where
    bodyOk instrs = any isStructNew instrs && I_I64Const 42 `elem` instrs
      && not (I_I32WrapI64 `elem` instrs)
    isStructNew (I_StructNew _) = True
    isStructNew _ = False

regressionMod :: MstgModule
regressionMod = modWith (MVar baseValId) []
caseMod :: MstgModule
caseMod = modWith
  (MCase (MVar baseValId) scrutB (MAlgAlt intT)
    [MstgAlt (MDataAlt isC) [xB] (MVar (binderIdent xB))]) []
shadowBody :: MstgExpr
shadowBody = MLet False
  [MstgBind (MstgBinder baseValId [intR] Nothing)
    (MThunk (MLit (NumberLit "int" "7")))]
  (MVar baseValId)

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  ref <- newIORef (Tally 0)
  case compileWholeModule wasmGcProfile regressionMod of
    Left err -> check ref ("regression whole-library cross-module CAF: " ++ err) False
    Right wm -> do
      check ref "regression entry export preserved" ("entry" `elem` exportNames wm)
      check ref "regression CAF top export preserved"
        ("baseVal__v_main_LibA_u0" `elem` exportNames wm)
      check ref "regression no fabricated main export" ("main" `notElem` exportNames wm)
      check ref "positive IS 42 lifted cell, literal untouched, no wrapping" (isLiftedIS wm)
      case verifyWasmGcBytes (writeWasm wm) of
        Left err -> check ref ("regression verifier: " ++ err) False
        Right _ -> check ref "regression verifier accepts bytes" True
      check ref "regression deterministic recompile"
        (compileWholeModule wasmGcProfile regressionMod == Right wm)
  case compileModule wasmGcProfile (materializeWasmTopRefs regressionMod) entryId of
    Left err -> check ref ("regression entry compile after materialize: " ++ err) False
    Right _ -> check ref "regression entry compile after materialize" True
  case compileWholeModule wasmGcProfile caseMod of
    Left err -> check ref ("positive case scrutinee over CAF: " ++ err) False
    Right wm -> case verifyWasmGcBytes (writeWasm wm) of
      Left err -> check ref ("positive case verifier: " ++ err) False
      Right _ -> check ref "positive case scrutinee over CAF compiles+verifies" True
  check ref "positive unshadowed CAF ref materialises to nullary call"
    (entryBodyOf (materializeWasmTopRefs regressionMod) == Just (MApp baseValId []))
  check ref "positive shadowed local CAF name untouched"
    (entryBodyOf (materializeWasmTopRefs (modWith shadowBody [])) == Just shadowBody)
  expectRefusal ref "negative parameterized top as bare value"
    (compileWholeModule wasmGcProfile (modWith (MVar incId) [incItem]))
  expectRefusal ref "negative unknown cross-module variable"
    (compileWholeModule wasmGcProfile (modWith (MVar missingId) []))
  expectRefusal ref "negative string segment as bare value"
    (compileWholeModule wasmGcProfile (modWith (MVar segId)
      [MStringItem (MstgBinder segId [addrR] (Just True)) "00"]))
  Tally fails <- readIORef ref
  when (fails > 0) $ do putStrLn (show fails ++ " FAILURES"); exitFailure
  putStrLn "ALL PASS"
  exitSuccess
