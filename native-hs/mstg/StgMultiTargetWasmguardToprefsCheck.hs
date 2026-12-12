-- SPDX-License-Identifier: Apache-2.0
-- | WasmGC top-reference materialisation triad (slot wasmguard):
-- bare @MVar@ references to nullary tops materialise as nullary
-- calls only for unambiguous closed tops. Regression: the same
-- top identity bound by two differing right-hand sides silently
-- aliased references to the first definition (@collectTops@
-- first-wins, materialisers keyed on the identity alone).
-- Positive: a single closed CAF top materialises and compiles;
-- an exact-duplicate top (equal right-hand side) still
-- materialises. Negative: differing duplicates and open closures
-- (declared @rhsFree@ captures, which the JVM @checkTopCaf@ and
-- @InTreeMstgPipeline.isNullaryTop@ exact semantics refuse as
-- nullary tops) stay bare and refuse fail-closed downstream; a
-- free identity captured by the referencing closure is bound in
-- its body and is never rewritten to a top call.
module Main (main) where

import Control.Monad (unless, when)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import System.Exit (exitFailure, exitSuccess)
import System.IO (BufferMode (..), hSetBuffering, stdout)

import MstgAst
import MstgToWasmGc (compileModule, compileWholeModule)
import StgMultiTargetPipeline (materializeWasmTopRefs)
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
cafId, entryId, captureId :: MstgIdent
cafId = libI "LibA" "baseVal__v_main_LibA_u0"
entryId = libI "LibB" "entry"
captureId = localIdent "captured" 0
isC, ipC, inC, intT :: MstgIdent
isC = ghcI "GHC.Internal.Bignum.Integer" "d" "IS"
ipC = ghcI "GHC.Internal.Bignum.Integer" "d" "IP"
inC = ghcI "GHC.Internal.Bignum.Integer" "d" "IN"
intT = ghcI "GHC.Internal.Bignum.Integer" "t" "Integer"
liftedR, intR :: MstgRep
liftedR = MstgRep "lifted"
intR = MstgRep "int"
cafBind :: String -> MstgBind
cafBind n = MstgBind (MstgBinder cafId [liftedR] (Just False))
  (MConRhs "caf" isC [MLitArg (NumberLit "int" n)] Nothing)
openCafBind :: MstgBind
openCafBind = MstgBind (MstgBinder cafId [liftedR] (Just False))
  (MClosure "updatable" "caf" [captureId] []
    (MLit (NumberLit "int" "42")) (Just [liftedR]) Nothing)
modWith :: [MstgItem] -> MstgExpr -> [MstgIdent] -> MstgModule
modWith cafItems body entryFree =
  MstgModule "main" "LibB" "wasmgc" "2.2-draft" [] []
    [MstgDataCon isC intT 1 1 (FieldReps [intR])]
    [MstgTyCon intT [(isC, 1), (ipC, 2), (inC, 3)]] []
    (cafItems ++
      [MBindGroup False [MstgBind (MstgBinder entryId [liftedR] (Just True))
        (MClosure "updatable" "caf" entryFree [] body (Just [liftedR]) Nothing)]])
entryBodyOf :: MstgModule -> Maybe MstgExpr
entryBodyOf mm = case [body | MBindGroup _ binds <- mstgItems mm
    , MstgBind b (MClosure _ _ _ _ body _ _) <- binds, binderIdent b == entryId] of
  (body : _) -> Just body
  [] -> Nothing
isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft (Right _) = False

dupMod, exactDupMod, openMod, singleMod, freeShadowMod :: MstgModule
dupMod = modWith [MBindGroup False [cafBind "42"], MBindGroup False [cafBind "43"]]
  (MVar cafId) []
exactDupMod = modWith [MBindGroup False [cafBind "42", cafBind "42"]] (MVar cafId) []
openMod = modWith [MBindGroup False [openCafBind]] (MVar cafId) []
singleMod = modWith [MBindGroup False [cafBind "42"]] (MVar cafId) []
freeShadowMod = modWith [MBindGroup False [cafBind "42"]] (MVar cafId) [cafId]

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  ref <- newIORef (Tally 0)
  -- Regression: differing duplicates never alias the first definition.
  check ref "regression differing duplicate top refs stay bare"
    (entryBodyOf (materializeWasmTopRefs dupMod) == Just (MVar cafId))
  expectRefusal ref "regression differing duplicate entry compile"
    (compileModule wasmGcProfile (materializeWasmTopRefs dupMod) entryId)
  expectRefusal ref "regression differing duplicate whole-module compile"
    (compileWholeModule wasmGcProfile dupMod)
  -- Positive: single closed CAF materialises and compiles+verifies.
  check ref "positive single closed CAF ref materialises"
    (entryBodyOf (materializeWasmTopRefs singleMod) == Just (MApp cafId []))
  case compileWholeModule wasmGcProfile singleMod of
    Left err -> check ref ("positive single CAF compile: " ++ err) False
    Right wm -> case verifyWasmGcBytes (writeWasm wm) of
      Left err -> check ref ("positive single CAF verifier: " ++ err) False
      Right _ -> check ref "positive single CAF compiles+verifies" True
  -- Positive: exact-duplicate binds (equal RHS) still materialise.
  check ref "positive exact-duplicate top ref materialises"
    (entryBodyOf (materializeWasmTopRefs exactDupMod) == Just (MApp cafId []))
  -- Negative: open closure (rhsFree captures) is not a nullary top.
  check ref "negative open closure ref stays bare"
    (entryBodyOf (materializeWasmTopRefs openMod) == Just (MVar cafId))
  expectRefusal ref "negative open closure whole-module compile"
    (compileWholeModule wasmGcProfile openMod)
  -- Negative: a free identity of the referencing closure is bound there.
  check ref "negative free-shadowed ref stays bare"
    (entryBodyOf (materializeWasmTopRefs freeShadowMod) == Just (MVar cafId))
  -- Negative: backend-internal materialisation also refuses duplicates.
  check ref "negative duplicate entry compile is Left"
    (isLeft (compileModule wasmGcProfile dupMod entryId))
  Tally fails <- readIORef ref
  when (fails > 0) $ do putStrLn (show fails ++ " FAILURES"); exitFailure
  putStrLn "ALL PASS"
  exitSuccess
