-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
module Main (main) where

import Control.Monad (unless)
import Data.List (sortOn)
import Data.Either (isLeft)
import System.Directory (createDirectoryIfMissing)
import System.Environment (getArgs)
import System.FilePath ((</>))
import qualified LinkMetadata as LM
import FinishedMethod
import Jstg.Ast
import Jstg.Json
import ModuleConstructorWorkerPlan
import ModuleConstructorWorkerMethods
import ModuleRequest

main :: IO ()
main = do
  args <- getArgs
  outputDir <- case args of
    [] -> pure Nothing
    ["--emit-dir", directory] -> pure (Just directory)
    _ -> fail "usage: constructor-worker-plan-check [--emit-dir DIR]"
  raw <- readFile "tests/e2e/fixtures/upstream-cgrun007/Main.jstg.json"
  doc <- either fail pure (parseJson raw >>= readAstDoc)
  constructors <- either fail pure (workerConstructorRows doc)
  let candidates = sortOn (either (const 2147483647) workerConstructorTag . lowerConstructorWorkerPlan doc constructors)
        (filter (constructorWorkerShape doc) (sourceBindingIds doc))
  unless (length candidates == 2) $ do
    let diagnostics = [(LM.identName ident, lowerConstructorWorkerPlan doc constructors ident)
          | ident <- sourceBindingIds doc]
    fail ("expected exactly two supported direct constructor workers; source checks: " ++ show diagnostics)
  plans <- mapM (\entry -> either fail pure (lowerConstructorWorkerPlan doc constructors entry)) candidates
  unless (map workerArity plans == [1,2] && map workerConstructorTag plans == [1,2])
    (fail "source constructor-worker arity/tag mapping changed")
  mapM_ checkPlan plans
  let labels = zip candidates [0..]
      alts = [RefBodyAlt entry label Function arity (fromInteger label) [] []
        (replicate arity "lifted") ["lifted"]
        | (plan, (entry, label)) <- zip plans labels, let arity = workerArity plan]
      bindings = [ModuleBinding entry LM.KindFunction (Just label) (Just (toInteger arity))
        (Just (replicate arity "lifted")) (Just ["lifted"]) Nothing Nothing [] Nothing
        (Just (BodyInfo ("b" ++ show label ++ ".info") (replicate arity "lifted") [] Nothing))
        | (plan, (entry, label)) <- zip plans labels, let arity = workerArity plan]
      req = ModuleRequest (astUnit doc) (astModule doc) docHash sourceHash candidates Nothing [] [] []
        constructors [] bindings candidates [] [] alts
  methods <- mapM (\entry -> do
      alt <- case [candidate | candidate@RefBodyAlt{} <- mrBodyAlts req, rbaIdent candidate == entry] of
        [one] -> pure one
        _ -> fail "synthetic component request lost a unique worker alternative"
      either fail pure (lowerConstructorWorkerMethods doc req alt)) candidates
  let flattened = concat methods
  unless (length flattened == 2) (fail "constructor worker method count changed")
  let provided = map fmBinding flattened
      labelMap = [(fmBinding method, toInteger (miIndex info)) | method <- flattened, info <- fmInfos method]
  mapM_ (\method -> do
      either fail pure (validateFinishedMethod provided labelMap flattened method)
      info <- case fmInfos method of
        [one] -> pure one
        _ -> fail "constructor worker method must have exactly one info"
      arity <- case lookup (fmBinding method) [(workerEntry plan, workerArity plan) | plan <- plans] of
        Just one -> pure one
        Nothing -> fail "constructor worker method binding is not source-derived"
      unless (fmInfos method == [MethodInfo (miIndex info) Function (fmName method)
          arity 0 arity 0 0 False])
        (fail "constructor-worker runtime info is not refs-only FUNCTION geometry")) flattened
  case outputDir of
    Nothing -> pure ()
    Just directory -> do
      createDirectoryIfMissing True directory
      mapM_ (\method -> case fmInfos method of
          [info] -> writeFile (directory </> ("method-" ++ show (miIndex info) ++ ".json"))
            (encodeFinishedMethod method ++ "\n")
          _ -> fail "constructor worker method output needs exactly one info") flattened
  case plans of
    [leafPlan, branchPlan] -> case workerFormals leafPlan of
      [formal] -> do
        let changedSource = doc { astItems = map (swapFormal formal) (astItems doc) }
            badLayout = doc { astConstructors = map changeBranchLayout (astConstructors doc) }
        unless (isLeft (lowerConstructorWorkerPlan changedSource constructors (workerEntry leafPlan)))
          (fail "changed source formal identity/order was accepted")
        unless (isLeft (lowerConstructorWorkerPlan doc (reverse constructors) (workerEntry leafPlan)))
          (fail "reordered constructor table was accepted")
        unless (isLeft (lowerConstructorWorkerPlan doc (constructors ++ take 1 constructors) (workerEntry leafPlan)))
          (fail "duplicate source constructor table row was accepted")
        unless (isLeft (lowerConstructorWorkerPlan badLayout constructors (workerEntry branchPlan)))
          (fail "request constructor layout cannot override source formals")
      _ -> fail "first constructor worker is not the one-formal source fixture"
    _ -> fail "constructor-worker plan count changed"
  putStrLn "ModuleConstructorWorkerPlanCheck: cgrun007 Leaf/Branch source plans and synthetic component methods passed; full module placement remains outside this slice"
 where
  checkPlan plan = do
    let ops = emitConstructorWorkerBody plan
        arity = workerArity plan
        ctor = if arity == 1 then "ghcjvm.rts.Con$R1" else "ghcjvm.rts.Con$R2"
        descriptor = if arity == 1 then "(Lghcjvm/rts/Info;Ljava/lang/Object;)V"
          else "(Lghcjvm/rts/Info;Ljava/lang/Object;Ljava/lang/Object;)V"
        prefix = [FNew ctor, FDup, FLoadRef 0,
          FGetField (workerOwner plan) "cons" "[Lghcjvm/rts/Info;",
          FLdcInt (workerConstructorIndex plan), FArrayLoad]
        args = concat [[FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;",
          FLdcInt index, FArrayLoad] | index <- [0 .. arity - 1]]
        clearOps = concat [[FLoadRef 1, FLdcInt index,
          FInvokeVirtual "ghcjvm.rts.Fiber" "takeR" "(I)Ljava/lang/Object;", FStoreRef 2]
          | index <- [1 .. 63]]
        allocationWindow = prefix ++ args ++ [FInvokeSpecial ctor "<init>" descriptor, FStoreRef 2]
        publish = [FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;",
          FLdcInt 0, FLoadRef 2, FArrayStore]
    unless (allocationWindow `isSubsequenceOf` ops
        && FInvokeSpecial ctor "<init>" descriptor `elem` ops
        && publish `isSubsequenceOf` ops
        && FInvokeStatic "ghcjvm.rts.HeapClosureOps" "constructorSizeWords" "(Lghcjvm/rts/Info;)I" `elem` ops
        && FInvokeStatic "ghcjvm.rts.AllocationCharge" "chargeAfterSuccess" "(Lghcjvm/rts/Fiber;J)V" `elem` ops
        && clearOps `isSubsequenceOf` ops
        && endsWithReturn ops)
      (fail ("constructor method fragment invariant failed: " ++ show
        ( take (length prefix) ops == prefix, FInvokeSpecial ctor "<init>" descriptor `elem` ops,
          publish `isSubsequenceOf` ops,
          FInvokeStatic "ghcjvm.rts.HeapClosureOps" "constructorSizeWords" "(Lghcjvm/rts/Info;)I" `elem` ops,
          FInvokeStatic "ghcjvm.rts.AllocationCharge" "chargeAfterSuccess" "(Lghcjvm/rts/Fiber;J)V" `elem` ops,
          length [() | FInvokeVirtual "ghcjvm.rts.Fiber" "takeR" "(I)Ljava/lang/Object;" <- ops], endsWithReturn ops)))
  isSubsequenceOf needle haystack = go needle haystack
   where
    go [] _ = True
    go _ [] = False
    go xs@(x:rest) (y:ys) | x == y = go rest ys
                           | otherwise = go xs ys
  -- | Total strict check that an emitted method body ends in a
  -- return: pattern-matched end-of-list scan with total cases.
  endsWithReturn :: [FinishedOp] -> Bool
  endsWithReturn = go False
   where
    go acc [] = acc
    go _ (FIReturn : rest) = go True rest
    go _ (_ : rest) = go False rest
  swapFormal target item = case item of
    AstBindGroup recursive binds -> AstBindGroup recursive (map (\binding -> case binding of
      AstBind binder rhs -> AstBind binder (case rhs of
        c@AstClosure{} -> c { closureBody = rewrite (closureBody c) }
        _ -> rhs)) binds)
    _ -> item
   where
    rewrite (AstCon con [AstVar ident_] ticks) | ident_ == target =
      AstCon con [AstVar (target { identName = identName target ++ "_changed" })] ticks
    rewrite expr = expr
  changeBranchLayout row@(AstConstructor con tycon tag arity (FieldReps _))
    | identName con == "Branch" = AstConstructor con tycon tag arity (FieldReps [AstRep "int", AstRep "lifted"])
    | otherwise = row
  changeBranchLayout row = row
  sourceBindingIds source = [identity | AstBindGroup False binds <- astItems source, AstBind binder _ <- binds
      , Just identity <- [toIdentity (binderIdent binder)]]
  toIdentity (AstIdent BindingEntity (Just unit) (Just modul) "v" name parent ordinal)
    | not (null unit) && not (null modul) && not (null name) =
        Just (LM.Identity "binding" unit modul name "v" (fmap fromInteger ordinal) parent)
  toIdentity _ = Nothing
  docHash = "6fdc9b819d573cbbddadf614a1ea2a857d746c3db3a91163dd570412c6986c5e"
  sourceHash = "99229ba801a294e7d60b05f07480219f4f7859e57f9ff7bbfd89a2f8a492aeb6"
