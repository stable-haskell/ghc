-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused source-bound emitter checks for the captured cgrun005 local lets.
module Main (main) where

import Control.Monad (unless)
import Data.Either (isLeft)
import qualified LinkMetadata as LM
import FinishedMethod
import Jstg.Ast
import Jstg.Json (parseJson)
import ModuleLocalThunkMethods
import ModulePrivateInfo (PrivateInfo (..))
import ModuleProduce
import ModuleRequest

main :: IO ()
main = do
  raw <- readFile "tests/e2e/fixtures/upstream-cgrun005/Main.jstg.json"
  doc <- either fail pure (parseJson raw >>= readAstDoc)
  produced <- either fail pure (produceModule doc docHash srcHash [])
  let req = pmRequest produced
  either fail pure (validateSourceModuleRequest doc req)
  alt@RefLetBodyAlt{} <- case [a | a@RefLetBodyAlt{} <- mrBodyAlts req] of
    [one] -> pure one
    _ -> fail "expected exactly one closed-let body alternative"
  methods <- either fail pure (lowerClosedLetMethods doc req alt)
  assert "primary plus three private methods" (length methods == 4)
  assert "source-ordered labels 0 through 3"
    (map fmName methods == ["b0", "b1", "b2", "b3"])
  assert "four locals per method and source-bound hashes"
    (all (\m -> fmMaxLocals m == 4 && fmDocHash m == docHash && fmSrcHash m == srcHash) methods)
  let code = concatMap fmCode methods
  assert "aggregate 4R reservation precedes each method allocation"
    (all reserveBeforeAllocation methods)
  assert "five I# boxes use successful-construction 16-byte charges"
    (count (FNew "ghcjvm.rts.Con$W1") code == 5
      && count (FLdcLong 16) code == 5
      && count (FInvokeStatic "ghcjvm.rts.AllocationCharge" "chargeAfterSuccess"
          "(Lghcjvm/rts/Fiber;J)V") code == 5)
  assert "three local values use ordinary Thunk(Info) allocation"
    (count (FNew "ghcjvm.rts.Thunk") code == 3
      && count (FInvokeSpecial "ghcjvm.rts.Thunk" "<init>" "(Lghcjvm/rts/Info;)V") code == 3
      && count (FGetField "hs/main/Main" "infos" "[Lghcjvm/rts/Info;") code == 3
      && not (any isCafFactory code))
  assert "every allocated local is rooted before the next allocation"
    (count (FInvokeVirtual "ghcjvm.rts.Fiber" "pushR" "(Ljava/lang/Object;)V") code == 8
      && count (FInvokeStatic "ghcjvm.rts.ApplyFrame" "ref" "()Lghcjvm/rts/Info;") code == 8
      && count (FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V") code == 8)
  assert "all four methods tail-apply the proven source globals"
    (count (FInvokeStatic "ghcjvm.rts.Apply" "applyRef"
      "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I") code == 4)
  assert "lexical allocation order leaves each local thunk delayed"
    (map allocationKinds methods == [["int", "thunk"], ["int", "thunk"],
      ["int", "thunk"], ["int", "int"]])
  assert "I# payload words match the five source literals"
    (concatMap chargeWords methods == [6,4,32767,2,1])
  assert "private thunk Info loads use source indices in preorder"
    (concatMap thunkInfoIndices methods == [1,2,3])
  assert "the first local publishes before the second allocation"
    (all allocationsPublishedBeforeSibling methods)
  let privateRows = bodyAltPrivateInfos alt
      noRows = alt {rbaPrivateInfos = []}
      duplicateRows = alt {rbaPrivateInfos = privateRows ++ take 1 privateRows}
      wrongIndex = case privateRows of
        row : rest -> alt {rbaPrivateInfos = row {piInfoIndex = piInfoIndex row + 1} : rest}
        [] -> alt
      wrongPath = case privateRows of
        row : rest -> alt {rbaPrivateInfos = row {piPath = [999]} : rest}
        [] -> alt
      erased = RefBodyAlt (rbaIdent alt) (rbaLabel alt) (rbaKind alt)
        (rbaArity alt) (rbaInfoIndex alt) (rbaRefs alt) (rbaCaptures alt)
        (rbaArgSpells alt) (rbaResultReps alt)
      missingStatic = req {mrStatics = filter ((/= firstRef (rbaRefs alt)) . LM.staticEntryId) (mrStatics req)}
  mapM_ (\(name, request, bodyAlt) -> assert name
    (isLeft (lowerClosedLetMethods doc request bodyAlt)))
    [ ("missing private Info rows refuse", req, noRows)
    , ("duplicate private Info rows refuse", req, duplicateRows)
    , ("wrong private Info index refuses", req, wrongIndex)
    , ("wrong private lexical path refuses", req, wrongPath)
    , ("erased RefLetBodyAlt variant refuses", req, erased)
    , ("missing source static refuses", missingStatic, alt)
    ]
  -- Rebind the mutated alternative into the whole request so these controls
  -- exercise the source key/path join rather than only alt membership.
  otherOwner<-case [mbId b | b<-mrBindings req,mbKind b==LM.KindCaf,mbId b/=rbaIdent alt] of
    candidate:_->pure candidate
    []->fail "actual fixture needs another public owner"
  let ownerMismatch=alt{rbaPrivateInfos=[row{piOwner=otherOwner} | row<-privateRows]}
      pathMismatch=case privateRows of
        first:second:rest->alt{rbaPrivateInfos=first{piPath=piPath second}:second{piPath=piPath first}:rest}
        _->alt
      rebound a=req{mrBodyAlts=[if rbaIdent old==rbaIdent alt then a else old | old<-mrBodyAlts req]}
  mapM_ (\(name,a)->assert name (isLeft (lowerClosedLetMethods doc (rebound a) a)))
    [("private declaration cannot borrow another real public owner",ownerMismatch)
    ,("valid lexical paths cannot be swapped between private local keys",pathMismatch)]
  putStrLn "ModuleLocalThunkMethodsCheck: cgrun005 source-bound ordinary thunk methods passed"
  where
    docHash = "01dc31e549c4740fd4206167ad89f9e165ea6e0feba4cdc19652180337d7145e"
    srcHash = "19c9379d2a97451a1d04023a41365341444bfb9f362ab2361bdd310be271d401"
    assert label condition = unless condition (fail ("assertion failed: " ++ label))
    count wanted = length . filter (== wanted)
    isCafFactory (FInvokeStatic _ name _) = name == "cafThunk"
    isCafFactory _ = False
    firstRef (value : _) = value
    firstRef [] = LM.Identity "binding" "missing" "Missing" "missing" "v" Nothing Nothing
    reserveBeforeAllocation method = case (fmCode method, firstAllocation (fmCode method)) of
      (FLabel _ : FLoadRef 1 : FLdcInt 0 : FLdcInt 4 :
        FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z" : _, Just ix) ->
          ix > 4 && ix < length (fmCode method)
      _ -> False
    firstAllocation ops = case [i | (i,op) <- zip [0..] ops, op `elem`
        [FNew "ghcjvm.rts.Con$W1", FNew "ghcjvm.rts.Thunk"]] of
      i : _ -> Just i
      [] -> Nothing
    allocationKinds method = [kind | op <- fmCode method, kind <- case op of
      FNew "ghcjvm.rts.Con$W1" -> ["int"]
      FNew "ghcjvm.rts.Thunk" -> ["thunk"]
      _ -> []]
    chargeWords method = wordsFrom (fmCode method)
    wordsFrom (FArrayLoad : FLdcLong word : FInvokeSpecial "ghcjvm.rts.Con$W1" "<init>" _ : rest) =
      word : wordsFrom rest
    wordsFrom (_ : rest) = wordsFrom rest
    wordsFrom [] = []
    thunkInfoIndices method = [index | (FGetField "hs/main/Main" "infos" _, FLdcInt index) <-
      zip (fmCode method) (drop 1 (fmCode method))]
    allocationsPublishedBeforeSibling method = case
      [index | (index,op) <- zip [0..] (fmCode method), op `elem`
        [FNew "ghcjvm.rts.Con$W1",FNew "ghcjvm.rts.Thunk"]] of
      first : second : _ -> FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo"
        "(Lghcjvm/rts/Info;)V" `elem` take (second-first) (drop first (fmCode method))
      _ -> False
