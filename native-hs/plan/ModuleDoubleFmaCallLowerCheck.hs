-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- The capture is actual pinned O1 input; mutated ASTs below are refusals only.
module Main (main) where

import Control.Monad (forM_, unless)
import qualified LinkMetadata as LM
import FinishedMethod
import Jstg.Ast
import Jstg.Json
import ModuleDoubleFmaCallLower
import ModuleFpFmaLower (fpFmaShape)
import ModuleRefCaseLower (caseMethodInfos)
import ModuleRequest
import System.FilePath ((</>))

docSha, sourceSha :: String
docSha = "6686524493702b4a23abb3bb3df7ea5b24677fc4f9f7c0d48b9dc37cd1888494"
sourceSha = "897552ef806645f5670b9dd80f391d0df9f74dc5c6997d5b5d9ad9c31a96aa59"

main :: IO ()
main = do
  raw <- readFile ("tests/e2e/fixtures/native-double-fma-main" </> "Main.jstg.json")
  value <- right "captured Double FMA JSON" (parseJson raw)
  doc <- right "captured Double FMA AST" (readAstDoc value)
  assert "capture source module is Main" (astUnit doc == "main" && astModule doc == "Main")
  caller <- case [i | AstBindGroup _ binds <- astItems doc, AstBind b _ <- binds
                     , Just i <- [identity (binderIdent b)], doubleFmaCallShape doc i] of
    [i] -> pure i
    _ -> fail "expected exactly one source-bound Double FMA caller alternative"
  worker <- right "owned Double worker" (doubleFmaCallCallee doc caller)
  refs <- right "source observer references" (doubleFmaCallRefs doc caller)
  assert "worker has exact direct Double FMA source shape" (fpFmaShape doc worker)
  entryLabel <- right "source-order CAF label" (sourceEntryLabel doc caller)
  workerLabel <- right "source-order worker label" (sourceEntryLabel doc worker)
  let
      resumeLabel = entryLabel + 1
      changedAlt = RefCaseBodyAlt caller entryLabel Thunk 0 (fromInteger entryLabel) refs [] [] ["lifted"]
        [CaseWordResultResume resumeLabel 0 0 1]
      callerRow = ModuleBinding caller LM.KindCaf (Just entryLabel) Nothing Nothing Nothing Nothing Nothing refs Nothing
        (Just (BodyInfo ("b" ++ show entryLabel ++ ".info") [] [] (Just caller)))
      workerRow = ModuleBinding worker LM.KindFunction (Just workerLabel) (Just 3) (Just (replicate 3 "double"))
        (Just ["double"]) Nothing Nothing [] Nothing
        (Just (BodyInfo ("b" ++ show workerLabel ++ ".info") (replicate 3 "double") [] Nothing))
      req = ModuleRequest
        { mrUnit = astUnit doc, mrModule = astModule doc, mrDocHash = docSha, mrSrcHash = sourceSha
        , mrBlockEntries = [caller, worker], mrProgramEntry = Nothing, mrImports = []
        , mrStatics = staticEntries refs
        , mrStaticDefs = [], mrConstructors = [], mrLiterals = [], mrBindings = [callerRow, workerRow]
        , mrInventory = [caller, worker], mrRefusedBindings = [], mrRefusedRefs = [], mrBodyAlts = [changedAlt]
        }
  methods <- right "source-bound Double CAF/resume lowering" (lowerDoubleFmaCallMethods doc req changedAlt)
  (entryMethod, resumeMethod) <- case methods of
    [e, r] -> pure (e, r)
    _ -> fail "Double caller did not emit exactly an entry and one resume"
  assert "entry and continuation preserve full source identity and hashes"
    (all (\m -> fmBinding m == caller && fmDocHash m == docSha && fmSrcHash m == sourceSha) methods)
  assert "captured source literals occupy the three 64-bit argument banks"
    (and [ [FLoadRef 1, FGetField fiber "w" "[J", FLdcInt n, FLdcLong bits, FArrayStoreLong] `isSubsequence` fmCode entryMethod
         | (n, bits) <- [(0,4607182418800017409),(1,4607182418800017406),(2,-4616189618054758400)] ])
  assert "reserve and continuation publication precede Double arguments"
    (before (FInvokeVirtual fiber "reserve" "(II)Z") (FInvokeVirtual fiber "pushInfo" "(Lghcjvm/rts/Info;)V") (fmCode entryMethod)
      && before (FInvokeVirtual fiber "pushInfo" "(Lghcjvm/rts/Info;)V") FArrayStoreLong (fmCode entryMethod))
  assert "Double raw bits flow from W0 to the existing generic word apply"
    ([FLoadRef 1, FGetField fiber "w" "[J", FLdcInt 0, FArrayLoadLong, FStoreWord 2] `isSubsequence` fmCode resumeMethod
      && FInvokeStatic "ghcjvm.rts.Apply" "applyWord" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I" `elem` fmCode resumeMethod
      && [FLoadWord 2, FLdcLong (-1), FLAnd, FStoreWord 2] `isSubsequence` fmCode resumeMethod
      && not (FLdcLong 4294967295 `elem` fmCode resumeMethod))
  let provided = map mbId (mrBindings req)
      labels = [(mbId b, l) | b <- mrBindings req, Just l <- [mbLabel b]]
        ++ [(caller, resumeLabel)]
  mapM_ (\m -> right "existing FinishedMethod carrier" (validateFinishedMethod provided labels methods m)) methods
  let badWords = withResumes [CaseWordResultResume resumeLabel 0 0 0] changedAlt
      badLabel = withResumes [CaseWordResultResume (resumeLabel + 1) 0 0 1] changedAlt
  assert "wrong physical result-bank claim refuses" (isLeft (lowerDoubleFmaCallMethods doc (replaceReq badWords req) badWords))
  assert "wrong continuation label refuses" (isLeft (lowerDoubleFmaCallMethods doc req badLabel))
  forM_ ["fmaddDouble#", "fmsubDouble#", "fnmaddDouble#", "fnmsubDouble#"] $ \op -> do
    let operationDoc = mutateWorker worker (\name -> if name == "fmaddDouble#" then op else name) doc
    assert ("direct Double operation is admitted: " ++ op)
      (doubleFmaCallShape operationDoc caller
        && either (const False) ((== 2) . length) (lowerDoubleFmaCallMethods operationDoc req changedAlt))
  let unsupportedWorker = mutateWorker worker (\name -> if name == "fmaddDouble#" then "fmaddFloat#" else name) doc
      unknownWorker = mutateWorker worker (\name -> if name == "fmaddDouble#" then "foreignFma#" else name) doc
      reorderedWorker = mutateWorkerArgs worker reverse doc
      wrongResultRep = mutateWorkerResult worker "float" doc
      castChanged = mutateExpr changeCast doc
      literalChanged = mutateExpr changeLiteral doc
  assert "Float FMA cannot use the source Double caller path" (not (doubleFmaCallShape unsupportedWorker caller))
  assert "an unrecognized primitive cannot use the source Double caller path" (not (doubleFmaCallShape unknownWorker caller))
  assert "reordered worker operands cannot use the source caller path" (not (doubleFmaCallShape reorderedWorker caller))
  assert "a mismatched worker result representation cannot use the source caller path"
    (not (doubleFmaCallShape wrongResultRep caller))
  assert "a different raw-bit cast cannot use the Double observer path" (not (doubleFmaCallShape castChanged caller))
  assert "FloatBits cannot replace a source DoubleBits actual" (not (doubleFmaCallShape literalChanged caller))
  putStrLn "ModuleDoubleFmaCallLowerCheck: four direct Double FMA operations, source-bound W3 CAF, W1 observer, carrier and refusal checks passed; installed variant pipeline not run"
 where
  fiber = "ghcjvm.rts.Fiber"
  assert label ok = unless ok (fail label)
  right label = either (fail . ((label ++ ": ") ++)) pure
  isLeft (Left _) = True
  isLeft _ = False
  replaceAlt target = map (\a -> if rbaIdent a == rbaIdent target then target else a)
  replaceReq target req = req { mrBodyAlts = replaceAlt target (mrBodyAlts req) }
  withResumes rs alt@RefCaseBodyAlt{} = alt { rbaResumes = rs }
  withResumes _ alt = alt
  before a b code = case (indexOf a code, indexOf b code) of
    (Just x, Just y) -> x < y
    _ -> False
  indexOf :: Eq a => a -> [a] -> Maybe Int
  indexOf x = go 0
   where
    go _ [] = Nothing
    go i (y:ys) | x == y = Just i
                | otherwise = go (i + 1) ys
  isSubsequence [] _ = True
  isSubsequence _ [] = False
  isSubsequence xs@(x:xt) (y:ys)
    | x == y = isSubsequence xt ys
    | otherwise = isSubsequence xs ys
  -- | Total strict selection of the closure/static observer pair:
  -- pattern-matched on the source reference list with total cases.
  -- A short list refuses fail-closed with no statics, so lowering
  -- cannot invent an observer.
  staticEntries :: [LM.Identity] -> [LM.StaticEntry]
  staticEntries (_ : second : third : _) =
    [LM.StaticEntry second "closure", LM.StaticEntry third "static"]
  staticEntries _ = []
  mutateWorker ident f doc = doc { astItems = map changeItem (astItems doc) }
   where
    changeItem (AstBindGroup rec binds) = AstBindGroup rec (map changeBind binds)
    changeItem item = item
    changeBind original@(AstBind b c@AstClosure{closureBody = AstOp (PrimOp op) args reps target})
      | identity (binderIdent b) == Just ident = AstBind b (c { closureBody = AstOp (PrimOp (f op)) args reps target })
      | otherwise = original
    changeBind bind = bind
  mutateWorkerArgs ident f doc = doc { astItems = map changeItem (astItems doc) }
   where
    changeItem (AstBindGroup rec binds) = AstBindGroup rec (map changeBind binds)
    changeItem item = item
    changeBind original@(AstBind b c@AstClosure{closureBody = AstOp op args reps target})
      | identity (binderIdent b) == Just ident = AstBind b (c { closureBody = AstOp op (f args) reps target })
      | otherwise = original
    changeBind bind = bind
  mutateWorkerResult ident resultRep doc = doc { astItems = map changeItem (astItems doc) }
   where
    changeItem (AstBindGroup rec binds) = AstBindGroup rec (map changeBind binds)
    changeItem item = item
    changeBind original@(AstBind b c@AstClosure{closureTypeReps = Just [_]})
      | identity (binderIdent b) == Just ident = AstBind b (c { closureTypeReps = Just [AstRep resultRep] })
      | otherwise = original
    changeBind bind = bind
  mutateExpr change doc = doc { astItems = map changeItem (astItems doc) }
   where
    changeItem (AstBindGroup rec binds) = AstBindGroup rec (map changeBind binds)
    changeItem item = item
    changeBind (AstBind b c@AstClosure{closureBody = body}) = AstBind b (c { closureBody = walk body })
    changeBind bind = bind
    walk expr = change $ case expr of
      AstCase scrut binder typ alts -> AstCase (walk scrut) binder typ [AstAlt con bs (walk rhs) | AstAlt con bs rhs <- alts]
      AstLet rec binds body -> AstLet rec [AstBind b (mapRhs rhs) | AstBind b rhs <- binds] (walk body)
      AstLetNoEscape rec binds body -> AstLetNoEscape rec [AstBind b (mapRhs rhs) | AstBind b rhs <- binds] (walk body)
      AstTick tick body -> AstTick tick (walk body)
      other -> other
    mapRhs rhs@AstClosure{closureBody = body} = rhs { closureBody = walk body }
    mapRhs rhs = rhs
  changeCast expr = case expr of
    AstOp (PrimOp "castDoubleToWord64#") args reps target -> AstOp (PrimOp "castFloatToWord32#") args reps target
    other -> other
  changeLiteral expr = case expr of
    AstApp fun (AstLitArg (DoubleBits bits):rest) -> AstApp fun (AstLitArg (FloatBits (take 8 bits)):rest)
    other -> other
  identity (AstIdent BindingEntity (Just unit) (Just modul) "v" name parent ordinal) =
    Just (LM.Identity "binding" unit modul name "v" (fmap fromInteger ordinal) parent)
  identity _ = Nothing
  sourceEntryLabel doc wanted = scan 0 (astItems doc)
   where
    scan :: Integer -> [AstItem] -> Either String Integer
    scan _ [] = Left "source identity has no top-level code label"
    scan next (AstString{}:rest) = scan next rest
    scan next (AstBindGroup _ [AstBind binder rhs]:rest) = do
      ident <- maybe (Left "top-level closure has no full source identity") Right (identity (binderIdent binder))
      if ident == wanted then Right next else case rhs of
        AstConRhs{} -> scan next rest
        AstClosure{} -> do
          count <- case caseMethodInfos doc ident of
            Right infos -> Right (length infos)
            Left _ -> case closureBody rhs of
              AstCase _ _ _ alts -> Right (1 + length alts)
              _ -> Right 1
          scan (next + toInteger count) rest
    scan _ (_:_) = Left "source placement has a non-singleton top-level binding group"
