-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Regression contract for the imported word-call CAF family: the
-- closed updatable CAF that applies one imported lifted value to a
-- single word literal, observes the word result, and boxes it into
-- @I#@. The positive runs twice: once over the exact-contract
-- synthetic document (nullary private updatable CAF, external @LF
-- absent@ callee, @PrimAlt Int@, single @DEFAULT@ to @I#@) and once
-- over the actual unchanged captured Main through the real AST
-- decoder (byte-identical fixture, sha256 257366cc…). Every refusal
-- is a minimal mutation of the engaged shape. No oracle data, no
-- runtime execution.
module Main (main) where

import Control.Monad (forM_, unless)
import qualified LinkMetadata as LM
import FinishedMethod
import Jstg.Ast
import Jstg.Json
import ModuleBoxedWordCall
import ModuleRefCaseLower (caseShape, supportedCaseShape)
import ModuleRefTailJoin (refBodyShape)
import ModuleRequest
import System.FilePath ((</>))

docSha, sourceSha :: String
docSha = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"
sourceSha = "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"

lifted, intRep :: AstRep
lifted = AstRep "lifted"
intRep = AstRep "int"

entryIdent :: Maybe Integer -> AstIdent
entryIdent ord = AstIdent BindingEntity (Just "main") (Just "Main") "v" "main_sat" Nothing ord

calleeIdent :: AstIdent
calleeIdent = AstIdent BindingEntity (Just "main") (Just "PinnedLifecycle") "v" "entry" Nothing Nothing

calleeId :: LM.Identity
calleeId = LM.Identity "binding" "main" "PinnedLifecycle" "entry" "v" Nothing Nothing

entryId :: LM.Identity
entryId = LM.Identity "binding" "main" "Main" "main_sat" "v" (Just 0) Nothing

iHashId :: LM.Identity
iHashId = LM.Identity "constructor" "ghc-internal" "GHC.Internal.Types" "I#" "d" Nothing Nothing

iHashAst :: AstIdent
iHashAst = AstIdent ConstructorEntity (Just "ghc-internal")
  (Just "GHC.Internal.Types") "d" "I#" Nothing Nothing

intTyconAst :: AstIdent
intTyconAst = AstIdent TyconEntity (Just "ghc-internal")
  (Just "GHC.Internal.Types") "t" "Int" Nothing Nothing

resultBinder :: AstBinder
resultBinder = AstBinder (AstIdent BindingEntity Nothing Nothing "v" "ds" Nothing (Just 0)) [intRep] Nothing

-- | The exact-contract document, parameterized by the entry ordinal
-- (the observed caller carries ordinal 0) and the scrutinee literal.
contractDoc :: Maybe Integer -> AstLiteral -> AstDoc
contractDoc ord lit = AstDoc
  { astVersion = "2.2-draft", astUnit = "main", astModule = "Main", astHeader = []
  , astItems =
      [ AstBindGroup False
          [ AstBind
              -- The observed caller is a private SAT binder
              -- (@exported false@); the analyzer admits no export gate.
              (AstBinder (entryIdent ord) [lifted] (Just False))
              (AstClosure "updatable" "caf" [] []
                (AstCase (AstApp calleeIdent [AstLitArg lit]) resultBinder (PrimAlt intRep)
                  [AstAlt DefaultAlt []
                    (AstCon iHashAst [AstVar (binderIdent resultBinder)] [])])
                (Just [lifted]) Nothing)
          ]
      ]
  , astConstructors = [AstConstructor iHashAst intTyconAst 1 1 (FieldReps [intRep])]
  , astTycons = [AstTycon intTyconAst [(iHashAst, 1)]]
  , astExternals = [AstExternal calleeIdent 0 "absent" "other" (Just [lifted]) Nothing]
  }

requestFor :: Integer -> RefBodyAlt -> ModuleRequest
requestFor entry alt =
  let callerRow = ModuleBinding entryId LM.KindCaf (Just entry) Nothing Nothing
        Nothing Nothing Nothing [calleeId] Nothing
        (Just (BodyInfo ("b" ++ show entry ++ ".info") [] [] (Just entryId)))
  in ModuleRequest
    { mrUnit = "main", mrModule = "Main", mrDocHash = docSha, mrSrcHash = sourceSha
    , mrBlockEntries = [entryId], mrProgramEntry = Nothing, mrImports = []
    , mrStatics = [LM.StaticEntry calleeId "closure"]
    , mrStaticDefs = [], mrConstructors = [LM.Constructor iHashId 1 ["int"]]
    , mrLiterals = [], mrBindings = [callerRow]
    , mrInventory = [entryId], mrRefusedBindings = [], mrRefusedRefs = [], mrBodyAlts = [alt]
    }

main :: IO ()
main = do
  -- The exact contract engages with the observed ordinal-0 identity,
  -- and literal bits are derived from the AST, never hardcoded.
  source <- right "contract analysis" (analyzeBoxedWordCall (contractDoc (Just 0) (NumberLiteral "int" "0")) entryId)
  assert "callee is the imported entry value" (bwcCallee source == calleeId)
  assert "literal bits derive from the AST" (bwcLiteralBits source == 0)
  assert "result binder is the method-local Int binder"
    (bwcResultBinder source == binderIdent resultBinder)
  assert "constructor is the source I# with tag 1"
    (bwcConstructor source == iHashId && bwcConstructorTag source == 1)
  assert "shape predicate engages" (boxedWordCallShape (contractDoc (Just 0) (NumberLiteral "int" "0")) entryId)
  assert "unnumbered entry spelling engages" (boxedWordCallShape (contractDoc Nothing (NumberLiteral "int" "0"))
    (LM.Identity "binding" "main" "Main" "main_sat" "v" Nothing Nothing))
  assert "word64 literal spelling engages"
    (boxedWordCallShape (contractDoc (Just 0) (NumberLiteral "word64" "7")) entryId)
  -- Lane ownership: the established case and REF-tail lanes must not
  -- claim the contract (read-only use of their predicates; owned and
  -- edited only by their own lanes). An overlap here is a genuine
  -- ownership collision, never a silent fallback.
  let contract0 = contractDoc (Just 0) (NumberLiteral "int" "0")
  assert "exactly one lane claims the contract"
    (not (caseShape contract0 entryId) && not (supportedCaseShape contract0 entryId)
      && refBodyShape contract0 entryId == Nothing)

  -- Lowering at an arbitrary placement label emits exactly the entry
  -- plus one word-result resume; labels derive from placement.
  let entry = 7
      resume = entry + 1
      alt = RefCaseBodyAlt entryId entry Thunk 0 (fromInteger entry) [calleeId] [] [] ["lifted"]
        [CaseWordResultResume resume 0 0 1]
      req = requestFor entry alt
  methods <- right "contract lowering" (lowerBoxedWordCallMethods (contractDoc (Just 0) (NumberLiteral "int" "0")) req alt)
  (entryMethod, resumeMethod) <- case methods of
    [e, r] -> pure (e, r)
    _ -> fail "contract did not emit exactly an entry and one resume"
  assert "methods preserve identity and hashes"
    (all (\m -> fmBinding m == entryId && fmDocHash m == docSha && fmSrcHash m == sourceSha) methods)
  assert "method names derive from placement"
    (map fmName methods == ["b7", "b8"])
  assert "infos carry the word-result resume descriptor"
    (concatMap fmInfos methods == MethodInfo 7 Thunk "b7" 0 0 0 0 0 False
      : boxedWordCallResumeInfos 7)
  assert "entry reserves one REF frame before publishing the return point"
    (before (FInvokeVirtual fiber "reserve" "(II)Z")
      (FInvokeVirtual fiber "pushInfo" "(Lghcjvm/rts/Info;)V") (fmCode entryMethod))
  assert "entry applies the imported value to the source literal"
    ([FLoadRef 1, FGetField owner "statics" "[Ljava/lang/Object;", FLdcInt 0, FArrayLoad,
      FLdcLong 0,
      FInvokeStatic "ghcjvm.rts.Apply" "applyWord" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I",
      FIReturn] `isSubsequence` fmCode entryMethod)
  assert "resume discards its return Info and reads Fiber.w[0]"
    ([FLoadRef 1, FInvokeVirtual fiber "popR" "()Ljava/lang/Object;", FPop,
      FLoadRef 1, FGetField fiber "w" "[J", FLdcInt 0, FArrayLoadLong,
      FStoreWord 2] `isSubsequence` fmCode resumeMethod)
  assert "resume boxes I# through the source cons row with the 16-byte charge"
    ([FNew "ghcjvm.rts.Con$W1", FDup,
      FLoadRef 0, FGetField owner "cons" "[Lghcjvm/rts/Info;", FLdcInt 0, FArrayLoad,
      FLoadWord 2,
      FInvokeSpecial "ghcjvm.rts.Con$W1" "<init>" "(Lghcjvm/rts/Info;J)V",
      FLoadRef 1, FLdcLong 16,
      FInvokeStatic "ghcjvm.rts.AllocationCharge" "chargeAfterSuccess" "(Lghcjvm/rts/Fiber;J)V"]
      `isSubsequence` fmCode resumeMethod)
  assert "resume roots the box in r[0] and returns through the CAF update"
    (endsWithReturn (fmCode resumeMethod)
      && [FLoadRef 1, FGetField fiber "r" "[Ljava/lang/Object;", FLdcInt 0,
          FLoadRef 4, FArrayStore, FLdcInt 1, FIReturn] `isSubsequence` fmCode resumeMethod)
  let provided = [entryId]
      labels = [(entryId, entry), (entryId, resume)]
  mapM_ (\m -> right "existing FinishedMethod carrier"
    (validateFinishedMethod provided labels methods m)) methods

  -- The actual unchanged captured Main through the real AST decoder:
  -- byte-identical fixture (sha256 257366cc…, 7403 bytes), parsed by
  -- the existing reader, never mirrored by hand. Exactly one owned
  -- binding engages, and every source fact equals the contract.
  realRaw <- readFile ("tests/e2e/fixtures/bytearray-main-bridge" </> "Main.jstg.json")
  realValue <- right "captured Main JSON" (parseJson realRaw)
  realDoc <- right "captured Main AST" (readAstDoc realValue)
  assert "captured source module is Main"
    (astUnit realDoc == "main" && astModule realDoc == "Main")
  assert "captured Main carries the single private caller"
    ([i | AstBindGroup _ binds <- astItems realDoc, AstBind b _ <- binds
      , Just i <- [toIdentity (binderIdent b)], boxedWordCallShape realDoc i] == [entryId])
  assert "no established lane claims the captured caller"
    (not (caseShape realDoc entryId) && not (supportedCaseShape realDoc entryId)
      && refBodyShape realDoc entryId == Nothing)
  realSource <- right "captured Main analysis" (analyzeBoxedWordCall realDoc entryId)
  assert "captured callee, bits, binder and I# equal the contract"
    (bwcCallee realSource == calleeId && bwcLiteralBits realSource == 0
      && bwcResultBinder realSource == binderIdent resultBinder
      && bwcConstructor realSource == iHashId && bwcConstructorTag realSource == 1)
  realCtors <- case
    [LM.Constructor iHashId (fromInteger tag) (map repSpelling reps)
      | AstConstructor con _ tag _ (FieldReps reps) <- astConstructors realDoc, con == iHashAst] of
    [ctor] -> pure [ctor]
    _ -> fail "captured Main lacks exactly one I# source constructor row"
  assert "captured I# request row is tag 1 over one int field"
    (realCtors == [LM.Constructor iHashId 1 ["int"]])
  let realAlt = RefCaseBodyAlt entryId entry Thunk 0 (fromInteger entry) [calleeId] [] [] ["lifted"]
        [CaseWordResultResume resume 0 0 1]
      realReq = (requestFor entry realAlt) { mrConstructors = realCtors }
  realMethods <- right "captured Main lowering" (lowerBoxedWordCallMethods realDoc realReq realAlt)
  assert "captured Main emits entry plus word-result resume"
    (map fmName realMethods == ["b7", "b8"]
      && concatMap fmInfos realMethods == MethodInfo 7 Thunk "b7" 0 0 0 0 0 False
        : boxedWordCallResumeInfos 7)
  mapM_ (\m -> right "captured FinishedMethod carrier"
    (validateFinishedMethod provided labels realMethods m)) realMethods

  -- The I# source proof refuses every misshapen declaration: a
  -- missing row, an arity-2 row, a conflicting duplicate with the
  -- wrong tycon (previously filtered away), a duplicate identical
  -- row, a wrong field representation, and tycon rows that bind the
  -- wrong tag, duplicate the binding, or drop I# entirely.
  forM_
    [ ("missing I#", mutateCtors (const []))
    , ("arity-2 I#", mutateCtors (const
        [AstConstructor iHashAst intTyconAst 1 2 (FieldReps [intRep, intRep])]))
    , ("conflicting duplicate I#", mutateCtors (const
        [ AstConstructor iHashAst intTyconAst 1 1 (FieldReps [intRep])
        , AstConstructor iHashAst boolTyconAst 1 1 (FieldReps [intRep]) ]))
    , ("duplicate identical I#", mutateCtors (\rows -> rows ++ rows))
    , ("wrong I# field", mutateCtors (const
        [AstConstructor iHashAst intTyconAst 1 1 (FieldReps [AstRep "word64"])]))
    , ("tycon binds tag 2", mutateTycons (const [AstTycon intTyconAst [(iHashAst, 2)]]))
    , ("duplicate tycon rows", mutateTycons (\rows -> rows ++ rows))
    , ("tycon drops I#", mutateTycons (const [AstTycon intTyconAst []]))
    ] $ \(label, mutate) ->
      assert ("refusal: " ++ label)
        (not (boxedWordCallShape (mutate (contractDoc (Just 0) (NumberLiteral "int" "0"))) entryId))

  -- Every minimal mutation of the contract refuses: a reentrant
  -- caller, an open closure, a second alternative, a data
  -- alternative, a non-I# box, a swapped field, a variable actual,
  -- an owned callee, a dead callee, a missing declaration, and a
  -- direct-call declaration all stay outside this lane.
  forM_
    [ ("reentrant caller", mutateRhs (\rhs -> case rhs of
        AstClosure _ ccs free args body reps dead ->
          AstClosure "reentrant" ccs free args body reps dead
        other -> other))
    , ("open closure", mutateRhs (\rhs -> case rhs of
        AstClosure u ccs _ args body reps dead ->
          AstClosure u ccs [binderIdent resultBinder] args body reps dead
        other -> other))
    , ("two alternatives", mutateBody (\body -> case body of
        AstCase s b t [one] -> AstCase s b t [one, one]
        other -> other))
    , ("data alternative", mutateBody (\body -> case body of
        AstCase s b t [AstAlt _ bs rhs] -> AstCase s b t [AstAlt (DataAlt iHashAst) bs rhs]
        other -> other))
    , ("non-I# box", mutateBody (\body -> case body of
        AstCase s b t [AstAlt c bs (AstCon _ args reps)] ->
          AstCase s b t [AstAlt c bs (AstCon (soloAst "MkSolo#") args reps)]
        other -> other))
    , ("swapped field", mutateBody (\body -> case body of
        AstCase s b t [AstAlt c bs (AstCon con _ reps)] ->
          AstCase s b t [AstAlt c bs (AstCon con [AstVar calleeIdent] reps)]
        other -> other))
    , ("variable actual", mutateBody (\body -> case body of
        AstCase (AstApp f _) b t as ->
          AstCase (AstApp f [AstVar (binderIdent resultBinder)]) b t as
        other -> other))
    , ("dead callee", mutateExt (\row -> case row of
        AstExternal i a lf d r _ -> AstExternal i a lf d r (Just True)))
    , ("direct-call declaration", mutateExt (\row -> case row of
        AstExternal i _ _ d r _ -> AstExternal i 1 "function" d r Nothing))
    ] $ \(label, mutate) ->
      assert ("refusal: " ++ label)
        (not (boxedWordCallShape (mutate (contractDoc (Just 0) (NumberLiteral "int" "0"))) entryId))
  assert "refusal: missing callee declaration"
    (not (boxedWordCallShape (contractDoc (Just 0) (NumberLiteral "int" "0")) { astExternals = [] } entryId))
  assert "refusal: owned callee stays outside the imported lane"
    (not (boxedWordCallShape ownedCalleeDoc
      (LM.Identity "binding" "main" "Main" "caller" "v" (Just 0) Nothing)))
  assert "refusal: nullary REF tail is not a word-call case"
    (not (boxedWordCallShape tailDoc
      (LM.Identity "binding" "main" "Main" "tail" "v" (Just 0) Nothing)))

  -- Lowering agrees every placement claim: a wrong result-bank claim,
  -- a wrong resume label, a wrong reference row, and a resume-less
  -- alternative all refuse instead of emitting.
  let badBanks = withResumes [CaseWordResultResume resume 0 0 0] alt
      badLabel = withResumes [CaseWordResultResume (resume + 1) 0 0 1] alt
      badRefs = RefCaseBodyAlt entryId entry Thunk 0 (fromInteger entry) [] [] [] ["lifted"]
        [CaseWordResultResume resume 0 0 1]
      noResume = RefBodyAlt entryId entry Thunk 0 (fromInteger entry) [calleeId] [] [] ["lifted"]
      doc = contractDoc (Just 0) (NumberLiteral "int" "0")
  assert "refusal: wrong physical result-bank claim"
    (isLeft (lowerBoxedWordCallMethods doc (requestFor entry badBanks) badBanks))
  assert "refusal: wrong continuation label"
    (isLeft (lowerBoxedWordCallMethods doc req badLabel))
  assert "refusal: wrong reference row"
    (isLeft (lowerBoxedWordCallMethods doc (requestFor entry badRefs) badRefs))
  assert "refusal: resume-less alternative"
    (isLeft (lowerBoxedWordCallMethods doc (requestFor entry noResume) noResume))
  putStrLn "ModuleBoxedWordCallCheck: captured Main positive, imported word-call CAF shape, I# proof/mutants, emission, carrier and refusal checks passed; installed program stage not run"
  where
    fiber = "ghcjvm.rts.Fiber"
    owner = "hs/main/Main"
    assert label ok = unless ok (fail label)
    right label = either (fail . ((label ++ ": ") ++)) pure
    isLeft (Left _) = True
    isLeft _ = False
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
    -- | Total strict check that the emitted resume code ends in a
    -- return: pattern-matched end-of-list scan with total cases.
    endsWithReturn :: [FinishedOp] -> Bool
    endsWithReturn = go False
     where
      go acc [] = acc
      go _ (FIReturn : rest) = go True rest
      go _ (_ : rest) = go False rest
    soloAst name = AstIdent ConstructorEntity (Just "ghc-internal")
      (Just "GHC.Internal.Types") "d" name Nothing Nothing
    toIdentity ident = case ident of
      AstIdent BindingEntity (Just unit) (Just modul) "v" name parent ordinal ->
        Just (LM.Identity "binding" unit modul name "v" (fmap fromInteger ordinal) parent)
      _ -> Nothing
    mutateRhs f doc = doc { astItems = map changeItem (astItems doc) }
     where
      changeItem (AstBindGroup rec binds) = AstBindGroup rec (map changeBind binds)
      changeItem item = item
      changeBind (AstBind b rhs@AstClosure{}) = AstBind b (f rhs)
      changeBind bind = bind
    mutateBody f doc = mutateRhs g doc
     where
      g rhs@AstClosure{closureBody = body} = rhs { closureBody = f body }
      g rhs = rhs
    mutateExt f doc = doc { astExternals = map f (astExternals doc) }
    withResumes rs alt@RefCaseBodyAlt{} = alt { rbaResumes = rs }
    withResumes _ alt = alt
    mutateCtors f doc = doc { astConstructors = f (astConstructors doc) }
    mutateTycons f doc = doc { astTycons = f (astTycons doc) }
    boolTyconAst = AstIdent TyconEntity (Just "ghc-internal")
      (Just "GHC.Internal.Types") "t" "Bool" Nothing Nothing
    -- An owned-CAF callee variant: the callee is bound in-document,
    -- so the imported lane must not engage.
    ownedCalleeDoc =
      let ownCallee = AstIdent BindingEntity (Just "main") (Just "Main") "v" "owned" Nothing Nothing
          ownBinder = AstBinder ownCallee [lifted] (Just True)
          ownRhs = AstClosure "updatable" "caf" [] [] (AstLit (NumberLiteral "int" "1")) (Just [lifted]) Nothing
          callerBinder = AstBinder
            (AstIdent BindingEntity (Just "main") (Just "Main") "v" "caller" Nothing (Just 0))
            [lifted] (Just True)
          callerRhs = AstClosure "updatable" "caf" [] []
            (AstCase (AstApp ownCallee [AstLitArg (NumberLiteral "int" "0")]) resultBinder
              (PrimAlt intRep)
              [AstAlt DefaultAlt [] (AstCon iHashAst [AstVar (binderIdent resultBinder)] [])])
            (Just [lifted]) Nothing
          base = contractDoc (Just 0) (NumberLiteral "int" "0")
      in base { astItems =
        [ AstBindGroup False [AstBind ownBinder ownRhs]
        , AstBindGroup False [AstBind callerBinder callerRhs]
        ], astExternals = [] }
    -- A nullary REF tail (updatable CAF over a direct application):
    -- the existing tail lane owns it, never this case lane.
    tailDoc =
      let binder = AstBinder
            (AstIdent BindingEntity (Just "main") (Just "Main") "v" "tail" Nothing (Just 0))
            [lifted] (Just True)
          rhs = AstClosure "updatable" "caf" [] []
            (AstApp calleeIdent [AstLitArg (NumberLiteral "int" "0")]) (Just [lifted]) Nothing
          base = contractDoc (Just 0) (NumberLiteral "int" "0")
      in base { astItems = [AstBindGroup False [AstBind binder rhs]] }
