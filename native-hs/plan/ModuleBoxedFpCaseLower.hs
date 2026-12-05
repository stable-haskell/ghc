-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source-bound analysis for one boxed Float32 bitcast case spine.
--
-- Prove the static F# payload and exact pure bitcast continuation from the
-- pinned source. Emit the updatable CAF as an ordinary THUNK; the static
-- constructor is already WHNF and the normal itos call computes the text.
module ModuleBoxedFpCaseLower
  ( BoxedFpCaseSource (..)
  , analyzeBoxedFpCase
  , findBoxedFpCases
  , boxedFpCaseShape
  , lowerBoxedFpCaseMethods
  ) where

import Control.Monad (unless)
import qualified Data.Set as Set
import qualified LinkMetadata as LM
import FinishedMethod
import Jstg.Ast
import ModuleRequest
import StaticFpPayload (staticFpPayloadFor)

-- Note [B3 Plan Fp Mod Perf]: see 'ModuleGlobalRefs' for the full
-- note. Source-reference dedup over keyless 'LM.Identity' rides
-- 'LM.identityKey' through keyed order-preserving dedup (@O(N log N)@,
-- byte-identical output).

-- | Keyed order-preserving dedup, exact 'nub' output for a key that
-- is injective on the element equality
-- (See Note [B3 Plan Fp Mod Perf]).
ordNubOn :: Ord b => (a -> b) -> [a] -> [a]
ordNubOn keyOf = go Set.empty
  where
    go _ [] = []
    go seen (x : xs) =
      let k = keyOf x
      in if k `Set.member` seen
        then go seen xs
        else x : go (Set.insert k seen) xs

-- | Facts recovered from one exact source body. Names never select a lane;
-- all identities and local binders are retained from the AST.
data BoxedFpCaseSource = BoxedFpCaseSource
  { bfcEntry :: LM.Identity
  , bfcStaticFloat :: LM.Identity
  , bfcFloatCaseBinder :: AstIdent
  , bfcFloatFieldBinder :: AstIdent
  , bfcFloatBits :: String
  , bfcFloatConstructorTag :: Int
  , bfcIntBinder :: AstIdent
  , bfcItos :: LM.Identity
  , bfcNil :: LM.Identity
  } deriving (Eq, Show)

analyzeBoxedFpCase :: AstDoc -> LM.Identity -> Either String BoxedFpCaseSource
analyzeBoxedFpCase doc wanted = do
  unless (LM.identEntity wanted == "binding"
      && LM.identUnit wanted == astUnit doc
      && LM.identModule wanted == astModule doc
      && LM.identNs wanted == "v")
    (Left "boxed Float case entry identity is outside the source module")
  (entryBinder, rhs) <- case
    [(binder, rhs) | AstBindGroup _ binds <- astItems doc, AstBind binder rhs <- binds
      , toBindingIdentity (binderIdent binder) == Just wanted] of
    [one] -> Right one
    [] -> Left "boxed Float case entry is missing from the source document"
    _ -> Left "boxed Float case entry is not unique in the source document"
  unless (binderReps entryBinder == [lifted] && binderExported entryBinder == Just True)
    (Left "boxed Float case entry is not an exported lifted CAF")
  body <- case rhs of
    AstClosure "updatable" "caf" [] [] expression (Just [rep]) dead
      | rep == lifted && dead /= Just True -> Right expression
    _ -> Left "boxed Float case entry is not a closed updatable CAF"
  (caseBinder, floatField, floatGlobal, intBinder, itos, nil) <- exactSpine body
  bits <- checkStaticFloat doc floatGlobal
  tag <- checkFloatConstructor doc
  checkExternals doc itos nil
  pure (BoxedFpCaseSource wanted floatGlobal caseBinder floatField bits tag intBinder itos nil)
  where
    lifted = AstRep "lifted"
    intRep = AstRep "int"
    floatRep = AstRep "float"
    word32Rep = AstRep "word32"
    wordRep = AstRep "word"

    exactSpine expr = case expr of
      AstCase (AstApp edge []) caseBinder (AlgAlt tycon)
        [AstAlt (DataAlt constructor) [floatField]
          (AstCase (AstOp (PrimOp "castFloatToWord32#") [AstVar castArg] [result32] Nothing)
            binder32 (PrimAlt alt32)
            [AstAlt DefaultAlt []
              (AstCase (AstOp (PrimOp "word32ToWord#") [AstVar word32Arg] [resultWord] Nothing)
                binderWord (PrimAlt altWord)
                [AstAlt DefaultAlt []
                  (AstCase (AstOp (PrimOp "word2Int#") [AstVar wordArg] [resultInt] Nothing)
                    binderInt (PrimAlt altInt)
                    [AstAlt DefaultAlt [] (AstApp itosArg [AstVar intArg, AstVar nilArg])])])])]
        | canonical TyconEntity "Float" tycon
        , canonical ConstructorEntity "F#" constructor
        , binderReps caseBinder == [lifted] && validLocal (binderIdent caseBinder)
        , binderReps floatField == [floatRep] && validLocal (binderIdent floatField)
        , castArg == binderIdent floatField
        , result32 == word32Rep && binderReps binder32 == [word32Rep]
        , alt32 == word32Rep && validLocal (binderIdent binder32)
        , word32Arg == binderIdent binder32
        , resultWord == wordRep && binderReps binderWord == [wordRep]
        , altWord == wordRep && validLocal (binderIdent binderWord)
        , wordArg == binderIdent binderWord
        , resultInt == intRep && binderReps binderInt == [intRep]
        , altInt == intRep && validLocal (binderIdent binderInt)
        , intArg == binderIdent binderInt
        , nilArg /= voidIdentity
        , Just edgeKey <- toIdentity edge
        , Just itosKey <- toIdentity itosArg
        , Just nilKey <- toIdentity nilArg ->
            Right (binderIdent caseBinder, binderIdent floatField, edgeKey,
              binderIdent binderInt, itosKey, nilKey)
      _ -> Left "boxed Float case body is outside the exact F#/bitcast/word32/word/int/itos spine"

    checkStaticFloat sourceDoc edge = do
      rows <- case
        [(binder, rhs) | AstBindGroup _ binds <- astItems sourceDoc, AstBind binder rhs <- binds
          , toBindingIdentity (binderIdent binder) == Just edge] of
        [(binder, rhs)] -> Right [(binder, rhs)]
        [] -> Left "boxed Float case scrutinee has no source static binding"
        _ -> Left "boxed Float case scrutinee source binding is ambiguous"
      case rows of
        [(binder, AstConRhs "dont-care" constructor [AstLitArg (FloatBits bits)] Nothing)] -> do
          unless (binderReps binder == [lifted] && binderExported binder == Just True)
            (Left "boxed Float case scrutinee is not an exported lifted static")
          unless (toIdentity constructor == Just (canonicalId ConstructorEntity "F#" "GHC.Internal.Types"))
            (Left "boxed Float case scrutinee is not the source F# static constructor")
          _ <- either (Left . ("boxed Float static payload: " ++)) Right
            (staticFpPayloadFor "float" (FloatBits bits))
          pure bits
        _ -> Left "boxed Float case scrutinee is not one source F# FloatBits static"

    checkFloatConstructor sourceDoc = do
      let constructor = canonicalId ConstructorEntity "F#" "GHC.Internal.Types"
          tycon = canonicalId TyconEntity "Float" "GHC.Internal.Types"
          rows = [(tc, tag, arity, layout)
            | AstConstructor ident tc tag arity layout <- astConstructors sourceDoc
            , toIdentity ident == Just constructor]
      case rows of
        [(tc, tag, 1, FieldReps [rep])]
          | toIdentity tc == Just tycon && rep == floatRep && tag >= 0 && tag <= 2147483647 -> do
              let expectedCon = AstIdent ConstructorEntity (Just "ghc-internal")
                    (Just "GHC.Internal.Types") "d" "F#" Nothing Nothing
                  tyconRows = [tags | AstTycon ident tags <- astTycons sourceDoc, toIdentity ident == Just tycon]
              unless (tyconRows == [[(expectedCon, tag)]])
                (Left "boxed Float F# tag disagrees with the unique source Float tycon")
              pure (fromInteger tag)
        [] -> Left "boxed Float source lacks an F# single-Float field layout"
        _ -> Left "boxed Float F# constructor source declaration is duplicate or incompatible"

    checkExternals sourceDoc itos nil = do
      let itosId = canonicalId BindingEntity "itos" "GHC.Internal.Show"
          nilId = canonicalId BindingEntity "[]" "GHC.Internal.Types"
          rows target = [(arity, lifecycle, reps, dead)
            | AstExternal ident arity lifecycle _ reps dead <- astExternals sourceDoc
            , toBindingIdentity ident == Just target]
      unless (itos == itosId && rows itosId == [(2, "function", Just [lifted], Nothing)])
        (Left "boxed Float tail lacks the unique source itos function declaration")
      unless (nil == nilId && rows nilId == [(0, "constructor", Just [lifted], Nothing)])
        (Left "boxed Float tail lacks the unique source [] constructor value")

    validLocal (AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ordinal)) =
      not (null name) && ordinal >= 0 && ordinal <= 2147483647
    validLocal _ = False

boxedFpCaseShape :: AstDoc -> LM.Identity -> Bool
boxedFpCaseShape doc ident = case analyzeBoxedFpCase doc ident of
  Right _ -> True
  Left _ -> False

-- | Emit the source-proven updatable CAF as one ordinary THUNK method.
-- Its scrutinee is a unique static F# value, already WHNF, so the source
-- case can continue inline after the constructor payload is read. The
-- three pure bitcast primops are represented as raw integer bit operations;
-- itos remains a normal source-proven call and computes the observed text.
lowerBoxedFpCaseMethods
  :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String [FinishedMethod]
lowerBoxedFpCaseMethods doc req alt = do
  ident <- case alt of
    RefBodyAlt{} -> Right (rbaIdent alt)
    _ -> Left "boxed Float lowering requires an ordinary source CAF alternative"
  source <- analyzeBoxedFpCase doc ident
  let entryLabel = rbaLabel alt
      owner = "hs/" ++ astUnit doc ++ "/" ++ map slash (astModule doc)
      descriptor = "(Lghcjvm/rts/Fiber;)I"
      sourceRefs = ordNubOn LM.identityKey [bfcStaticFloat source, bfcItos source, bfcNil source]
  unless (mrUnit req == astUnit doc && mrModule req == astModule doc)
    (Left "boxed Float request identity differs from the source document")
  unless (entryLabel >= 0 && entryLabel < 2147483647
      && rbaInfoIndex alt == fromInteger entryLabel)
    (Left "boxed Float CAF placement label is invalid")
  binding <- case [row | row <- mrBindings req, mbId row == ident] of
    [row] -> Right row
    [] -> Left "boxed Float CAF binding is missing from the request"
    _ -> Left "boxed Float CAF binding is ambiguous in the request"
  unless (mbKind binding == LM.KindCaf && mbLabel binding == Just entryLabel
      && mbArity binding == Nothing && mbArgReps binding == Nothing
      && mbResultReps binding == Nothing && mbBody binding == Nothing
      && mbInfo binding == Just (BodyInfo ("b" ++ show entryLabel ++ ".info") [] [] Nothing)
      && mbRefs binding == sourceRefs)
    (Left "boxed Float request CAF row disagrees with its source closure")
  unless (rbaKind alt == Thunk && rbaArity alt == 0 && rbaArgSpells alt == []
      && rbaResultReps alt == ["lifted"] && null (rbaCaptures alt)
      && rbaRefs alt == sourceRefs)
    (Left "boxed Float body alternative disagrees with its source CAF references")
  unless (null (bodyAltResumes alt))
    (Left "boxed Float static-WHNF CAF must not claim a resume point")
  checkRequestTables req source
  edgeSlot <- staticSlot req (bfcStaticFloat source) "static"
  nilSlot <- staticSlot req (bfcNil source) "static"
  itosSlot <- staticSlot req (bfcItos source) "closure"
  let entryInfo = MethodInfo (fromInteger entryLabel) Thunk (labelName entryLabel)
        0 0 0 0 0 False
      code = [FLabel (labelName entryLabel)]
        ++ reserve "boxed_fp_entry_reserved" 0 2
        ++ [FLoadRef 1, FGetField fiber "r" "[Ljava/lang/Object;", FLdcInt 0]
        ++ staticRef owner edgeSlot ++ [FArrayStore]
        ++ [FLoadRef 1, FGetField fiber "r" "[Ljava/lang/Object;", FLdcInt 0, FArrayLoad
           , FCheckCast "ghcjvm.rts.Con$W1"
           , FGetField "ghcjvm.rts.Con$W1" "w0" "J", FStoreWord 2
           , FLoadWord 2, FLdcLong 4294967295, FLAnd, FStoreWord 2
           , FLoadRef 1]
        ++ staticRef owner nilSlot
        ++ [FInvokeVirtual fiber "pushR" "(Ljava/lang/Object;)V"
           , FLoadRef 1, FInvokeStatic "ghcjvm.rts.ApplyFrame" "ref" "()Lghcjvm/rts/Info;"
           , FInvokeVirtual fiber "pushInfo" "(Lghcjvm/rts/Info;)V"
           , FLoadRef 1]
        ++ staticRef owner itosSlot
        ++ [FLoadWord 2, FInvokeStatic "ghcjvm.rts.Apply" "applyWord"
             "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I", FIReturn]
      method = FinishedMethod ident owner (labelName entryLabel) descriptor
        (mrDocHash req) (mrSrcHash req) 4 [entryInfo] code
  pure [method]
  where
    checkRequestTables request source = do
      let fConstructor = canonicalId ConstructorEntity "F#" "GHC.Internal.Types"
          fTycon = canonicalId TyconEntity "Float" "GHC.Internal.Types"
          sourceCtorRows = [(tc, tag, arity, layout)
            | AstConstructor constructor tc tag arity layout <- astConstructors doc
            , toIdentity constructor == Just fConstructor]
          requestCtorRows = [(LM.ctorTag row, LM.ctorFieldReps row)
            | row <- mrConstructors request, LM.ctorId row == fConstructor]
          sourceDefRows = [rhs | AstBindGroup _ binds <- astItems doc
            , AstBind binder rhs <- binds
            , toBindingIdentity (binderIdent binder) == Just (bfcStaticFloat source)]
      case sourceCtorRows of
        [(tc, tag, 1, FieldReps [AstRep "float"])]
          | toIdentity tc == Just fTycon && tag == toInteger (bfcFloatConstructorTag source) -> pure ()
        _ -> Left "boxed Float constructor source declaration is ambiguous or incompatible"
      unless (requestCtorRows == [(bfcFloatConstructorTag source, ["float"])])
        (Left "boxed Float request constructor differs from source F# layout")
      case sourceDefRows of
        [AstConRhs "dont-care" con [AstLitArg literal] Nothing] -> do
          expected <- either (Left . ("boxed Float static payload: " ++)) Right
            (staticFpPayloadFor "float" literal)
          let defs = [row | row <- mrStaticDefs request, LM.staticDefId row == bfcStaticFloat source]
          unless (toIdentity con == Just fConstructor
              && defs == [LM.StaticDef (bfcStaticFloat source) fConstructor [expected]])
            (Left "boxed Float static request definition differs from source F# payload")
        _ -> Left "boxed Float source static definition is ambiguous or incompatible"
    staticSlot request ident expectedKind = case
      [(slot, LM.staticEntryKind row) | (slot, row) <- zip [0..] (mrStatics request)
        , LM.staticEntryId row == ident] of
      [(slot, kind)] | kind == expectedKind -> Right slot
      [(_, kind)] -> Left ("boxed Float static source kind disagrees for "
        ++ LM.identityKey ident ++ ": " ++ kind)
      [] -> Left ("boxed Float source lacks one " ++ expectedKind ++ " static: " ++ LM.identityKey ident)
      _ -> Left ("boxed Float source has duplicate static rows: " ++ LM.identityKey ident)
    slash '.' = '/'
    slash c = c
    labelName label = "b" ++ show label

fiber :: String
fiber = "ghcjvm.rts.Fiber"

reserve :: String -> Int -> Int -> [FinishedOp]
reserve continuation wordCount refCount =
  [FLoadRef 1, FLdcInt wordCount, FLdcInt refCount
  , FInvokeVirtual fiber "reserve" "(II)Z", FIfNe continuation
  , FLoadRef 1, FInvokeVirtual fiber "reserveFailed" "()I", FIReturn
  , FLabel continuation]

staticRef :: String -> Int -> [FinishedOp]
staticRef owner slot =
  [FLoadRef 0, FGetField owner "statics" "[Ljava/lang/Object;", FLdcInt slot, FArrayLoad]


-- | Discover source entries by their complete accepted shape. This is for
-- diagnostics and checks; no generated binder spelling selects a candidate.
findBoxedFpCases :: AstDoc -> [BoxedFpCaseSource]
findBoxedFpCases doc =
  [source | ident <- candidates, Right source <- [analyzeBoxedFpCase doc ident]]
  where
    candidates =
      [ident | AstBindGroup _ binds <- astItems doc, AstBind binder _ <- binds
        , Just ident <- [toBindingIdentity (binderIdent binder)]]

voidIdentity :: AstIdent
voidIdentity = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Prim")
  "v" "void#" Nothing Nothing

toIdentity :: AstIdent -> Maybe LM.Identity
toIdentity (AstIdent entity (Just unit) (Just modul) ns name parent ordinal)
  | not (null unit) && not (null modul) && not (null name)
  , maybe True (\n -> n >= 0 && n <= 2147483647) ordinal =
      Just (LM.Identity (entityName entity) unit modul name ns (fmap fromInteger ordinal) parent)
  where
    entityName BindingEntity = "binding"
    entityName ConstructorEntity = "constructor"
    entityName TyconEntity = "tycon"
toIdentity _ = Nothing

toBindingIdentity :: AstIdent -> Maybe LM.Identity
toBindingIdentity ident = case toIdentity ident of
  Just key | LM.identEntity key == "binding" -> Just key
  _ -> Nothing

canonical :: Entity -> String -> AstIdent -> Bool
canonical entity name ident =
  identEntity ident == entity
  && identUnit ident == Just "ghc-internal"
  && identModule ident == Just "GHC.Internal.Types"
  && identNamespace ident == (if entity == ConstructorEntity then "d" else "t")
  && identName ident == name
  && identParent ident == Nothing
  && identOrdinal ident == Nothing

canonicalId :: Entity -> String -> String -> LM.Identity
canonicalId entity name modul = LM.Identity (entityName entity) "ghc-internal" modul name
  (if entity == ConstructorEntity then "d" else if entity == TyconEntity then "t" else "v") Nothing Nothing
  where
    entityName BindingEntity = "binding"
    entityName ConstructorEntity = "constructor"
    entityName TyconEntity = "tycon"
