-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source-bound lowering for the pinned Double64 min-subnormal case spine.
--
-- The static D# value is source-proven WHNF. Its raw 64-bit payload is
-- passed unchanged to integerFromWord64#; the returned Integer is kept in
-- Fiber.r across one explicit return point and passed to the source formatter.
module ModuleBoxedDoubleCaseLower
  ( BoxedDoubleCaseSource (..)
  , analyzeBoxedDoubleCase
  , boxedDoubleCaseShape
  , findBoxedDoubleCases
  , lowerBoxedDoubleCaseMethods
  ) where

import Control.Monad (unless)
import qualified Data.Set as Set
import qualified LinkMetadata as LM
import FinishedMethod
import Jstg.Ast
import ModuleApplyTailLower (staticWordLiteral)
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

-- | Source facts for one closed updatable CAF whose only dynamic suspension
-- is integerFromWord64#. Binder spellings are retained as evidence, never
-- used to find the entry or select a representation.
data BoxedDoubleCaseSource = BoxedDoubleCaseSource
  { bdcEntry :: LM.Identity
  , bdcStaticDouble :: LM.Identity
  , bdcDoubleCaseBinder :: AstIdent
  , bdcDoubleFieldBinder :: AstIdent
  , bdcDoubleBits :: String
  , bdcConstructorTag :: Int
  , bdcWord64Binder :: AstIdent
  , bdcIntegerBinder :: AstIdent
  , bdcFromWord64 :: LM.Identity
  , bdcShowsPrec :: LM.Identity
  , bdcNil :: LM.Identity
  } deriving (Eq, Show)

analyzeBoxedDoubleCase :: AstDoc -> LM.Identity -> Either String BoxedDoubleCaseSource
analyzeBoxedDoubleCase doc wanted = do
  unless (LM.identEntity wanted == "binding"
      && LM.identUnit wanted == astUnit doc
      && LM.identModule wanted == astModule doc
      && LM.identNs wanted == "v")
    (Left "boxed Double case entry identity is outside the source module")
  (entryBinder, rhs) <- case
    [(binder, rhs) | AstBindGroup _ binds <- astItems doc, AstBind binder rhs <- binds
      , toBindingIdentity (binderIdent binder) == Just wanted] of
    [one] -> Right one
    [] -> Left "boxed Double case entry is missing from the source document"
    _ -> Left "boxed Double case entry is not unique in the source document"
  unless (binderReps entryBinder == [lifted] && binderExported entryBinder == Just True)
    (Left "boxed Double case entry is not an exported lifted CAF")
  body <- case rhs of
    AstClosure "updatable" "caf" [] [] expression (Just [rep]) dead
      | rep == lifted && dead /= Just True -> Right expression
    _ -> Left "boxed Double case entry is not a closed updatable CAF"
  (caseBinder, doubleField, doubleGlobal, wordBinder, integerBinder, fromWord64, formatter, nil)
    <- exactSpine body
  bits <- checkStaticDouble doc doubleGlobal
  tag <- checkDoubleConstructor doc
  checkExternals doc fromWord64 formatter nil
  pure (BoxedDoubleCaseSource wanted doubleGlobal caseBinder doubleField bits tag
    wordBinder integerBinder fromWord64 formatter nil)
  where
    lifted = AstRep "lifted"
    doubleRep = AstRep "double"
    word64Rep = AstRep "word64"

    exactSpine expr = case expr of
      AstCase (AstApp edge []) caseBinder (AlgAlt doubleTycon)
        [AstAlt (DataAlt doubleConstructor) [doubleField]
          (AstCase (AstOp (PrimOp "castDoubleToWord64#") [AstVar castArg] [word64Result] Nothing)
            wordBinder (PrimAlt word64Alt)
            [AstAlt DefaultAlt []
              (AstCase (AstApp fromWord64Arg [AstVar wordArg]) integerBinder (AlgAlt integerTycon)
                [AstAlt DefaultAlt []
                  (AstApp showsPrecArg
                    [AstLitArg (NumberLiteral "int" "0"), AstVar integerArg, AstVar nilArg])])])]
        | canonical TyconEntity "Double" "GHC.Internal.Types" doubleTycon
        , canonical ConstructorEntity "D#" "GHC.Internal.Types" doubleConstructor
        , canonical TyconEntity "Integer" "GHC.Internal.Bignum.Integer" integerTycon
        , binderReps caseBinder == [lifted] && validLocal (binderIdent caseBinder)
        , binderReps doubleField == [doubleRep] && validLocal (binderIdent doubleField)
        , castArg == binderIdent doubleField
        , word64Result == word64Rep && binderReps wordBinder == [word64Rep]
        , word64Alt == word64Rep && validLocal (binderIdent wordBinder)
        , wordArg == binderIdent wordBinder
        , binderReps integerBinder == [lifted] && validLocal (binderIdent integerBinder)
        , integerArg == binderIdent integerBinder
        , Just edgeKey <- toBindingIdentity edge
        , Just fromWord64Key <- toBindingIdentity fromWord64Arg
        , Just showsPrecKey <- toBindingIdentity showsPrecArg
        , Just nilKey <- toBindingIdentity nilArg ->
            Right (binderIdent caseBinder, binderIdent doubleField, edgeKey, binderIdent wordBinder,
              binderIdent integerBinder, fromWord64Key, showsPrecKey, nilKey)
      _ -> Left "boxed Double body is outside the exact D#/word64/Integer/show spine"

    checkStaticDouble sourceDoc edge = do
      rows <- case
        [(binder, rhs) | AstBindGroup _ binds <- astItems sourceDoc, AstBind binder rhs <- binds
          , toBindingIdentity (binderIdent binder) == Just edge] of
        [(binder, rhs)] -> Right [(binder, rhs)]
        [] -> Left "boxed Double case scrutinee has no source static binding"
        _ -> Left "boxed Double case scrutinee source binding is ambiguous"
      case rows of
        [(binder, AstConRhs "dont-care" constructor [AstLitArg (DoubleBits bits)] Nothing)] -> do
          unless (binderReps binder == [lifted] && binderExported binder == Just True)
            (Left "boxed Double case scrutinee is not an exported lifted static")
          unless (toIdentity constructor == Just (canonicalId ConstructorEntity "D#" "GHC.Internal.Types"))
            (Left "boxed Double case scrutinee is not the source D# static constructor")
          _ <- either (Left . ("boxed Double static payload: " ++)) Right
            (staticFpPayloadFor "double" (DoubleBits bits))
          pure bits
        _ -> Left "boxed Double case scrutinee is not one source D# DoubleBits static"

    checkDoubleConstructor sourceDoc = do
      let constructor = canonicalId ConstructorEntity "D#" "GHC.Internal.Types"
          tycon = canonicalId TyconEntity "Double" "GHC.Internal.Types"
          rows = [(tc, tag, arity, layout)
            | AstConstructor ident tc tag arity layout <- astConstructors sourceDoc
            , toIdentity ident == Just constructor]
      case rows of
        [(tc, tag, 1, FieldReps [AstRep "double"])]
          | toIdentity tc == Just tycon && tag >= 0 && tag <= 2147483647 -> do
              let expectedCon = AstIdent ConstructorEntity (Just "ghc-internal")
                    (Just "GHC.Internal.Types") "d" "D#" Nothing Nothing
                  tyconRows = [tags | AstTycon ident tags <- astTycons sourceDoc, toIdentity ident == Just tycon]
              unless (tyconRows == [[(expectedCon, tag)]])
                (Left "boxed Double D# tag disagrees with the unique source Double tycon")
              pure (fromInteger tag)
        [] -> Left "boxed Double source lacks a D# single-Double field layout"
        _ -> Left "boxed Double D# source declaration is duplicate or incompatible"

    checkExternals sourceDoc fromWord64 formatter nil = do
      let fromWord64Id = canonicalId BindingEntity "integerFromWord64#" "GHC.Internal.Bignum.Integer"
          showsPrecId = canonicalId BindingEntity "$w$cshowsPrec2" "GHC.Internal.Show"
          nilId = canonicalId BindingEntity "[]" "GHC.Internal.Types"
          rows target = [(arity, lifecycle, details, reps, dead)
            | AstExternal ident arity lifecycle details reps dead <- astExternals sourceDoc
            , toBindingIdentity ident == Just target]
      unless (fromWord64 == fromWord64Id
          && rows fromWord64Id == [(1, "function", "other", Just [lifted], Nothing)])
        (Left "boxed Double tail lacks the unique source integerFromWord64# declaration")
      unless (formatter == showsPrecId
          && rows showsPrecId == [(3, "function", "other", Just [lifted], Nothing)])
        (Left "boxed Double tail lacks the unique source $w$cshowsPrec2 declaration")
      unless (nil == nilId
          && rows nilId == [(0, "constructor", "con-worker", Just [lifted], Nothing)])
        (Left "boxed Double tail lacks the unique source [] constructor value")

    validLocal (AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ordinal)) =
      not (null name) && ordinal >= 0 && ordinal <= 2147483647
    validLocal _ = False

boxedDoubleCaseShape :: AstDoc -> LM.Identity -> Bool
boxedDoubleCaseShape doc ident = case analyzeBoxedDoubleCase doc ident of
  Right _ -> True
  Left _ -> False

findBoxedDoubleCases :: AstDoc -> [BoxedDoubleCaseSource]
findBoxedDoubleCases doc =
  [source | ident <- candidates, Right source <- [analyzeBoxedDoubleCase doc ident]]
  where
    candidates =
      [ident | AstBindGroup _ binds <- astItems doc, AstBind binder _ <- binds
        , Just ident <- [toBindingIdentity (binderIdent binder)]]

-- | Lower the static D# and cast spine inline, suspend only for the
-- source-proven integerFromWord64# call, then resume with the returned
-- Integer rooted in Fiber.r before applying the source formatter.
lowerBoxedDoubleCaseMethods
  :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String [FinishedMethod]
lowerBoxedDoubleCaseMethods doc req alt = do
  ident <- case alt of
    RefCaseBodyAlt{} -> Right (rbaIdent alt)
    _ -> Left "boxed Double lowering requires one source CAF return point"
  source <- analyzeBoxedDoubleCase doc ident
  let entryLabel = rbaLabel alt
      resumeLabel = entryLabel + 1
      owner = "hs/" ++ astUnit doc ++ "/" ++ map slash (astModule doc)
      descriptor = "(Lghcjvm/rts/Fiber;)I"
      sourceRefs = ordNubOn LM.identityKey [bdcStaticDouble source, bdcFromWord64 source, bdcShowsPrec source, bdcNil source]
  unless (mrUnit req == astUnit doc && mrModule req == astModule doc)
    (Left "boxed Double request identity differs from the source document")
  unless (entryLabel >= 0 && entryLabel < 2147483647
      && rbaInfoIndex alt == fromInteger entryLabel
      && map (\resume -> (crLabel resume, crIncomingR resume, crSavedR resume, crSavedW resume))
          (bodyAltResumes alt) == [(resumeLabel, 1, 0, 0)])
    (Left "boxed Double placement must contain one incoming-REF resume")
  binding <- case [row | row <- mrBindings req, mbId row == ident] of
    [row] -> Right row
    [] -> Left "boxed Double CAF binding is missing from the request"
    _ -> Left "boxed Double CAF binding is ambiguous in the request"
  unless (mbKind binding == LM.KindCaf && mbLabel binding == Just entryLabel
      && mbArity binding == Nothing && mbArgReps binding == Nothing
      && mbResultReps binding == Nothing && mbBody binding == Nothing
      && mbInfo binding == Just (BodyInfo ("b" ++ show entryLabel ++ ".info") [] [] (Just ident))
      && mbRefs binding == sourceRefs)
    (Left "boxed Double request CAF row disagrees with its source closure")
  unless (rbaKind alt == Thunk && rbaArity alt == 0 && rbaArgSpells alt == []
      && rbaResultReps alt == ["lifted"] && null (rbaCaptures alt)
      && rbaRefs alt == sourceRefs)
    (Left "boxed Double body alternative disagrees with its source CAF references")
  checkRequestTables req source
  edgeSlot <- staticSlot req (bdcStaticDouble source) "static"
  fromWord64Slot <- staticSlot req (bdcFromWord64 source) "closure"
  showsPrecSlot <- staticSlot req (bdcShowsPrec source) "closure"
  nilSlot <- staticSlot req (bdcNil source) "static"
  literalZero <- either (Left . ("boxed Double formatter literal: " ++)) Right
    (staticWordLiteral (NumberLiteral "int" "0"))
  let entryInfo = MethodInfo (fromInteger entryLabel) Thunk (labelName entryLabel)
        0 0 0 0 0 False
      resumeInfo = MethodInfo (fromInteger resumeLabel) ReturnPoint (labelName resumeLabel)
        1 0 1 0 0 False
      entryCode = [FLabel (labelName entryLabel)]
        ++ reserve "boxed_double_entry_reserved" 0 1
        ++ storeRef0 (staticRef owner edgeSlot)
        ++ [FLoadRef 1, FGetField fiber "r" "[Ljava/lang/Object;", FLdcInt 0, FArrayLoad
           , FCheckCast "ghcjvm.rts.Con$W1"
           , FGetField "ghcjvm.rts.Con$W1" "w0" "J", FStoreWord 2
           , FLoadRef 1, FLoadRef 0, FGetField owner "infos" "[Lghcjvm/rts/Info;"
           , FLdcInt (fromInteger resumeLabel), FArrayLoad
           , FInvokeVirtual fiber "pushInfo" "(Lghcjvm/rts/Info;)V"
           , FLoadRef 1]
        ++ staticRef owner fromWord64Slot
        ++ [FLoadWord 2, FInvokeStatic "ghcjvm.rts.Apply" "applyWord"
             "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I", FIReturn]
      resumeCode = [FLabel (labelName resumeLabel)]
        ++ reserveCurrent "boxed_double_resume_reserved" 0 4
        ++ [FLoadRef 1, FInvokeVirtual fiber "popR" "()Ljava/lang/Object;", FPop
           , FLoadRef 1]
        ++ staticRef owner nilSlot
        ++ [FInvokeVirtual fiber "pushR" "(Ljava/lang/Object;)V"
           , FLoadRef 1, FInvokeStatic "ghcjvm.rts.ApplyFrame" "ref" "()Lghcjvm/rts/Info;"
           , FInvokeVirtual fiber "pushInfo" "(Lghcjvm/rts/Info;)V"
           , FLoadRef 1, FLoadRef 1, FGetField fiber "r" "[Ljava/lang/Object;", FLdcInt 0, FArrayLoad
           , FInvokeVirtual fiber "pushR" "(Ljava/lang/Object;)V"
           , FLoadRef 1, FInvokeStatic "ghcjvm.rts.ApplyFrame" "ref" "()Lghcjvm/rts/Info;"
           , FInvokeVirtual fiber "pushInfo" "(Lghcjvm/rts/Info;)V"
           , FLoadRef 1]
        ++ staticRef owner showsPrecSlot
        ++ [FLdcLong literalZero, FInvokeStatic "ghcjvm.rts.Apply" "applyWord"
             "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I", FIReturn]
      entryMethod = FinishedMethod ident owner (labelName entryLabel) descriptor
        (mrDocHash req) (mrSrcHash req) 4 [entryInfo] entryCode
      resumeMethod = FinishedMethod ident owner (labelName resumeLabel) descriptor
        (mrDocHash req) (mrSrcHash req) 2 [resumeInfo] resumeCode
  pure [entryMethod, resumeMethod]
  where
    checkRequestTables request source = do
      let constructor = canonicalId ConstructorEntity "D#" "GHC.Internal.Types"
          doubleTycon = canonicalId TyconEntity "Double" "GHC.Internal.Types"
          ctorRows = [(LM.ctorTag row, LM.ctorFieldReps row)
            | row <- mrConstructors request, LM.ctorId row == constructor]
          sourceCtorRows = [(tc, tag, arity, layout)
            | AstConstructor con tc tag arity layout <- astConstructors doc
            , toIdentity con == Just constructor]
          sourceDefs = [rhs | AstBindGroup _ binds <- astItems doc
            , AstBind binder rhs <- binds
            , toBindingIdentity (binderIdent binder) == Just (bdcStaticDouble source)]
      case sourceCtorRows of
        [(tc, tag, 1, FieldReps [AstRep "double"])]
          | toIdentity tc == Just doubleTycon && tag == toInteger (bdcConstructorTag source) -> pure ()
        _ -> Left "boxed Double D# source declaration is duplicate or incompatible"
      unless (ctorRows == [(bdcConstructorTag source, ["double"])])
        (Left "boxed Double request constructor differs from source D# layout")
      case sourceDefs of
        [AstConRhs "dont-care" con [AstLitArg literal] Nothing] -> do
          expected <- either (Left . ("boxed Double static payload: " ++)) Right
            (staticFpPayloadFor "double" literal)
          let defs = [row | row <- mrStaticDefs request, LM.staticDefId row == bdcStaticDouble source]
          unless (toIdentity con == Just constructor
              && defs == [LM.StaticDef (bdcStaticDouble source) constructor [expected]])
            (Left "boxed Double static request definition differs from source D# payload")
        _ -> Left "boxed Double source static definition is ambiguous or incompatible"
      -- Generic Apply reads the proven closure handles. These expressions
      -- create no callable Info imports; unrelated imports are checked by
      -- whole-module validation and must not be fabricated here.

    staticSlot request ident expectedKind = case
      [(slot, LM.staticEntryKind row) | (slot, row) <- zip [0..] (mrStatics request)
        , LM.staticEntryId row == ident] of
      [(slot, kind)] | kind == expectedKind -> Right slot
      [(_, kind)] -> Left ("boxed Double static source kind disagrees for "
        ++ LM.identityKey ident ++ ": " ++ kind)
      [] -> Left ("boxed Double source lacks one " ++ expectedKind ++ " static: " ++ LM.identityKey ident)
      _ -> Left ("boxed Double source has duplicate static rows: " ++ LM.identityKey ident)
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

reserveCurrent :: String -> Int -> Int -> [FinishedOp]
reserveCurrent continuation wordCount refCount =
  [FLoadRef 1, FLdcInt wordCount, FLdcInt refCount
  , FInvokeVirtual fiber "reserveCurrentSegment" "(II)Z", FIfNe continuation
  , FLoadRef 1, FInvokeVirtual fiber "reserveFailed" "()I", FIReturn
  , FLabel continuation]

staticRef :: String -> Int -> [FinishedOp]
staticRef owner slot =
  [FLoadRef 0, FGetField owner "statics" "[Ljava/lang/Object;", FLdcInt slot, FArrayLoad]

-- aastore consumes array, index, then value; keep the producer after the
-- destination prefix so the payload is at the top of the JVM operand stack.
storeRef0 :: [FinishedOp] -> [FinishedOp]
storeRef0 value = [FLoadRef 1, FGetField fiber "r" "[Ljava/lang/Object;", FLdcInt 0] ++ value ++ [FArrayStore]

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

canonical :: Entity -> String -> String -> AstIdent -> Bool
canonical entity name modul ident =
  identEntity ident == entity
  && identUnit ident == Just "ghc-internal"
  && identModule ident == Just modul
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
