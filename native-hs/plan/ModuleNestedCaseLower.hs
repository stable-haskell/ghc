-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source-bound analysis for the bounded boxed-Int CAF case prefix.
--
-- This module derives facts only. It does not emit a method, turn the CAF
-- into a FUNCTION, infer an external entry from a name, or extend the
-- FinishedMethod wire vocabulary. Word-lane return-point metadata needs a
-- separately reviewed consumer contract before method emission.
module ModuleNestedCaseLower
  ( NestedCaseSite (..)
  , NestedCaseSpine (..)
  , analyzeNestedIntCaseSpine
  ) where

import Control.Monad (unless)
import qualified Data.Set as Set
import qualified LinkMetadata as LM
import FinishedMethod (InfoKind (Thunk))
import Jstg.Ast
  ( AstAlt (AstAlt)
  , AstAltCon (DataAlt)
  , AstArg (AstVar)
  , AstBind (AstBind)
  , AstBinder (..)
  , AstDoc (..)
  , AstExpr (..)
  , AstExternal (AstExternal)
  , AstIdent (..)
  , AstItem (AstBindGroup)
  , AstRep (AstRep)
  , AstRhs (AstClosure)
  , AstTycon (AstTycon)
  , AstConstructor (AstConstructor)
  , AstAltType (AlgAlt)
  , ConstructorLayout (FieldReps)
  , Entity (BindingEntity, ConstructorEntity, TyconEntity)
  )

-- Note [B3 Plan Fp Mod Perf]: see 'ModuleGlobalRefs' for the full
-- note. Live-variable dedup and the prior-words save probe ride a
-- keyed order-preserving dedup plus a prebuilt key set (@O(N log N)@,
-- byte-identical output). 'AstIdent' carries no 'Ord' instance, so
-- all keys ride the exact identity tuple.

-- | Total 'AstIdent' key: every compared field, so key equality
-- coincides with 'AstIdent' equality
-- (See Note [B3 Plan Fp Mod Perf]).
type AstIdentKey = (Int, Maybe String, Maybe String, String, String, Maybe String, Maybe Integer)

-- | Exact identity key for one source identity
-- (See Note [B3 Plan Fp Mod Perf]).
astIdentKey :: AstIdent -> AstIdentKey
astIdentKey i =
  ( entityCode (identEntity i), identUnit i, identModule i
  , identNamespace i, identName i, identParent i, identOrdinal i
  )
  where
    entityCode BindingEntity = 0
    entityCode ConstructorEntity = 1
    entityCode TyconEntity = 2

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

-- | Order-preserving dedup over source identities: @O(N log N)@,
-- exact 'nub' output (See Note [B3 Plan Fp Mod Perf]).
ordNubIdent :: [AstIdent] -> [AstIdent]
ordNubIdent = ordNubOn astIdentKey

-- | One source-proven case suspension. Indices are relative preorder
-- ordinals; the module-global allocator supplies actual labels later.
-- The boxed scrutinee returns one REF. Matching I# extracts one raw INT
-- word. Saved word binders are prior I# fields used after this case
-- resumes, in lexical order.
data NestedCaseSite = NestedCaseSite
  { ncsOrdinal :: Int
  , ncsCallee :: LM.Identity
  , ncsCaseBinder :: AstIdent
  , ncsWordBinder :: AstIdent
  , ncsConstructorTag :: Integer
  , ncsIncomingW :: Int
  , ncsIncomingR :: Int
  , ncsSavedWords :: [AstIdent]
  } deriving (Eq, Show)

-- | Source facts for the first two boxed-Int case points of one CAF.
data NestedCaseSpine = NestedCaseSpine
  { ncsEntry :: LM.Identity
  , ncsEntryKind :: InfoKind
  , ncsEntryArity :: Int
  , ncsSites :: [NestedCaseSite]
  } deriving (Eq, Show)

-- | Analyze exactly the T7689 continuation prefix:
--
--   updatable CAF -> case maxBound $fBoundedInt of I# x ->
--                    case minBound $fBoundedInt of I# y -> ...
--
-- The remaining branch is opaque to this first fact pass; liveness is
-- still collected through it, including nested lets and cases. No code
-- or table entries are produced.
analyzeNestedIntCaseSpine :: AstDoc -> LM.Identity -> Either String NestedCaseSpine
analyzeNestedIntCaseSpine doc wanted = do
  unless (LM.identEntity wanted == "binding"
      && LM.identUnit wanted == astUnit doc
      && LM.identModule wanted == astModule doc
      && LM.identNs wanted == "v")
    (Left "nested Int case entry identity is outside the source module")
  (entryBinder, rhs) <- case
    [(binder, rhs) | AstBindGroup _ binds <- astItems doc, AstBind binder rhs <- binds
      , toBindingIdentity (binderIdent binder) == Just wanted] of
    [one] -> Right one
    [] -> Left "nested Int case entry is missing from the source document"
    _ -> Left "nested Int case entry is not unique in the source document"
  unless (binderReps entryBinder == [AstRep "lifted"])
    (Left "nested Int case entry is not a closed lifted CAF")
  case rhs of
    AstClosure update ccs free args body reps dead -> do
      unless (update == "updatable" && ccs == "caf" && null free && null args
          && reps == Just [AstRep "lifted"] && dead /= Just True)
        (Left "nested Int case entry is not a closed lifted CAF")
      sites <- walk 0 [] body
      unless (length sites == 2) (Left "nested Int case prefix must contain exactly two cases")
      pure (NestedCaseSpine wanted Thunk 0 sites)
    _ -> Left "nested Int case entry is not a closed lifted CAF"
  where
    intTycon = canonical TyconEntity "Int" "GHC.Internal.Types"
    intConstructor = canonical ConstructorEntity "I#" "GHC.Internal.Types"
    dict = global "GHC.Internal.Enum" "$fBoundedInt"

    walk ordinal priorWords expr = do
      (callee, caseBinder, wordBinder, tag, tailExpr) <- case expr of
        AstCase (AstApp fun [AstVar dictArg]) binder (AlgAlt tycon)
          [AstAlt (DataAlt con) [field] rest] -> do
            unless (tycon == intTycon && binderReps binder == [AstRep "lifted"])
              (Left "nested Int case does not return a boxed Int reference")
            unless (dictArg == dict)
              (Left "nested Int case does not use the source Bounded Int dictionary")
            funKey <- maybe (Left "nested Int case callee lacks a full global identity") Right
              (toBindingIdentity fun)
            let expectedCallee = case ordinal of
                  0 -> LM.Identity "binding" "ghc-internal" "GHC.Internal.Enum"
                    "maxBound" "v" Nothing Nothing
                  1 -> LM.Identity "binding" "ghc-internal" "GHC.Internal.Enum"
                    "minBound" "v" Nothing Nothing
                  _ -> LM.Identity "" "" "" "" "" Nothing Nothing
            unless (funKey == expectedCallee)
              (Left "nested Int case callee is outside the maxBound/minBound source prefix")
            validateCall funKey
            validateDictionary
            unless (binderReps field == [AstRep "int"]
                && validLocal (binderIdent field))
              (Left "nested I# pattern does not bind one local INT word")
            unless (validLocal (binderIdent binder))
              (Left "nested Int case binder is not a source local")
            tag <- validateIntConstructor con
            pure (funKey, binderIdent binder, binderIdent field, tag, rest)
        AstCase{} -> Left "nested Int case shape is not exactly one I# alternative"
        _ -> Left "nested Int case prefix is not a case expression"
      let liveVars = ordNubIdent (expressionVariables tailExpr)
          liveSet = Set.fromList (map astIdentKey liveVars)
          saved = [ident | ident <- priorWords, Set.member (astIdentKey ident) liveSet]
          site = NestedCaseSite ordinal callee caseBinder wordBinder tag 0 1 saved
      if ordinal == 0
        then do
          rest <- walk 1 (priorWords ++ [wordBinder]) tailExpr
          pure (site : rest)
        else pure [site]

    validateCall key = case
      [(arity, details, reps, dead) | AstExternal ident arity _ details reps dead <- astExternals doc
       , toBindingIdentity ident == Just key] of
      [(1, "class-op", Just [AstRep "lifted"], dead)] | dead /= Just True -> Right ()
      [] -> Left "nested Int case callee has no source external declaration"
      _ -> Left "nested Int case callee source declaration is ambiguous or incompatible"

    validateDictionary = case
      [(arity, reps, dead) | AstExternal ident arity _ _ reps dead <- astExternals doc
       , ident == dict] of
      [(0, Just [AstRep "lifted"], dead)] | dead /= Just True -> Right ()
      [] -> Left "nested Int case dictionary lacks a unique source declaration"
      _ -> Left "nested Int case dictionary source declaration is ambiguous or incompatible"

    validateIntConstructor con = do
      unless (con == intConstructor)
        (Left "nested Int case alternative is not the source I# constructor")
      tag <- case
        [(tycon, value, arity, layout)
        | AstConstructor ident tycon value arity layout <- astConstructors doc, ident == con] of
        [(tycon, one, 1, FieldReps [AstRep "int"])]
          | tycon == intTycon && one >= 0 && one <= 2147483647 -> Right one
        [] -> Left "nested I# case lacks a source-proven single INT field layout"
        _ -> Left "nested I# constructor layout is missing, duplicate, or incompatible"
      let declarations = [(tags, lookup con tags) | AstTycon ident tags <- astTycons doc
                                                    , ident == intTycon]
      unless (declarations == [([(con, tag)], Just tag)])
        (Left "nested I# tag disagrees with the unique source Int tycon")
      pure tag

    global modul name = AstIdent BindingEntity (Just "ghc-internal") (Just modul)
      "v" name Nothing Nothing

    validLocal (AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ordinal)) =
      not (null name) && ordinal >= 0 && ordinal <= 2147483647
    validLocal _ = False

    canonical entity name modul = AstIdent entity (Just "ghc-internal") (Just modul)
      (if entity == ConstructorEntity then "d" else "t") name Nothing Nothing

    toBindingIdentity (AstIdent BindingEntity (Just unit) (Just modul) "v" name parent ordinal)
      | not (null unit) && not (null modul) && not (null name)
      , maybe True (\n -> n >= 0 && n <= 2147483647) ordinal =
          Just (LM.Identity "binding" unit modul name "v" (fmap fromInteger ordinal) parent)
    toBindingIdentity _ = Nothing

    expressionVariables expr = case expr of
      AstApp fun args -> fun : [ident | AstVar ident <- args]
      AstLit _ -> []
      AstCon _ args _ -> [ident | AstVar ident <- args]
      AstOp _ args _ target -> [ident | AstVar ident <- args] ++ maybe [] (:[]) target
      AstCase scrut _ _ alts -> expressionVariables scrut
        ++ concat [expressionVariables body | AstAlt _ _ body <- alts]
      AstLet _ binds body -> concatMap bindVariables binds ++ expressionVariables body
      AstLetNoEscape _ binds body -> concatMap bindVariables binds ++ expressionVariables body
      AstTick _ body -> expressionVariables body
    bindVariables (AstBind _ rhs) = case rhs of
      AstClosure _ _ free _ body _ _ -> free ++ expressionVariables body
      _ -> []
