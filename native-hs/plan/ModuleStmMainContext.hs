-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source-bound constructor table for the Main-document lowering.
--
-- The coordinator-derived 'ModuleRefTailLower.RefContext' carries
-- imports, statics and placement declarations but no constructor
-- table. The @run*1@ sat-let rebox tail and the @main1@ unit rebuild
-- both allocate through the module @cons@ window, whose numeric index
-- is a coordinator-assigned position: it must be resolved against the
-- request constructor table (@mrConstructors@) AFTER proving that
-- table agrees with the source document row-for-row. This module owns
-- exactly that agreement plus the index resolution. It mints no
-- method, invents no RTS API, and pins no fixture-local spelling:
-- every gate compares full identities, tags and field-representation
-- lists.
module ModuleStmMainContext
  ( MainContext
  , mkMainContext
  , mainContextConIndex
  ) where

import Control.Monad (unless)
import qualified Data.Map.Strict as Map
import qualified LinkMetadata as LM
import Jstg.Ast
  ( AstConstructor (..)
  , AstDoc (..)
  , AstIdent (..)
  , AstRep (..)
  , ConstructorLayout (..)
  , Entity (..)
  , astConstructors
  )

-- | A validated source-bound constructor table: the request rows
-- proved equal to the source document rows in order, identity, tag
-- and field layout. The print finale needs no constructor rows (it
-- allocates nothing through @cons@; its imports and statics resolve
-- through the coordinator-derived 'ModuleRefTailLower.RefContext',
-- see the round-3 seam proposal in 'ModuleStmMainLower'), so this
-- input proposal is unchanged by it.
-- Note [B3 Native Plan Stm Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Index resolution runs in O(log N): 'mkMainContext' builds one
-- strict 'Map' alongside the validated rows (keyed on 'show'
-- spellings: 'LM.Identity' is 'Eq'-only) and 'mainContextConIndex'
-- probes it with exact singleton-match semantics, so missing and
-- duplicated rows refuse exactly as before. Emission order and
-- refusal behavior are unchanged.
data MainContext = MainContext
  { mctxUnit :: String
  , mctxModule :: String
  , mctxRows :: [LM.Constructor]
  , mctxIndex :: Map.Map String [(Int, Int, [String])]
  } deriving (Eq, Show)

-- | Strict position index over constructor rows: each key holds every
-- (position, tag, field-representation) row in source order, so the
-- singleton-match probe below stays exact on all inputs.
conIndexOf :: [LM.Constructor] -> Map.Map String [(Int, Int, [String])]
conIndexOf rows = Map.fromListWith (++)
  [(show (LM.ctorId row), [(ix, LM.ctorTag row, LM.ctorFieldReps row)])
  | (ix, row) <- zip [0..] rows]

-- | Prove the request constructor rows agree with the source document
-- rows exactly (order, full identity, tag and field representations,
-- mirroring 'ModuleIntConstructorLetLower.lowerIntConstructorLet'):
-- the @cons[]@ index used by the generated class and Linker is the
-- position in this exact sequence. Anything else refuses loudly
-- instead of resolving an index against a disagreeing table.
mkMainContext :: AstDoc -> [LM.Constructor] -> Either String MainContext
mkMainContext doc table = do
  expected <- mapM sourceConstructorRow (astConstructors doc)
  unless (table == expected)
    (Left "stm-main constructor request rows disagree with all source constructors")
  Right (MainContext (astUnit doc) (astModule doc) table (conIndexOf table))
  where
    sourceConstructorRow (AstConstructor ident_ _ tag _ (FieldReps reps)) = do
      identity <- case toConIdentity ident_ of
        Just key -> Right key
        Nothing -> Left "stm-main source constructor identity is not fully qualified"
      unless (0 <= tag && tag <= 2147483647)
        (Left "stm-main source constructor tag exceeds the request constructor range")
      Right (LM.Constructor identity (fromInteger tag) (map repText reps))
    sourceConstructorRow (AstConstructor _ _ _ _ (UnboxedLayout shape)) =
      Left ("stm-main source constructor carries an unboxed layout: " ++ shape)
    repText (AstRep spelling) = spelling

-- | Resolve one constructor's @cons[]@ index by full identity,
-- demanding the request row carry exactly the expected field
-- representations (the allocation fragment is layout-pinned: a row
-- whose layout disagrees refuses instead of emitting against the
-- wrong shape).
mainContextConIndex :: MainContext -> AstIdent -> [String] -> Either String Int
mainContextConIndex ctx ident_ reps = do
  key <- case toConIdentity ident_ of
    Just found -> Right found
    Nothing -> Left "stm-main allocation constructor identity is not fully qualified"
  case Map.lookup (show key) (mctxIndex ctx) of
    Just [(index, tag, got)]
      | got == reps && 0 <= tag && tag <= 2147483647 -> Right index
      | otherwise ->
          Left "stm-main request constructor tag or field layout disagrees with source"
    Just [] -> Left "stm-main request constructor table lacks the source constructor identity"
    Nothing -> Left "stm-main request constructor table lacks the source constructor identity"
    _ -> Left "stm-main request constructor table duplicates the source constructor identity"

-- | A qualified constructor identity (mirrors the binding-identity
-- gate: fully qualified unit, module, non-empty name, in-range
-- optional ordinal).
toConIdentity :: AstIdent -> Maybe LM.Identity
toConIdentity (AstIdent ConstructorEntity (Just unit) (Just modul) "d" name parent ordinal)
  | not (null unit) && not (null modul) && not (null name)
  , maybe True (\n -> 0 <= n && n <= 2147483647) ordinal =
      Just (LM.Identity "constructor" unit modul name "d" (fmap fromInteger ordinal) parent)
toConIdentity _ = Nothing
