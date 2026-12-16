-- SPDX-License-Identifier: Apache-2.0
-- | Bounded admission gate for the unified JSTG/MSTG binary contract
-- (the @jstg-typecheck@ slice): canonical JSTG text on one side,
-- canonical @BMSTG@ 3.0 bytes on the other, decided through one
-- front door.
--
-- Toolchain: pinned GHC 9.14, @ghc --make -Wall@, @base@ plus
-- @bytestring@ and the committed sibling modules (imported
-- read-only; this slice owns no parser or codec fork).
--
-- Note [W180 unified JSTG/MSTG binary contract gate]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- This module is the single front door for the unified contract.
-- Text admission is owned by 'CanonicalValidate' (V1.1: source-text
-- cap, container preflight, canonical render; the caller supplies a
-- strict-UTF8-decoded 'String', mirroring 'FullValidation'): this
-- module adds no second text parser and no new text rule.
--
-- Binary admission is 'checkBinaryFrame': the frame must thaw under
-- the bounded decoder (magic and version check, canonical ULEB128,
-- nesting budget, truncation and trailing-byte refusal -- See Note
-- [W180 bounded BMSTG decode] in 'MstgCodec') AND re-freeze to the
-- exact input bytes. The byte-identity check refuses
-- non-canonical-but-decodable encodings (overlong lengths, padding)
-- that a bare thaw would admit, so admission means canonical form,
-- not merely decodable form.
--
-- 'BMSTG' carries no back-references, so a reference cycle cannot be
-- expressed; the nesting budget is the cycle/blow-up guard,
-- mirroring the depth bound on the JSON front door (see Note [W179
-- JSON decoder bounds] in 'Jstg.Json').
--
-- Rep/arity balance is checked here (w310): a datacon table entry
-- whose @arity@ disagrees with its @FieldReps@ length, a @con@ use
-- (expression, rhs, alloc, region-virtual, unboxed-return) whose
-- arg count disagrees with the table @rep_arity@, and negative
-- datacon/external/multi-alt arities are refused. This mirrors the
-- text-side seam walk (see Note [W189 seam composer arity walk] in
-- 'Composer'); a constructor absent from the table is skipped.
--
-- What admission does NOT cover: scope and the remaining table
-- semantics stay with the slice validators (the @V*@ rules);
-- resource admission (input byte budgets, scheduler limits) stays a
-- caller obligation -- the byte length is reported, never capped,
-- here.
module JstgTypecheck
  ( FrameReport (..)
  , checkBinaryFrame
  , checkCanonicalText
  ) where

import qualified Data.ByteString as BS
import CanonicalValidate (validateCanonical)
import MstgAst (MstgAlt (..), MstgAltType (..), MstgBind (..),
                MstgConLayout (..), MstgDataCon (..), MstgExpr (..),
                MstgExternal (..), MstgIdent (..), MstgItem (..),
                MstgModule (..), MstgRhs (..))
import MstgCodec (freezeBinary, thawBinary)
import Validate (Verdict (..))

-- | Summary of an admitted binary frame: the module identity, the
-- exact admitted byte length, and the top-level item count (a
-- shape hint for callers; semantic standing stays with the slice
-- validators).
data FrameReport = FrameReport
  { reportUnit :: String
  , reportName :: String
  , reportBytes :: Int
  , reportItems :: Int
  } deriving (Eq, Show)

-- | Text side of the contract: canonical admission exactly as
-- 'CanonicalValidate' decides it (see Note [W180 unified
-- JSTG/MSTG binary contract gate]).
checkCanonicalText :: String -> Verdict
checkCanonicalText = validateCanonical

-- | Binary side of the contract: the frame must thaw under the
-- bounded decoder and re-freeze to the identical bytes (see Note
-- [W180 unified JSTG/MSTG binary contract gate]). Corrupt,
-- truncated, over-deep and non-canonical frames are 'Left'.
checkBinaryFrame :: BS.ByteString -> Either String FrameReport
checkBinaryFrame bytes = do
  mm <- thawBinary bytes
  if freezeBinary mm /= bytes
    then Left "non-canonical .bmstg encoding"
    else case repArityRefusal mm of
      Just err -> Left err
      Nothing -> Right (FrameReport (mstgUnit mm) (mstgName mm) (BS.length bytes) (length (mstgItems mm)))

-- | First refusal in a list of checks, in list order.
firstRefusal :: [Maybe String] -> Maybe String
firstRefusal [] = Nothing
firstRefusal (Just err : _) = Just err
firstRefusal (Nothing : rest) = firstRefusal rest

type ConTable = [(MstgIdent, Integer)]

-- | Rep/arity balance of the thawed module (see module header).
repArityRefusal :: MstgModule -> Maybe String
repArityRefusal mm = firstRefusal
  (map dataconRefusal (mstgDataCons mm)
    ++ map externalRefusal (mstgExternals mm)
    ++ map (itemRefusal table) (mstgItems mm))
  where
    table = [(con, arity) | MstgDataCon con _ _ arity _ <- mstgDataCons mm]

dataconRefusal :: MstgDataCon -> Maybe String
dataconRefusal (MstgDataCon con _ _ arity layout) = case layout of
  FieldReps reps
    | toInteger (length reps) /= arity ->
        Just ("rep/arity mismatch: datacon " ++ miName con ++ " arity "
          ++ show arity ++ " but " ++ show (length reps) ++ " field reps")
    | otherwise -> Nothing
  UnboxedLayout _
    | arity < 0 ->
        Just ("rep/arity mismatch: datacon " ++ miName con ++ " negative arity " ++ show arity)
    | otherwise -> Nothing

externalRefusal :: MstgExternal -> Maybe String
externalRefusal (MstgExternal ident arity _ _ _ _)
  | arity < 0 = Just ("rep/arity mismatch: external " ++ miName ident ++ " negative arity " ++ show arity)
  | otherwise = Nothing

conUseRefusal :: ConTable -> MstgIdent -> Int -> String -> Maybe String
conUseRefusal table con argc what = case lookup con table of
  Just arity
    | toInteger argc /= arity ->
        Just ("rep/arity mismatch: " ++ what ++ " " ++ miName con ++ " has "
          ++ show argc ++ " args but table rep_arity is " ++ show arity)
  _ -> Nothing

altTypeRefusal :: MstgAltType -> Maybe String
altTypeRefusal (MMultiAlt arity)
  | arity < 0 = Just ("rep/arity mismatch: multi alt negative arity " ++ show arity)
  | otherwise = Nothing
altTypeRefusal _ = Nothing

exprRefusal :: ConTable -> MstgExpr -> Maybe String
exprRefusal table expr = case expr of
  MCon con args -> conUseRefusal table con (length args) "con"
  MUnboxedReturn con args -> conUseRefusal table con (length args) "unboxed-return con"
  MAllocCon _ con args -> conUseRefusal table con (length args) "alloc con"
  MRegionVirtualCon con args -> conUseRefusal table con (length args) "region-virtual con"
  MCase scrut _ altType alts -> firstRefusal
    [exprRefusal table scrut, altTypeRefusal altType,
     firstRefusal (map altRefusal alts)]
  MLet _ binds body -> firstRefusal
    (map bindRefusal binds ++ [exprRefusal table body])
  MLetNoEscape _ binds body -> firstRefusal
    (map bindRefusal binds ++ [exprRefusal table body])
  MTick _ body -> exprRefusal table body
  MSpeculativeEval _ fast fallback -> firstRefusal
    [exprRefusal table fast, exprRefusal table fallback]
  MChargeBytes _ body -> exprRefusal table body
  MSimdCountedLoop _ _ _ body -> exprRefusal table body
  MTmcLoop _ _ nilBody _ _ _ -> exprRefusal table nilBody
  _ -> Nothing
  where
    altRefusal (MstgAlt _ _ body) = exprRefusal table body
    bindRefusal (MstgBind _ rhs) = rhsRefusal table rhs

rhsRefusal :: ConTable -> MstgRhs -> Maybe String
rhsRefusal table rhs = case rhs of
  MClosure _ _ _ _ body _ _ -> exprRefusal table body
  MConRhs _ con args _ -> conUseRefusal table con (length args) "con rhs"
  MThunk body -> exprRefusal table body
  MSingleEntry body -> exprRefusal table body
  MSelector _ _ _ -> Nothing

itemRefusal :: ConTable -> MstgItem -> Maybe String
itemRefusal table (MBindGroup _ binds) =
  firstRefusal [rhsRefusal table rhs | MstgBind _ rhs <- binds]
itemRefusal _ (MStringItem _ _) = Nothing
