-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Pure, bounded plan-auto record admission and single-worker selection.
-- Caller prerequisites: strict UTF-8/canonical parsing, the record's 1MiB
-- preload cap, full original-document validation and established byte hashes.
-- JVal has no original-byte digest: hashes here are checked assertions, never
-- computed from a re-rendering. Only the parent performs I/O, sidecar writing,
-- replay, receipt checks and atomic publication. After RecompileOne a failure
-- MUST refuse; this module supplies no fallback operation or replay evidence.
module NativePlanAuto
  ( ExpectedBindings (..), TargetRecord, targetRows, targetClasses
  , RecordError (..), KeepReason (..), RefuseReason (..), AutoDecision (..)
  , decodeTargetRecord, decideAuto
  ) where

import Control.Monad (unless)
import Data.List (isInfixOf, isSuffixOf, nub)
import Jstg.Gate (Ident (..), readIdent)
import Jstg.Json (JVal (..))
import PlanAdmission (MethodSpec (..))
import PlanModel
import PlanRoute (LaneVerdict (..))

data ExpectedBindings = ExpectedBindings
  { expEntryDoc :: String, expDocSha :: String, expSrcSha :: String }
  deriving (Eq, Show)

data RecordError
  = MissingRecord | UnparseableRecord | VersionMismatch | StaleDocSha
  | DuplicateRows | GhostRow WorkerIdent
  deriving (Eq, Show)

data KeepReason
  = NoEligible | MultipleEligible [WorkerIdent] | OutOfBudget | OutsideNativeLimits
  deriving (Eq, Show)

data RefuseReason
  = RouterAmbiguous WorkerIdent | LaneRefused WorkerIdent | BadRecord RecordError
  deriving (Eq, Show)

data AutoDecision
  = KeepOrdinary KeepReason | RecompileOne WorkerIdent Plan | RefuseAuto RefuseReason
  deriving (Eq, Show)

-- Constructors stay private: callers cannot bypass strict record decoding.
data Row = Row Ident MethodSpec String deriving (Eq, Show)
data TargetRecord = TargetRecord ExpectedBindings Bool [Row] deriving (Eq, Show)

targetRows :: TargetRecord -> [(Ident, MethodSpec)]
targetRows (TargetRecord _ _ rows) = [(ident, method) | Row ident method _ <- rows]

-- | Exact recorded ZIP entry keys, for the parent to bind against the actual
-- successful ordinary archive. No owner-to-entry conversion or normalization.
targetClasses :: TargetRecord -> [(Ident, String)]
targetClasses (TargetRecord _ _ rows) = [(ident, entry) | Row ident _ entry <- rows]

type Fields = [(String, JVal)]

bad :: Either RecordError a
bad = Left UnparseableRecord

object :: JVal -> Either RecordError Fields
object (JObj fields)
  | length (nub (map fst fields)) == length fields = Right fields
object _ = bad

field :: String -> Fields -> Either RecordError JVal
field name fields = maybe bad Right (lookup name fields)

text :: String -> Fields -> Either RecordError String
text name fields = field name fields >>= string
  where string (JStr value) = Right value
        string _ = bad

exact :: [String] -> Fields -> Either RecordError ()
exact names fields = unless
  (length names == length fields && all (`elem` names) (map fst fields)) bad

asciiDigit :: Char -> Bool
asciiDigit c = c >= '0' && c <= '9'

canonicalNat :: String -> Bool
canonicalNat "0" = True
canonicalNat digits@(first : _) = first >= '1' && first <= '9'
  && length digits <= 10 && all asciiDigit digits
  && (length digits < 10 || digits <= "2147483647")
canonicalNat [] = False

hash :: String -> Bool
hash value = length value == 64 && all hex value
  where hex c = asciiDigit c || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

expectedValid :: ExpectedBindings -> Either RecordError ()
expectedValid expected = unless
  (not (null (expEntryDoc expected)) && hash (expDocSha expected) && hash (expSrcSha expected)) bad

-- Unlike Gate's deliberately shallow reader, require an exact global value
-- identity shape and a numeric canonical ordinal. Object key order is irrelevant.
fullIdent :: JVal -> Either RecordError Ident
fullIdent value = do
  fields <- object value
  let required = ["entity", "unit", "module", "name", "ns"]
  exact (if lookup "ord" fields == Nothing then required else "ord" : required) fields
  entity <- text "entity" fields
  ns <- text "ns" fields
  unit <- text "unit" fields
  modul <- text "module" fields
  name <- text "name" fields
  unless (entity == "binding" && ns == "v" && all (not . null) [unit,modul,name]) bad
  case lookup "ord" fields of
    Nothing -> Right ()
    Just (JNum ordinal) | canonicalNat ordinal -> Right ()
    _ -> bad
  either (const bad) Right (readIdent "plan-auto.worker" value)

workerOf :: Ident -> WorkerIdent
workerOf ident = WorkerIdent (get identUnit) (get identModule) (get identName) (get identNs)
  where get accessor = maybe "" id (accessor ident)

methodEqual :: MethodSpec -> MethodSpec -> Bool
methodEqual a b = msOwner a == msOwner b && msName a == msName b
  && msBankX a == msBankX b && msBankY a == msBankY b

-- Format checks only. The producer supplies the actual owner AND actual ZIP
-- entry independently; neither is reconstructed from unit/module spelling or
-- inferred from the other. Keep both strings byte-for-character unchanged.
internalName :: String -> Bool
internalName [] = False
internalName name@(first : _) = first /= '/' && not ("/" `isSuffixOf` name)
  && not ("//" `isInfixOf` name)
  && all (\c -> c /= '.' && c /= ';' && c /= '[' && c /= '\0') name

classEntry :: String -> Bool
classEntry name = ".class" `isSuffixOf` name && internalName (take (length name - 6) name)

decodeRow :: JVal -> Either RecordError Row
decodeRow value = do
  fields <- object value
  exact ["worker","owner","method","bank_x","bank_y","class"] fields
  ident <- field "worker" fields >>= fullIdent
  owner <- text "owner" fields
  name <- text "method" fields
  archiveEntry <- text "class" fields
  bankX <- field "bank_x" fields
  bankY <- field "bank_y" fields
  unless (internalName owner && classEntry archiveEntry) bad
  case name of
    'b' : digits | canonicalNat digits -> Right ()
    _ -> bad
  unless (bankX == JNum "0" && bankY == JNum "1") bad
  Right (Row ident (MethodSpec owner name 0 1) archiveEntry)

-- | Decode only the two closed v1 shapes. An oversized targets list is a
-- producer error, NOT permission to accept truncated evidence: only the explicit
-- bound marker preserves ordinary compilation. Source SHA is retained with the
-- caller expectations even though the producer record contains only the doc SHA.
decodeTargetRecord :: ExpectedBindings -> JVal -> Either RecordError TargetRecord
decodeTargetRecord expected value = do
  expectedValid expected
  fields <- object value
  version <- field "plan_targets_v" fields
  unless (version == JNum "1") (Left VersionMismatch)
  entry <- text "entry_doc" fields
  unless (entry == expEntryDoc expected) bad
  docSha <- text "doc_sha256" fields
  unless (docSha == expDocSha expected) (Left StaleDocSha)
  case lookup "outside_auto_budget" fields of
    Just (JBool True) -> do
      exact ["plan_targets_v","entry_doc","doc_sha256","outside_auto_budget"] fields
      Right (TargetRecord expected True [])
    Nothing -> do
      exact ["plan_targets_v","entry_doc","doc_sha256","targets"] fields
      values <- field "targets" fields
      rows <- case values of
        JArr vs | length vs <= 1024 -> mapM decodeRow vs
        _ -> bad
      let identities = [ident | Row ident _ _ <- rows]
          targets = [(msOwner method,msName method) | Row _ method _ <- rows]
      unless (length identities == length (nub identities)
          && length targets == length (nub targets)) (Left DuplicateRows)
      Right (TargetRecord expected False rows)
    _ -> bad

-- Read only the declaring header and top-level identities, never the body's
-- lowering or a shape summary. Full document validation is a caller prerequisite.
documentIds :: ExpectedBindings -> JVal -> Either RecordError [Ident]
documentIds expected value = do
  fields <- object value
  modul <- field "module" fields >>= object
  name <- text "name" modul
  unit <- text "unit" modul
  unless (name == expEntryDoc expected && not (null unit)) bad
  bindings <- field "bindings" fields
  entries <- case bindings of
    JArr values -> concat <$> mapM group values
    _ -> bad
  identities <- mapM binding entries
  unless (length identities == length (nub identities)) (Left DuplicateRows)
  Right identities
  where
    group item = do
      fields <- object item
      case (lookup "binder" fields,lookup "binds" fields,lookup "kind" fields) of
        (Just _,Nothing,_) -> Right [item]
        (Nothing,Just (JArr binds),_) -> Right binds
        (Nothing,Nothing,Just (JStr "string")) -> Right []
        _ -> bad
    binding bindingValue = do
      fields <- object bindingValue
      binder <- field "binder" fields >>= object
      field "id" binder >>= fullIdent

checkExpected :: ExpectedBindings -> ExpectedBindings -> Either RecordError ()
checkExpected expected recorded = do
  expectedValid expected
  unless (expDocSha expected == expDocSha recorded) (Left StaleDocSha)
  unless (expected == recorded) bad

-- | Decide only after exact record/doc/tuple reconciliation. Every record row
-- must have exactly one classified tuple; missing document rows remain outside
-- this declared scope. Only UniqueAdmitted VALID plans count as eligible.
decideAuto :: ExpectedBindings -> JVal -> TargetRecord -> [(Ident,MethodSpec,LaneVerdict)] -> AutoDecision
decideAuto expected doc (TargetRecord recorded budget rows) classified =
  case reconcile of
    Left reason -> RefuseAuto reason
    Right () | budget -> KeepOrdinary OutOfBudget
    Right () -> case admitted of
      [] -> KeepOrdinary (if any lowerRefused classified then OutsideNativeLimits else NoEligible)
      [(ident,plan)] -> RecompileOne (workerOf ident) plan
      many -> KeepOrdinary (MultipleEligible [workerOf ident | (ident,_) <- many])
  where
    asRecord = either (Left . BadRecord) Right
    reconcile = do
      asRecord (checkExpected expected recorded)
      identities <- asRecord (documentIds expected doc)
      mapM_ (checkRow identities) rows
      unless (length classified == length rows) (Left (BadRecord UnparseableRecord))
      let classifiedIds = [ident | (ident,_,_) <- classified]
      unless (length classifiedIds == length (nub classifiedIds)) (Left (BadRecord DuplicateRows))
      mapM_ checkTuple classified
    checkRow identities (Row ident _ _) = do
      unless (ident `elem` identities) (Left (BadRecord (GhostRow (workerOf ident))))
    checkTuple (ident,method,verdict) = do
      case [rowMethod | Row rowIdent rowMethod _ <- rows, rowIdent == ident] of
        [rowMethod] | methodEqual method rowMethod -> Right ()
        _ -> Left (BadRecord UnparseableRecord)
      case verdict of
        AmbiguousLanes -> Left (RouterAmbiguous (workerOf ident))
        UniqueAdmitted plan -> do
          unless (pWorker plan == workerOf ident
              && pMethod plan == MethodRef (msOwner method) (msName method)
              && pDocHash plan == expDocSha expected && pSrcHash plan == expSrcSha expected)
            (Left (LaneRefused (workerOf ident)))
          either (const (Left (LaneRefused (workerOf ident)))) Right (validatePlan plan)
        _ -> Right ()
    admitted = [(ident,plan) | (ident,_,UniqueAdmitted plan) <- classified]
    lowerRefused (_,_,LaneLowerRefused) = True
    lowerRefused _ = False
