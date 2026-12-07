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
  , decodeTargetRecord, decideAuto, decideAutoDoc
  , dupKeysSet, hasNoDupsOnSet, recordedClassMap, projectionCountMap
  , projectionKey, projectionKeyOf
  , lookupTargetBinding
  , PairAutoDecision (..), decideAutoPairDoc
  , FrameDecision (..), decideFrameDoc, attemptFrameSidecar
  ) where

import Control.Monad (unless)
import Data.List (isInfixOf, isSuffixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import IntNonTailCallFrame (NonTailCallPlan (..), decodeNonTailCallPlan)
import IntNonTailCallFrameFamily (projectIntNonTailCallFrameSidecar)
import qualified Jstg.Ast as Ast
import Jstg.Gate (Ident (..), readIdent)
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanCollection (PlanPair, makePlanPair)
import PlanModel
import PlanRoute (LaneVerdict (..))

-- Note [B3 Auto Single-Pass Reconciliation]
-- Record decoding and document reconciliation used to re-scan
-- identities with 'nub', rebuild target key lists per row, and
-- re-walk the whole typed document per candidate row: @O(N^2)@ on
-- large target records. 'dupKeysSet', 'hasNoDupsOnSet',
-- 'recordedClassMap' and 'projectionCountMap' funnel every check
-- through one 'Set'\/'Map' construction, and 'nestedDocNames' \/
-- 'nestedAstNames' dedup in a single pass, so reconciliation is
-- @O(N log N)@ with identical GhostRow\/DuplicateRows verdicts
-- (See Note [B3 Native Plan Core Perf] in PlanModel).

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

-- | Opt-in collection decision. ExistingAuto retains the old decision exactly.
data PairAutoDecision = ExistingAuto AutoDecision | RecompilePair PlanPair
  deriving (Eq, Show)

-- Constructors stay private: callers cannot bypass strict record decoding.
-- Gate.Ident is deliberately the six-field native value projection. Keep
-- parent separately in this private key BEFORE any equality/duplicate/coverage
-- check; field identities with the same spelling and different parents differ.
data BindingIdentity = BindingIdentity Ident (Maybe String) deriving (Eq, Show)
data RecordSchema = ValuesV1 | BindingsV2 deriving (Eq, Show)
data Row = Row BindingIdentity MethodSpec String deriving (Eq, Show)
data TargetRecord = TargetRecord ExpectedBindings Bool [Row] deriving (Eq, Show)

targetRows :: TargetRecord -> [(Ident, MethodSpec)]
targetRows (TargetRecord _ _ rows) = [(ident, method) | (ident, method, _) <- candidates rows]

-- Only value bindings belong to the unchanged native projector contract.
-- Other schema2 rows remain in TargetRecord for full identity validation.
nativeIdentity :: BindingIdentity -> Maybe Ident
nativeIdentity (BindingIdentity ident Nothing) | identNs ident == Just "v" = Just ident
nativeIdentity _ = Nothing

candidates :: [Row] -> [(Ident, MethodSpec, String)]
candidates rows = [(ident, method, entry) | Row full method entry <- rows,
  Just ident <- [nativeIdentity full]]

-- | Exact recorded ZIP entry keys, for the parent to bind against the actual
-- successful ordinary archive. No owner-to-entry conversion or normalization.
targetClasses :: TargetRecord -> [(Ident, String)]
targetClasses (TargetRecord _ _ rows) = [(ident, entry) | (ident, _, entry) <- candidates rows]

-- | Opaque resolved tail-call lookup (accepted ADR 0029 amendment).
-- Consumes a full validated value 'AstIdent' and converts it to the
-- six-field 'Ident' projection only after proving @ns=v@, parent
-- absence, binding entity, and present unit/module; then binds BOTH
-- the method row (as 'MethodRef') and the class row ('targetClasses')
-- by exact full identity from the SAME verified record, requiring the
-- row itself to carry no parent. Anything less refuses with the
-- existing 'RecordError'. Nonrecursive-singleton eligibility and the
-- exact caller/callee body shapes are enforced by the family
-- projector; final Codegen resolution is enforced downstream.
lookupTargetBinding :: TargetRecord -> Ast.AstIdent -> Either RecordError TargetBinding
lookupTargetBinding (TargetRecord _ _ rows) aid = do
  unless (Ast.identNamespace aid == "v") bad
  unless (Ast.identParent aid == Nothing) bad
  unless (Ast.identEntity aid == Ast.BindingEntity) bad
  unit <- maybe bad Right (Ast.identUnit aid)
  modul <- maybe bad Right (Ast.identModule aid)
  let ident =
        Ident
          (Just "binding")
          (Just modul)
          (Just (Ast.identName aid))
          (Just "v")
          (Just unit)
          (fmap show (Ast.identOrdinal aid))
      matches =
        [ (method, entry)
        | Row full method entry <- rows
        , full == BindingIdentity ident Nothing
        ]
  case matches of
    [(MethodSpec owner name _ _, entry)] ->
      Right
        (TargetBinding
          "binding"
          unit
          modul
          (Ast.identName aid)
          "v"
          Nothing
          (Ast.identOrdinal aid)
          (MethodRef owner name)
          entry)
    _ -> bad

type Fields = [(String, JVal)]

bad :: Either RecordError a
bad = Left UnparseableRecord

object :: JVal -> Either RecordError Fields
object (JObj fields)
  | dupKeysSet fields = Right fields
object _ = bad

-- | Duplicate key probe over one 'Set': @O(N log N)@, same verdict
-- as the old @nub@ scan (See Note [B3 Auto Single-Pass Reconciliation]).
dupKeysSet :: Fields -> Bool
dupKeysSet fields =
  Set.size (Set.fromList (map fst fields)) == length fields

-- | Duplicate probe over a projected key in @O(N log N)@: 'True'
-- exactly when a dedup would keep every element
-- (See Note [B3 Auto Single-Pass Reconciliation]).
hasNoDupsOnSet :: Ord b => (a -> b) -> [a] -> Bool
hasNoDupsOnSet key xs = Set.size (Set.fromList (map key xs)) == length xs

-- | Recorded (method-row, class-entry) map: one construction serves
-- every 'decideAutoPairDoc' probe. Keys are 'show' renderings
-- (injective over all 'Ident' fields, which lack an 'Ord'
-- instance); a duplicated key maps to 'Nothing' so the old
-- list-scan refusal (missing or duplicated) is preserved exactly
-- (See Note [B3 Auto Single-Pass Reconciliation]).
recordedClassMap :: TargetRecord -> Map.Map String (Maybe String)
recordedClassMap record =
  Map.fromListWith combine [(show key, Just entry) | (key, entry) <- targetClasses record]
  where
    combine _ _ = Nothing

-- | Four-field projection count over one document walk: one 'Map'
-- construction serves every 'projectionUnique' probe instead of a
-- full walk per candidate
-- (See Note [B3 Auto Single-Pass Reconciliation]).
projectionCountMap :: Ast.AstDoc -> Map.Map (Maybe String, Maybe String, Maybe String, Maybe String) Int
projectionCountMap ast = Map.fromListWith (+) [(projectionKeyOf binder, 1) | binder <- binders]
  where
    binders = concatMap topBinders (Ast.astItems ast)
    topBinders (Ast.AstBindGroup _ binds) = [binder | Ast.AstBind binder _ <- binds]
    topBinders (Ast.AstString binder _) = [binder]

-- | Four-field projection key: unit, module, name, namespace.
projectionKey :: Ident -> (Maybe String, Maybe String, Maybe String, Maybe String)
projectionKey ident = (identUnit ident, identModule ident, identName ident, identNs ident)

projectionKeyOf :: Ast.AstBinder -> (Maybe String, Maybe String, Maybe String, Maybe String)
projectionKeyOf binder =
  let key = Ast.binderIdent binder
  in ( Ast.identUnit key, Ast.identModule key
     , Just (Ast.identName key), Just (Ast.identNamespace key))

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

-- Complete global binding key for schema2 AND the original document. The
-- schema's parent iff ns=f rule applies even when no row is a native candidate;
-- an empty field parent is valid. Key order has no semantic significance.
fullIdent :: JVal -> Either RecordError BindingIdentity
fullIdent value = do
  fields <- object value
  let required = ["entity", "unit", "module", "name", "ns"]
      ordinalKeys = if lookup "ord" fields == Nothing then [] else ["ord"]
  entity <- text "entity" fields
  ns <- text "ns" fields
  unit <- text "unit" fields
  modul <- text "module" fields
  name <- text "name" fields
  unless (entity == "binding" && ns `elem` ["v","d","t","tv","f"]
      && all (not . null) [unit,modul,name]) bad
  parent <- case (ns, lookup "parent" fields) of
    ("f", Just (JStr valueParent)) -> Right (Just valueParent)
    ("f", _) -> bad
    (_, Nothing) -> Right Nothing
    _ -> bad
  exact (required ++ ordinalKeys ++ ["parent" | ns == "f"]) fields
  case lookup "ord" fields of
    Nothing -> Right ()
    Just (JNum ordinal) | canonicalNat ordinal -> Right ()
    _ -> bad
  ident <- either (const bad) Right (readIdent "plan-auto.worker" value)
  Right (BindingIdentity ident parent)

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

decodeRow :: RecordSchema -> JVal -> Either RecordError Row
decodeRow schema value = do
  fields <- object value
  exact ["worker","owner","method","bank_x","bank_y","class"] fields
  ident <- field "worker" fields >>= fullIdent
  -- Schema1 remains the old closed value-only record language.
  unless (schema == BindingsV2 || nativeIdentity ident /= Nothing) bad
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

-- | Decode the row/marker shapes of schema1 and schema2. Schema1 rows stay
-- value-only; schema2 carries all global binding namespaces and field parents.
-- An oversized targets list is a producer error, NOT permission to truncate:
-- only the explicit
-- bound marker preserves ordinary compilation. Source SHA is retained with the
-- caller expectations even though the producer record contains only the doc SHA.
decodeTargetRecord :: ExpectedBindings -> JVal -> Either RecordError TargetRecord
decodeTargetRecord expected value = do
  expectedValid expected
  fields <- object value
  version <- field "plan_targets_v" fields
  schema <- case version of
    JNum "1" -> Right ValuesV1
    JNum "2" -> Right BindingsV2
    _ -> Left VersionMismatch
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
        JArr vs | length vs <= 1024 -> mapM (decodeRow schema) vs
        _ -> bad
      let identities = [ident | Row ident _ _ <- rows]
          targets = [(msOwner method,msName method) | Row _ method _ <- rows]
      unless (hasNoDupsOnSet show identities
          && hasNoDupsOnSet id targets) (Left DuplicateRows)
      Right (TargetRecord expected False rows)
    _ -> bad

-- Read only the declaring header and top-level identities, never the body's
-- lowering or a shape summary. Full document validation is a caller prerequisite.
documentIds :: ExpectedBindings -> JVal -> Either RecordError [BindingIdentity]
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
  unless (hasNoDupsOnSet show identities) (Left DuplicateRows)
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

-- | Typed document identities: the exact 'BindingIdentity' list 'documentIds'
-- yields, converted from an already-decoded 'Ast.AstDoc'. Bind groups and
-- string items flatten in document order. Binder module is NOT matched
-- against the document module (the :Main root-main exception). Field checks
-- stay single-sourced through 'fullIdent' over a synthetic row object, so a
-- non-binding entity, unqualified identity, out-of-range ordinal, or a
-- parent outside namespace f refuses exactly as on the 'JVal' path.
docIdentities :: ExpectedBindings -> Ast.AstDoc -> Either RecordError [BindingIdentity]
docIdentities expected doc = do
  unless (Ast.astModule doc == expEntryDoc expected && not (null (Ast.astUnit doc))) bad
  identities <- mapM toIdentity (concatMap topBinders (Ast.astItems doc))
  unless (hasNoDupsOnSet show identities) (Left DuplicateRows)
  Right identities
  where
    topBinders (Ast.AstBindGroup _ binds) = [binder | Ast.AstBind binder _ <- binds]
    topBinders (Ast.AstString binder _) = [binder]
    toIdentity binder = do
      let ident = Ast.binderIdent binder
      unless (Ast.identEntity ident == Ast.BindingEntity) bad
      unit <- maybe bad Right (Ast.identUnit ident)
      modul <- maybe bad Right (Ast.identModule ident)
      let row = JObj ([("entity", JStr "binding"), ("unit", JStr unit),
            ("module", JStr modul), ("name", JStr (Ast.identName ident)),
            ("ns", JStr (Ast.identNamespace ident))]
            ++ maybe [] ((: []) . (,) "ord" . JNum . show) (Ast.identOrdinal ident)
            ++ maybe [] ((: []) . (,) "parent" . JStr) (Ast.identParent ident))
      fullIdent row

-- | Decide only after exact record/doc/tuple reconciliation. Every record row
-- is matched against the full original binding keys, including parent. Only
-- candidate rows require classification; non-values cannot be admitted through
-- the six-field native API. Only UniqueAdmitted VALID plans count as eligible.
-- Optimizer-floated workers (see 'nestedDocNames'), compiler-synthesized
-- HOF-specialization clones (see 'isDerivedHofSpecRow': 'base$hofspecN'
-- rows whose base is a top-level document worker), compiler-derived
-- lambda-lifted workers (see Note [Derived $lifted worker provenance]:
-- 'base$liftedN' rows with a top-level or nested base, chained suffixes
-- included), and GHC worker/wrapper, SpecConstr, instance-method, and
-- liberate-case clones (see Note [Derived GHC worker provenance] and
-- 'isDerivedGhcWorkerRow': '$w<base>', '<caller>_$s<callee>',
-- '<dfun>_$c<method>', '$l<base>', and two-level '<loop>_<owner>_sat'
-- rows anchored at verified document bases) scope
-- out exactly like unrecorded document workers; selectable or routing
-- lanes for a non-document worker still refuse GhostRow fail-closed.
decideAuto :: ExpectedBindings -> JVal -> TargetRecord -> [(Ident,MethodSpec,LaneVerdict)] -> AutoDecision
decideAuto expected doc record classified =
  decideFromIdentities expected (documentIds expected doc) (nestedDocNames doc) record classified

-- | Typed-entry decision: the identical contract to 'decideAuto', reconciling
-- the identities converted from an already-decoded, already-FullValidated
-- 'Ast.AstDoc' instead of the raw document 'JVal'. Deliberately partial
-- regression inputs keep using 'decideAuto'; a typed document that fails
-- 'Ast.readAstDoc' never reaches this entry. One shared worker below; there
-- is no second semantic decider. The nested pool comes from the same typed
-- document ('nestedAstNames'), so both entries agree exactly.
decideAutoDoc :: ExpectedBindings -> Ast.AstDoc -> TargetRecord -> [(Ident,MethodSpec,LaneVerdict)] -> AutoDecision
decideAutoDoc expected ast record classified =
  decideFromIdentities expected (docIdentities expected ast) (nestedAstNames ast) record classified

-- | Reuse the complete old reconciliation ONCE before considering the exact
-- two-member profile. Constructor failures mean outside that profile, never a
-- diagnostic-based fallback after selection. Invalid old tuples still refuse.
decideAutoPairDoc :: ExpectedBindings -> Ast.AstDoc -> TargetRecord -> [(Ident,MethodSpec,LaneVerdict)] -> PairAutoDecision
decideAutoPairDoc expected ast record classified =
  case decideAutoDoc expected ast record classified of
    old@(KeepOrdinary (MultipleEligible [_, _])) ->
      case [(ident, plan) | (ident, _, UniqueAdmitted plan) <- classified] of
        [(first, firstPlan), (second, secondPlan)]
          | projectionUnique first && projectionUnique second
          , Just firstClass <- recordedClass first
          , Just secondClass <- recordedClass second
          , firstClass == secondClass ->
              case makePlanPair [firstPlan, secondPlan] of
                Right pair -> RecompilePair pair
                Left _ -> ExistingAuto old
        _ -> ExistingAuto old
    old -> ExistingAuto old
  where
    -- Full Ident equality retains optional ordinal presence in this lookup.
    -- One 'Map' construction serves every probe; a missing or
    -- duplicated key refuses exactly as the old list scan did.
    classMap = recordedClassMap record
    recordedClass ident = case Map.lookup (show ident) classMap of
      Just (Just entry) -> Just entry
      _ -> Nothing
    -- Reconciliation has already validated every complete document identity.
    -- Count all top bindings with this four-field projection, including ones
    -- without rows. Optional ordinals must never alias the Plan worker key.
    -- One 'Map' count serves every probe instead of a full document
    -- walk per candidate.
    countMap = projectionCountMap ast
    projectionUnique ident =
      Map.findWithDefault 0 (projectionKey ident) countMap == 1

-- | Nested binder spellings bound anywhere under a top-level right-hand
-- side: the optimizer float pool. The GHC worker/wrapper split binds
-- workers such as '$wc' (or a local 'p') nested inside their owner,
-- and the JSTG optimizer floats closed local loops to top level under
-- the same spelling, where they are admitted, emitted, and recorded
-- as ordinary rows. Total: malformed subtrees contribute nothing, so
-- an unreadable right-hand side degrades to the historical behavior
-- (every non-member row refuses) instead of refusing a new way.
nestedDocNames :: JVal -> [(String, String)]
nestedDocNames (JObj fields) = case lookup "bindings" fields of
  Just (JArr items) -> Set.toList (Set.fromList (concatMap nestedTopItem items))
  _ -> []
nestedDocNames _ = []

-- Top-level entries contribute only their right-hand sides: member
-- names themselves stay the exact-identity check's business.
nestedTopItem :: JVal -> [(String, String)]
nestedTopItem (JObj fields) = case (lookup "binder" fields, lookup "binds" fields) of
  (_, Just (JArr binds)) -> concatMap nestedRhsOf binds
  (Just _, _) -> case lookup "rhs" fields of
    Just rhs -> collectLetBinders rhs
    _ -> []
  _ -> []
nestedTopItem _ = []

nestedRhsOf :: JVal -> [(String, String)]
nestedRhsOf (JObj fields) = case lookup "rhs" fields of
  Just rhs -> collectLetBinders rhs
  _ -> []
nestedRhsOf _ = []

nestedBindName :: JVal -> [(String, String)]
nestedBindName (JObj fields) = case lookup "binder" fields of
  Just (JObj binderFields) -> case lookup "id" binderFields of
    Just (JObj idFields) -> case (lookup "name" idFields, lookup "ns" idFields) of
      (Just (JStr name), Just (JStr ns)) -> [(name, ns)]
      _ -> []
    _ -> []
  _ -> []
nestedBindName _ = []

-- Only 'let'/'let-no-escape' binds bind floated workers. Formal
-- arguments, the case binder, alternative binders, free lists, and
-- variable mentions never float, so none of them confer provenance.
collectLetBinders :: JVal -> [(String, String)]
collectLetBinders (JArr values) = concatMap collectLetBinders values
collectLetBinders (JObj fields) =
  here ++ concatMap (collectLetBinders . snd) fields
  where
    here = case (lookup "e" fields, lookup "binds" fields) of
      (Just (JStr tag), Just (JArr binds))
        | tag == "let" || tag == "let-no-escape" ->
            concatMap (\bind -> nestedBindName bind ++ nestedRhsOf bind) binds
      _ -> []
collectLetBinders _ = []

-- | Typed mirror of 'nestedDocNames' over an already-decoded
-- 'Ast.AstDoc': the exact same (name, namespace) pool, so the typed
-- and untyped entries agree on every document both accept. Total
-- over the ADT by construction.
nestedAstNames :: Ast.AstDoc -> [(String, String)]
nestedAstNames ast = Set.toList (Set.fromList (concatMap itemNames (Ast.astItems ast)))
  where
    itemNames (Ast.AstBindGroup _ binds) = concatMap topBind binds
    itemNames (Ast.AstString _ _) = []
    topBind (Ast.AstBind _ rhs) = rhsNames rhs
    rhsNames (Ast.AstClosure _ _ _ _ body _ _) = exprNames body
    rhsNames (Ast.AstConRhs _ _ _ _) = []
    exprNames (Ast.AstApp _ _) = []
    exprNames (Ast.AstLit _) = []
    exprNames (Ast.AstCon _ _ _) = []
    exprNames (Ast.AstOp _ _ _ _) = []
    exprNames (Ast.AstCase scrut _ _ alts) =
      exprNames scrut ++ concatMap altNames alts
    exprNames (Ast.AstLet _ binds body) =
      concatMap nestedBind binds ++ exprNames body
    exprNames (Ast.AstLetNoEscape _ binds body) =
      concatMap nestedBind binds ++ exprNames body
    exprNames (Ast.AstTick _ body) = exprNames body
    altNames (Ast.AstAlt _ _ rhs) = exprNames rhs
    nestedBind (Ast.AstBind binder rhs) =
      binderSpelling binder ++ rhsNames rhs
    binderSpelling binder =
      [(Ast.identName ident, Ast.identNamespace ident)]
      where ident = Ast.binderIdent binder

-- | Strip one compiler-synthesized '$hofspecN' suffix. The JSTG
-- optimizer pass 'known-hof-specialize' synthesizes fresh top-level
-- bindings named 'base$hofspecN' (see 'freshCloneIdent': the HOF base
-- name, the literal tag, then a decimal sequence with no leading
-- zeroes) AFTER the entry document is emitted, so a recorded clone
-- row can never match a top-level document identity. Only the exact
-- pass shape confers provenance: a non-empty base, the literal tag,
-- and a canonical decimal suffix. Anything else ('$hofspec' with no
-- digits, an empty base, non-digit or zero-padded suffixes) is not a
-- derived worker and keeps the historical GhostRow refusal. Total:
-- names without the tag, or with only a malformed tag, yield Nothing.
hofSpecBase :: String -> Maybe String
hofSpecBase name = case splits of
  [] -> Nothing
  _ -> let (base, suffix) = last splits
       in if not (null base) && canonicalNat suffix then Just base else Nothing
  where
    tag = "$hofspec"
    splits =
      [(take i name, drop (i + length tag) name)
      | i <- [0 .. length name - length tag]
      , take (length tag) (drop i name) == tag]

-- Note [Derived $lifted worker provenance]
-- Lambda-lifting synthesizes fresh top-level bindings named
-- 'base$liftedN' AFTER the entry document is emitted (see 'liftedBase':
-- the lambda-lifted base name, the literal tag, then a canonical decimal
-- sequence with no leading zeroes), so a recorded clone row can never
-- match a top-level document identity. The base may be a top-level
-- document worker in the same unit and module (like 'isDerivedHofSpecRow')
-- OR a nested binder spelling bound anywhere under a top-level right-hand
-- side (the 'nested' pool from 'nestedDocNames' \/ 'nestedAstNames', which
-- carries only (name, namespace): the row's own unit\/module must still be
-- document-local, i.e. match some top-level identity's unit\/module, or the
-- row is a cross-unit forgery). Chained suffixes in either order
-- ('a$lifted0$hofspec1', 'a$hofspec0$lifted1') resolve recursively through
-- the same rule, bounded by a small fuel depth; document names are short
-- and each pass emits at most one suffix per round. Only the exact pass
-- shapes confer provenance: a non-empty base, the literal tag, and a
-- canonical decimal suffix. Anything else ('$lifted' with no digits, an
-- empty base, non-digit or zero-padded suffixes, forged bases bound nowhere,
-- cross-unit forgeries) is not derived and keeps the historical GhostRow
-- refusal. Non-native rows (schema2 fields, parented identities) are never
-- derived: only exact top-level membership admits them. Like every derived
-- row, a '$lifted' worker scopes out ONLY while its lane is inert (see
-- 'derivedInert'): a selectable ('UniqueAdmitted') or routing
-- ('AmbiguousLanes') lane for a non-document worker still refuses GhostRow
-- fail-closed.
liftedBase :: String -> Maybe String
liftedBase name = case splits of
  [] -> Nothing
  _ -> let (base, suffix) = last splits
       in if not (null base) && canonicalNat suffix then Just base else Nothing
  where
    tag = "$lifted"
    splits =
      [(take i name, drop (i + length tag) name)
      | i <- [0 .. length name - length tag]
      , take (length tag) (drop i name) == tag]

-- | Compiler-derived lambda-lifted rows (see
-- Note [Derived $lifted worker provenance]): a native row whose name
-- strips to a top-level document worker or a nested binder spelling
-- through '$liftedN' \/ '$hofspecN' suffixes, in the same unit and module.
-- Total: names without either tag, or with only malformed tags, yield False.
isDerivedLiftedRow :: [BindingIdentity] -> [(String, String)] -> BindingIdentity -> Bool
isDerivedLiftedRow identities nested full = case nativeIdentity full of
  Just key -> case (identUnit key, identModule key, identName key, identNs key) of
    (Just unit, Just modul, Just name, Just "v") ->
      documentLocal unit modul && derivedFrom unit modul name 8
    _ -> False
  Nothing -> False
  where
    -- 'nested' carries no unit\/module (see 'nestedDocNames'), so a nested
    -- base confers provenance only when the row itself lives in a unit and
    -- module the entry document actually binds; otherwise any cross-unit
    -- forgery sharing a nested spelling would scope out.
    documentLocal unit modul = any (sameUnitModule unit modul) identities
    sameUnitModule unit modul (BindingIdentity ident _) =
      identUnit ident == Just unit
      && identModule ident == Just modul
    derivedFrom :: String -> String -> String -> Int -> Bool
    derivedFrom unit modul name fuel
      | fuel <= 0 = False
      | otherwise = case stripDerivedSuffix name of
          Nothing -> False
          Just (isLifted, base) ->
            baseBound isLifted unit modul base || derivedFrom unit modul base (fuel - 1)
    -- At most one tag matches: the other tag's remainder then carries the
    -- first tag's text and fails 'canonicalNat' (e.g. "a$lifted0$hofspec1"
    -- strips only '$hofspec', "a$hofspec0$lifted1" only '$lifted').
    stripDerivedSuffix n = case hofSpecBase n of
      Just base -> Just (False, base)
      Nothing -> case liftedBase n of
        Just base -> Just (True, base)
        Nothing -> Nothing
    -- A '$hofspec' suffix keeps its historical contract: the base must be a
    -- top-level document worker (or itself derived). Only a '$lifted'
    -- suffix may anchor at a nested binder spelling.
    baseBound True unit modul base =
      topBound unit modul base || (base, "v") `elem` nested
    baseBound False unit modul base = topBound unit modul base
    topBound unit modul base = any (isBase unit modul base) identities
    -- 'ns' is 'v' by the caller match; 'ns' value rows are parentless
    -- by schema ('fullIdent' refuses a parent outside namespace 'f'),
    -- so unit, module, name, and namespace fix the provenance.
    isBase unit modul base (BindingIdentity ident _) =
      identUnit ident == Just unit
      && identModule ident == Just modul
      && identName ident == Just base
      && identNs ident == Just "v"

-- Note [Derived GHC worker provenance]
-- GHC's worker/wrapper split, SpecConstr/SPECIALIZE cloning, and class
-- instance-method elaboration synthesize fresh top-level bindings AFTER
-- the entry document is emitted (see 'workerBase' and 'specCloneAnchor'),
-- so a recorded clone row can never match a top-level document identity.
-- Only the exact compiler shapes confer provenance, each anchored at a
-- top-level document worker in the same unit and module:
--
-- * worker/wrapper: '$w<base>' (the literal '$w' prefix followed by the
--   non-empty wrapper name), e.g. '$wgo' for wrapper 'go', '$wjoinTop'
--   for 'joinTop';
-- * SpecConstr: '<caller>_$s<callee>' (the literal '_$s' infix, e.g.
--   'callA_$sspecLoop'): the clone is emitted beside its call site, so
--   only the caller side confers provenance; the callee may have been
--   inlined away and is never consulted;
-- * instance methods: '<dfun>_$c<method>' (the literal '_$c' infix,
--   schematically '$fFoo_$cbar' anchored at the instance dfun '$fFoo'):
--   the method rest is an arbitrary non-empty Occ spelling ('==',
--   '/='), never validated beyond non-emptiness.
--
-- * specialization: '$s<base>' (the literal '$s' prefix followed by the
--   non-empty specialized name, e.g. '$sgo' or '$w$spmapu'): GHC's
--   auto-specialiser and SPECIALISE pragmas name the clone with the bare
--   prefix when no caller infix applies. The base must be a top-level
--   document worker, like every non-'$lifted' layer.
--
-- * liberate-case: '$l<base>' (the literal '$l' prefix followed by the
--   non-empty liberated name, e.g. '$l$wfoo' for worker '$wfoo', '$lfoo'
--   for loop 'foo'): GHC's liberate-case transformation floats the case
--   on a free variable out of a loop. Liberation fires on nested loops
--   routinely, so — like every '$lifted' layer — the base may be a nested
--   binder spelling (see 'liberateBase').
--
-- Chained derivations in any order ('$wgo$hofspec0',
-- 'go$lifted0_$sfoo') resolve recursively through the same rule, bounded
-- by a small fuel depth; document names are short and each pass emits at
-- most one layer per round. Anything else (a bare '$w', an empty anchor
-- or rest, a forged anchor bound nowhere, a cross-unit forgery) is not
-- derived and keeps the historical GhostRow refusal. Non-native rows
-- (schema2 fields, parented identities) are never derived: only exact
-- top-level membership admits them. Like every derived row, a compiler
-- worker scopes out ONLY while its lane is inert (see 'derivedInert'): a
-- selectable ('UniqueAdmitted') or routing ('AmbiguousLanes') lane for a
-- non-document worker still refuses GhostRow fail-closed.
--
-- Peel order is outermost-first. Late suffix layers sit OUTSIDE GHC's
-- prefixes ('$wgo' + '$cslet': ConstructorSpecializePass cloning a GHC
-- worker), so '$hofspecN', '$liftedN', '_hot_licmN' and '_sat' strip before
-- any prefix or infix layer: peeling '$w' first would strand the anchor
-- ('go$cslet' can only resolve at 'go', never at the bound '$wgo').
-- '$l' strips before the anchor: liberation sits outside the whole
-- method name ('$l$fShowT_$cshowsPrec'), so an anchor-first peel would
-- strand '$l$fShowT'. The '[_$s|_$c]' anchor strips next, before '$cs':
-- GHC '$cshow*'-family methods ('$fShowT_$cshowsPrec') carry the literal
-- substring '$cs', so a '$cs'-first peel would misread the method rest
-- as a specialization reason. '$cs', '$w' and '$s' strip last; their
-- relative order is immaterial (recursion recovers either nesting).
--
-- Join points ('$j', '$j1', ...) need no new rule: GHC binds them as
-- nested 'let-no-escape' binders, so the exact-spelling nested pool
-- ('nestedDocNames' \/ 'nestedAstNames') already scopes an inert join row
-- out exactly like an unrecorded document worker, while an active join
-- lane still refuses GhostRow fail-closed.

-- | Strip the compiler-synthesized '$w' worker prefix (see
-- Note [Derived GHC worker provenance]). Only the position-zero prefix
-- strips, so 'a$wb' keeps no provenance. Total: names without the
-- prefix, or with an empty base, yield Nothing.
workerBase :: String -> Maybe String
workerBase ('$' : 'w' : base)
  | not (null base) = Just base
workerBase _ = Nothing

-- | Strip the compiler-synthesized '$s' specialization prefix (see
-- Note [Derived GHC worker provenance]). Only the position-zero prefix
-- strips ('a$sb' keeps no provenance). Total: names without the prefix,
-- or with an empty base, yield Nothing. Longer '$s'-led spellings
-- ('$spec', '$sat') only confer provenance when their remainder is
-- itself a bound top-level worker.
specPrefixBase :: String -> Maybe String
specPrefixBase ('$' : 's' : base)
  | not (null base) = Just base
specPrefixBase _ = Nothing

-- | Strip the GHC liberate-case '$l' prefix (see
-- Note [Derived GHC worker provenance]). Only the position-zero prefix
-- strips ('a$lb' keeps no provenance). Total: names without the prefix,
-- or with an empty base, yield Nothing. Byte-string literals ('$lit<hex>')
-- share the prefix spelling but never resolve: their remainder is never
-- a bound worker, so they keep the historical GhostRow refusal.
liberateBase :: String -> Maybe String
liberateBase ('$' : 'l' : base)
  | not (null base) = Just base
liberateBase _ = Nothing

-- | Strip one compiler-synthesized '<anchor>_$s<rest>' (SpecConstr) or
-- '<anchor>_$c<rest>' (instance-method) infix layer (see
-- Note [Derived GHC worker provenance]): the rightmost infix occurrence
-- splits the name, and both sides must be non-empty. Total: names
-- without either infix, or with an empty side, yield Nothing.
specCloneAnchor :: String -> Maybe (String, String)
specCloneAnchor name = case splits of
  [] -> Nothing
  _ -> let (anchor, rest) = last splits
       in if not (null anchor) && not (null rest) then Just (anchor, rest) else Nothing
  where
    -- Both tags share one length, so a single position-ordered scan
    -- strips the rightmost layer first.
    tagLen = 3
    tags = ["_$s", "_$c"]
    splits =
      [(take i name, drop (i + tagLen) name)
      | i <- [0 .. length name - tagLen]
      , take tagLen (drop i name) `elem` tags]

-- Note [Compiler-derived inert worker rows]
-- Beyond the GHC worker shapes above, the JSTG optimizer passes mint
-- further top-level bindings AFTER the entry document is emitted. Each
-- shape is exact (taken from the minting pass), never a prefix guess:
--
-- * LICM hoist ('PeepholeLicmPass.freshLocal'): '<base>_hot_licm<N>'
--   (the pass appends '_hot' to the hoisted loop name and then its
--   '_licm<seq>' fresh suffix); the base may be a nested binder.
-- * Constructor specialization ('ConstructorSpecializePass.mint'):
--   '<base>$cs<why>[<digits>]' with a non-empty alphabetic reason
--   ('$cslet'), anchored like any other layer.
-- * Static-argument transformation ('ModuleEnvelopeMain'):
--   '<owner>_sat', anchored at the owner.
-- * Liberate-case (GHC): '$l<base>' (see 'liberateBase'), e.g. '$l$wfoo'
--   for worker '$wfoo'. Liberation fires on nested loops, so the base
--   may be a nested binder spelling, like every other optimizer layer.
--   Byte-string literals ('$lit<hex>') share the prefix spelling but
--   never resolve: their remainder is never a bound worker.
-- * Two-level static-argument workers: '<loop>_<owner>_sat' (see
--   'satLoopSplits'), e.g. 'foo_ds_sat' for nested loop 'foo' under owner
--   'ds', or '$winner_$wtop_sat' for a liberated worker loop under a
--   worker owner. GHC names the '_sat' worker after the saturated binder
--   AND its owner, so the direct remainder is never bound as one
--   spelling: every non-empty '_' split is tried with the owner
--   document-bound and the loop document-bound or itself derived. A
--   digit-suffixed remainder ('foo_ds_sat0') is not a worker and keeps
--   the GhostRow refusal.
-- * Anchorless synthetic workers ('CharBuilderSinkPass.freshTop',
--   'StreamFoldFusionPass.topIdent'): '<family>_<N>' for the closed
--   'cbs_' families and '<family>[_<N>]' for the closed 'sff_' families
--   below. They have no source anchor, so only the exact family list,
--   a canonical sequence number and a document-local unit and module
--   confer provenance.
--
-- Like every derived row these scope out ONLY while the lane is inert
-- ('derivedInert'); a forged name outside these shapes, a malformed
-- suffix (leading zeroes, non-digits, empty base or reason), an
-- unlisted family, or a cross-unit row keeps the GhostRow refusal.
--
-- Deliberately NOT admitted: bare '$c<base>' prefixes (GHC mints no
-- '$c<base>' workers; '$cshow*'-family spellings are instance-method
-- rests, never layers), '$csh...' reasons (ConstructorSpecializePass.mint
-- reasons are exactly 'let' and 'b'; anything else keeps the refusal),
-- digit-suffixed '_sat<N>' (no pass appends digits to '_sat'), and the
-- anchorless 'sff_jmid'/'sff_jtop' tier drivers, '<owner>$tmc<N>' TMC
-- workers, 'tmc_flip_rev' and 'cbs_strictEitherSpan_*' (minted today but
-- with no live inert-row evidence: they stay refused until a live wave
-- names them).

-- | Split the rightmost occurrence of @tag@, returning (before, after).
splitLast :: String -> String -> Maybe (String, String)
splitLast tag name = case splits of
  [] -> Nothing
  _ -> Just (last splits)
  where
    splits =
      [(take i name, drop (i + length tag) name)
      | i <- [0 .. length name - length tag]
      , take (length tag) (drop i name) == tag]

-- | '<base>_hot_licm<N>' (see Note [Compiler-derived inert worker rows]).
hotLicmBase :: String -> Maybe String
hotLicmBase name = case splitLast "_hot_licm" name of
  Just (base, suffix) | not (null base) && canonicalNat suffix -> Just base
  _ -> Nothing

-- | '<base>$cs<why>[<digits>]' (see Note [Compiler-derived inert worker rows]).
csLetBase :: String -> Maybe String
csLetBase name = case splitLast "$cs" name of
  Just (base, rest)
    | not (null base) && not (null why) && all isAsciiLetter why
        && (null digits || canonicalNat digits) -> Just base
    where (why, digits) = span isAsciiLetter rest
  _ -> Nothing
  where isAsciiLetter c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')

-- | '<owner>_sat' (see Note [Compiler-derived inert worker rows]).
satBase :: String -> Maybe String
satBase name = case splitLast "_sat" name of
  Just (base, "") | not (null base) -> Just base
  _ -> Nothing

-- | All non-empty ('loop', 'owner') splits of a two-level remainder at
-- '_'. Total: remainders without an interior '_' yield no splits.
satLoopSplits :: String -> [(String, String)]
satLoopSplits remainder =
  [(take i remainder, drop (i + 1) remainder)
  | i <- [0 .. length remainder - 1]
  , remainder !! i == '_'
  , i > 0
  , i < length remainder - 1]

-- | Closed anchorless synthetic worker families.
syntheticTopWorker :: String -> Bool
syntheticTopWorker name = any matches families
  where
    matches (prefix, bare) = case splitPrefix prefix name of
      Just "" -> bare
      Just ('_' : n) -> canonicalNat n
      _ -> False
    splitPrefix prefix n
      | take (length prefix) n == prefix = Just (drop (length prefix) n)
      | otherwise = Nothing
    families =
      [(f, False) | f <- ["cbs_rev", "cbs_sink", "cbs_elem", "cbs_intercalate"
                         , "cbs_replacePrefix", "cbs_eqTakePrefixR"
                         , "cbs_eqTakePrefix", "cbs_spanStrict"
                         , "cbs_dropWhile", "cbs_ch"]]
      ++ [(f, True) | f <- ["sff_jloop", "sff_jtile", "sff_sieve"
                           , "sff_show_loop", "sff_show_tile", "sff_pack_loop"]]

-- | Compiler-derived GHC worker rows (see
-- Note [Derived GHC worker provenance]): a native row whose name strips
-- to a verified anchor through '$w', '_$s', and '_$c' layers (with
-- '$hofspecN' and '$liftedN' suffix layers resolved by the same rule),
-- in the same unit and module. Only a '$lifted' layer may anchor at a
-- nested binder spelling (see Note [Derived $lifted worker provenance]);
-- every other layer requires a top-level document worker (SpecConstr
-- '_$s' anchors at the caller, instance-method '_$c' at the dfun).
-- Total: names without any well-formed layer, or with only malformed
-- layers, yield False.
isDerivedGhcWorkerRow :: [BindingIdentity] -> [(String, String)] -> BindingIdentity -> Bool
isDerivedGhcWorkerRow identities nested full = case nativeIdentity full of
  Just key -> case (identUnit key, identModule key, identName key, identNs key) of
    (Just unit, Just modul, Just name, Just "v") ->
      documentLocal unit modul
        && (syntheticTopWorker name || derivedFrom unit modul name 8)
    _ -> False
  Nothing -> False
  where
    -- 'nested' carries no unit\/module (see 'nestedDocNames'), so a nested
    -- base confers provenance only when the row itself lives in a unit and
    -- module the entry document actually binds; otherwise any cross-unit
    -- forgery sharing a nested spelling would scope out.
    documentLocal unit modul = any (sameUnitModule unit modul) identities
    sameUnitModule unit modul (BindingIdentity ident _) =
      identUnit ident == Just unit
      && identModule ident == Just modul
    derivedFrom :: String -> String -> String -> Int -> Bool
    derivedFrom unit modul name fuel
      | fuel <= 0 = False
      | otherwise = case stripDerivedLayer name of
          Nothing -> False
          Just (isLifted, inner) ->
            baseBound isLifted unit modul inner
              || derivedFrom unit modul inner (fuel - 1)
              || satLoopProvenance name inner
      where
        -- Two-level GHC SAT workers '<loop>_<owner>_sat': the direct
        -- remainder after one '_sat' strip is never bound as one spelling,
        -- so every non-empty '_' split is tried with the owner
        -- document-bound and the loop document-bound or itself derived.
        -- The '_sat' origin is re-checked (only a sat strip enables the
        -- split): a '<loop>_<owner>' remainder from any other layer keeps
        -- the historical refusal.
        satLoopProvenance outer direct = case satBase outer of
          Just remainder | remainder == direct -> any splitOk (satLoopSplits direct)
          _ -> False
        splitOk (loop, owner) =
          ownerBound owner && (loopBound loop || derivedFrom unit modul loop (fuel - 1))
        ownerBound owner = topBound unit modul owner || (owner, "v") `elem` nested
        loopBound loop = topBound unit modul loop || (loop, "v") `elem` nested
    -- Suffix tags keep their historical relative order ('$hofspec' before
    -- '$lifted', then '_hot_licm' and '_sat'), and every suffix strips
    -- before any prefix layer: late suffixes sit OUTSIDE GHC's prefixes
    -- (see Note [Derived GHC worker provenance]). '$l' strips next,
    -- before the '[_$s|_$c]' anchor (liberation sits outside the whole
    -- method name); the anchor strips before '$cs' (GHC '$cshow*'-family
    -- methods carry the literal substring '$cs'); '$cs', '$w' and '$s'
    -- strip last in an order recursion recovers either way. At most one
    -- suffix tag matches: the other tag's remainder then carries the
    -- first tag's text and fails 'canonicalNat' (e.g.
    -- "a$lifted0$hofspec1" strips only '$hofspec', "a$hofspec0$lifted1"
    -- only '$lifted').
    stripDerivedLayer n = case hofSpecBase n of
      Just base -> Just (True, base)
      Nothing -> case liftedBase n of
        Just base -> Just (True, base)
        Nothing -> case hotLicmBase n of
          Just base -> Just (True, base)
          Nothing -> case satBase n of
            Just base -> Just (True, base)
            -- '$l' strips before the anchor: liberation sits outside the
            -- whole method name ('$l$fShowT_$cshowsPrec'), so an
            -- anchor-first peel would strand '$l$fShowT'. The anchor
            -- strips before '$cs' (see Note [Derived GHC worker
            -- provenance]): GHC '$cshow*'-family methods carry the
            -- literal substring '$cs'. '$cs', '$w' and '$s' strip after
            -- the anchor (recursion recovers either prefix nesting).
            Nothing -> case liberateBase n of
              Just base -> Just (True, base)
              Nothing -> case specCloneAnchor n of
                Just (anchor, _) -> Just (False, anchor)
                Nothing -> case csLetBase n of
                  Just base -> Just (True, base)
                  Nothing -> case workerBase n of
                    Just base -> Just (False, base)
                    Nothing -> fmap (\base -> (False, base)) (specPrefixBase n)
    -- A '$hofspec', '$w', '_$s', or '_$c' layer keeps the historical
    -- top-level-only contract: the inner name must be a top-level document
    -- worker (or itself derived). Only a '$lifted' layer may anchor at a
    -- nested binder spelling.
    baseBound True unit modul base =
      topBound unit modul base || (base, "v") `elem` nested
    baseBound False unit modul base = topBound unit modul base
    topBound unit modul base = any (isBase unit modul base) identities
    -- 'ns' is 'v' by the caller match; 'ns' value rows are parentless
    -- by schema ('fullIdent' refuses a parent outside namespace 'f'),
    -- so unit, module, name, and namespace fix the provenance.
    isBase unit modul base (BindingIdentity ident _) =
      identUnit ident == Just unit
      && identModule ident == Just modul
      && identName ident == Just base
      && identNs ident == Just "v"

-- | Compiler-derived HOF-specialization rows: a native row whose name
-- is 'base$hofspecN' (see 'hofSpecBase') in the same unit and module
-- as a top-level document worker named 'base'. The clone reuses its
-- HOF's unit and module, so the row and the base must agree on both;
-- a forged 'base$hofspecN' row whose base is bound nowhere (or lives
-- in another unit/module) is not derived and still refuses GhostRow.
-- Clones of clones ('base$hofspec0$hofspec1') resolve through the
-- same rule recursively, bounded by a small fuel depth; document
-- names are short and the pass emits at most one suffix per round.
-- Non-native rows (schema2 fields, parented identities) are never
-- derived: only exact top-level membership admits them.
-- ('$liftedN' clones and chained '$lifted'\/'$hofspec' suffixes live in
-- 'isDerivedLiftedRow': see Note [Derived $lifted worker provenance].)
isDerivedHofSpecRow :: [BindingIdentity] -> BindingIdentity -> Bool
isDerivedHofSpecRow identities full = case nativeIdentity full of
  Just key -> case (identUnit key, identModule key, identName key, identNs key) of
    (Just unit, Just modul, Just name, Just "v") -> derivedFrom unit modul name 8
    _ -> False
  Nothing -> False
  where
    derivedFrom :: String -> String -> String -> Int -> Bool
    derivedFrom unit modul name fuel
      | fuel <= 0 = False
      | otherwise = case hofSpecBase name of
          Nothing -> False
          Just base ->
            baseBound unit modul base || derivedFrom unit modul base (fuel - 1)
    baseBound unit modul base = any (isBase unit modul base) identities
    -- 'ns' is 'v' by the caller match; 'ns' value rows are parentless
    -- by schema ('fullIdent' refuses a parent outside namespace 'f'),
    -- so unit, module, name, and namespace fix the provenance.
    isBase unit modul base (BindingIdentity ident _) =
      identUnit ident == Just unit
      && identModule ident == Just modul
      && identName ident == Just base
      && identNs ident == Just "v"

decideFromIdentities :: ExpectedBindings -> Either RecordError [BindingIdentity] -> [(String, String)] -> TargetRecord -> [(Ident,MethodSpec,LaneVerdict)] -> AutoDecision
decideFromIdentities expected identitiesResult nested (TargetRecord recorded budget rows) classified =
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
      identities <- asRecord identitiesResult
      mapM_ (checkRow identities) rows
      unless (length classified == length nativeRows) (Left (BadRecord UnparseableRecord))
      let classifiedIds = [ident | (ident,_,_) <- classified]
      unless (hasNoDupsOnSet show classifiedIds) (Left (BadRecord DuplicateRows))
      mapM_ checkTuple classified
    nativeRows = candidates rows
    checkRow identities (Row full@(BindingIdentity ident _) _ _) =
      unless (full `elem` identities || derivedInert full identities)
        (Left (BadRecord (GhostRow (workerOf ident))))
    -- A recorded row absent from the top-level identities is an
    -- optimizer-floated worker (same spelling, nested provenance), a
    -- compiler-synthesized HOF-specialization clone ('base$hofspecN'
    -- with a top-level document base), a compiler-derived lambda-lifted
    -- worker ('base$liftedN' with a top-level or nested base, chained
    -- suffixes included: see Note [Derived $lifted worker provenance]),
    -- or a GHC worker/wrapper, SpecConstr, instance-method, or
    -- liberate-case clone ('$w<base>', '<caller>_$s<callee>',
    -- '<dfun>_$c<method>', '$l<base>', two-level '<loop>_<owner>_sat'
    -- anchored at verified document bases: see Note [Derived GHC worker
    -- provenance] and 'isDerivedGhcWorkerRow') only while its lane is
    -- inert: it can neither select nor route, so it scopes out exactly
    -- like an unrecorded document worker.
    -- A selectable ('UniqueAdmitted') or routing ('AmbiguousLanes') lane
    -- for a non-document worker still refuses GhostRow fail-closed: no
    -- plan may be admitted for a worker the entry document never bound.
    derivedInert full ids =
      inertLane full
        && (nestedSpelling full
          || isDerivedHofSpecRow ids full
          || isDerivedLiftedRow ids nested full
          || isDerivedGhcWorkerRow ids nested full)
    inertLane full = case nativeIdentity full of
      Nothing -> True
      Just key -> case [verdict | (cid, _, verdict) <- classified, cid == key] of
        [UniqueAdmitted _] -> False
        [AmbiguousLanes] -> False
        _ -> True
    nestedSpelling full = case nativeIdentity full of
      Just key -> case (identName key, identNs key) of
        (Just name, Just ns) -> (name, ns) `elem` nested
        _ -> False
      Nothing -> False
    checkTuple (ident,method,verdict) = do
      case [rowMethod | (rowIdent, rowMethod, _) <- nativeRows, rowIdent == ident] of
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

-- | Additive v1.11 non-tail frame selection (Goal29 production route).
-- Runs the frozen Haskell-owned sidecar projector per recorded native
-- row, over the same expected hashes and already-decoded AST the
-- legacy lanes classified. A projector refusal is not a frame
-- candidate; a projector success still re-validates the sidecar text
-- (parse, strict wrapper decode, and the exact worker/method/hash
-- binding the legacy 'checkTuple' enforces for plans) before it can
-- select. Exactly one validated frame candidate alongside a silent
-- legacy lane selects; next to any other admission it refuses with
-- the existing 'RefuseReason' language; two candidates refuse.
-- There is no fallback: validation failure is 'LaneRefused'.
data FrameDecision
  = NoFrame
  | FrameSelected WorkerIdent String
  | FrameRefused RefuseReason
  deriving (Eq, Show)

-- | Attempt the frozen frame sidecar for one recorded row. Callee
-- lookup resolves against the SAME verified record, requiring the
-- row itself to carry no parent (via 'lookupTargetBinding', exactly
-- as the tail lane).
attemptFrameSidecar :: TargetRecord -> ExpectedBindings -> Ast.AstDoc -> (Ident, MethodSpec) -> Either String String
attemptFrameSidecar record expected ast (ident, method) = do
  want <- case (identUnit ident, identModule ident, identName ident, identNs ident) of
    (Just unit, Just modul, Just name, Just ns) -> Right (WantedWorker unit modul name ns)
    _ -> Left "frame worker lacks a full qualified identity"
  projectIntNonTailCallFrameSidecar want method (expDocSha expected) (expSrcSha expected) resolve ast
  where
    resolve aid = case lookupTargetBinding record aid of
      Left err -> Left (show err)
      Right binding -> Right binding

-- | Frame decision over already-classified rows. The legacy
-- reconciliation in 'decideFromIdentities' stays authoritative for
-- record/doc agreement; this only adds the frame lane on top.
decideFrameDoc :: ExpectedBindings -> Ast.AstDoc -> TargetRecord -> [(Ident, MethodSpec, LaneVerdict)] -> FrameDecision
decideFrameDoc expected ast record classified =
  case mapM validate (targetRows record) of
    Left reason -> FrameRefused reason
    Right attempts -> case [found | Just found <- attempts] of
      [] -> NoFrame
      [(ident, sidecar)] -> select ident sidecar
      ((ident, _) : _) -> FrameRefused (RouterAmbiguous (workerOf ident))
  where
    validate (ident, method) =
      case attemptFrameSidecar record expected ast (ident, method) of
        Left _ -> Right Nothing
        Right sidecar -> case parseJson sidecar >>= decodeNonTailCallPlan of
          Left _ -> Left (LaneRefused (workerOf ident))
          Right plan
            | selected plan && member ident -> Right (Just (ident, sidecar))
            | selected plan -> Left (BadRecord (GhostRow (workerOf ident)))
            | otherwise -> Left (LaneRefused (workerOf ident))
      where
        selected plan =
          fWorker plan == workerOf ident
            && fMethod plan == MethodRef (msOwner method) (msName method)
            && fDocHash plan == expDocSha expected
            && fSrcHash plan == expSrcSha expected
        -- The frame lane selects only document workers: a validated
        -- plan for a worker the entry document never bound at top
        -- level refuses GhostRow fail-closed, mirroring the
        -- worker-selection row check. Compiler-synthesized
        -- '$hofspecN' clones of a top-level document worker (see
        -- 'isDerivedHofSpecRow'), compiler-derived '$liftedN' workers
        -- (see Note [Derived $lifted worker provenance] and
        -- 'isDerivedLiftedRow'), and GHC worker/wrapper, SpecConstr,
        -- instance-method, and liberate-case clones (see Note [Derived
        -- GHC worker provenance] and 'isDerivedGhcWorkerRow') count as
        -- document workers here, in the same inert spirit as the main
        -- decider.
        -- An unprovable membership (the identities themselves refused)
        -- keeps the legacy behavior; the main decider already refuses
        -- that input.
        member key = case docIdentities expected ast of
          Right identities ->
            let full = BindingIdentity key Nothing
                nested = nestedAstNames ast
            in full `elem` identities
              || isDerivedHofSpecRow identities full
              || isDerivedLiftedRow identities nested full
              || isDerivedGhcWorkerRow identities nested full
          Left _ -> True
    select ident sidecar =
      case [verdict | (key, _, verdict) <- classified, key == ident] of
        [OutsideNativeIR] -> FrameSelected (workerOf ident) sidecar
        _ -> FrameRefused (RouterAmbiguous (workerOf ident))
