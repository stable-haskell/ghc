-- SPDX-License-Identifier: Apache-2.0
-- | Additive whole-module body/block contract, a sidecar to the frozen
-- finished-module request v2 envelope ('ModuleRequest').
--
-- The v2 envelope carries exactly one scalar 'Plan' per planned binding
-- and therefore cannot say which plan block implements which closure
-- body, which incoming arguments and saved captures each block reads,
-- which call sites allocate or reference results, or which blocks own
-- suspended continuations. This module adds that contract WITHOUT
-- changing the v2 wire: existing 'ModuleRequest' validators and
-- bytes are untouched, and a producer emits one 'BodyContract' per
-- planned (function/caf) binding, keyed by the binding's full
-- 'LinkMetadata' identity.
--
-- The shapes are taken from the actual qualified frontend capture
-- @Main.jstg.json@ (SHA 05eb6b09..., pinned GHC 9.14 -O0 -no-link,
-- JSTG 2.2-draft): reentrant closures with int formals and a @+#@
-- primop body ('rawCallee'); updatable CAFs with empty formals whose
-- bodies apply sibling bindings, case on the result and allocate
-- 'I#' ('main_sat'); updatable CAFs applying external print/runMainIO
-- ('Main.main', ':Main.main'); constructor right-hand sides, which
-- stay 'StaticDef' rows and never take a body contract; and string
-- items, which stay address bindings plus interned literals.
-- Anything outside these observed shapes refuses here.
module ModuleBody
  ( bodySchema
  , bodyProfile
  , UpdateKind (..)
  , parseUpdateKind
  , BodyRole (..)
  , parseBodyRole
  , CallFun (..)
  , CallSite (..)
  , ConUse (..)
  , BodyBlock (..)
  , BodyContract (..)
  , encodeBodyContract
  , encodeBodyContractValue
  , parseBodyContract
  , decodeBodyContract
  , validateBodyContract
  , memberPoolSet, ctorPoolMap, checkKeys, checkKeysSet, uniqueLabelsSet, requireMemberSet
  , encodeIdentity
  , decodeIdentity
  ) where

import Control.Monad (unless)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified LinkMetadata as LM
import Jstg.Json (JVal (..), parseJson)
import PlanModel
  ( PJson (..)
  , Plan (..)
  , WorkerIdent (..)
  , asArr
  , asInt
  , asObj
  , asStr
  , decodePlan
  , encodePlanValue
  , planField
  , pDocHash
  , pSrcHash
  , pWorker
  , renderJson
  , validatePlan
  )

-- Note [B3 Body Single-Pass Validation]
-- Contract decoding used to re-scan keys with 'nub' at every level
-- and 'validateBodyContract' probed membership with linear 'elem'
-- scans over the binding\/import pools per call, capture, and
-- block: @O(N^2)@ on large modules. 'checkKeysSet' funnels every
-- key-shape check through one 'Set', and the validator builds the
-- 'memberPoolSet' once and probes it in @O(log N)@, with identical
-- refusal verdicts (See Note [B3 Native Plan Core Perf] in
-- PlanModel).

-- | Required sidecar schema value. Version 1 is the first additive
-- body contract; it must move only with consequential review, exactly
-- like the v2 envelope it accompanies.
bodySchema :: Integer
bodySchema = 1

-- | Required wire profile tag, distinct from the module envelope tag.
bodyProfile :: String
bodyProfile = "mplan-body-v1"

-- | Closure update kind, mirroring the validated JSTG @update@ field.
-- Only the two kinds observed in the qualified capture are admitted:
-- reentrant workers and updatable thunks/CAFs.
data UpdateKind = Reentrant | Updatable
  deriving (Eq, Show)

-- | Closed update vocabulary. Anything else is a producer refusal,
-- never a silent default.
parseUpdateKind :: String -> String -> Either String UpdateKind
parseUpdateKind ctx raw = case raw of
  "reentrant" -> Right Reentrant
  "updatable" -> Right Updatable
  _ -> Left (ctx ++ ": unknown update kind \"" ++ raw ++ "\"")

renderUpdateKind :: UpdateKind -> String
renderUpdateKind Reentrant = "reentrant"
renderUpdateKind Updatable = "updatable"

-- | Role of one plan block inside its contract. The entry block runs
-- first; resume blocks own suspended case continuations; shared blocks
-- are reached from more than one predecessor.
data BodyRole = EntryBlock | ResumeBlock | SharedBlock
  deriving (Eq, Show)

-- | Closed block-role vocabulary.
parseBodyRole :: String -> String -> Either String BodyRole
parseBodyRole ctx raw = case raw of
  "entry" -> Right EntryBlock
  "resume" -> Right ResumeBlock
  "shared" -> Right SharedBlock
  _ -> Left (ctx ++ ": unknown block role \"" ++ raw ++ "\"")

renderBodyRole :: BodyRole -> String
renderBodyRole EntryBlock = "entry"
renderBodyRole ResumeBlock = "resume"
renderBodyRole SharedBlock = "shared"

-- | One call or primop site inside a block. External and sibling calls
-- name a binding identity; raw primop applications name the primop.
-- The arity plus argument/result representation lists are the call
-- site's contract: the mechanical writer replays them without
-- inferring STG semantics.
data CallFun
  = CallBinding LM.Identity
  | CallPrimop String
  | CallValue LM.Identity
  deriving (Eq, Show)

-- | One call site: the callee, its arity, and the representation
-- contract of its arguments and results.
data CallSite = CallSite
  { csFun :: CallFun
  , csArity :: Int
  , csArgReps :: [String]
  , csResultReps :: [String]
  } deriving (Eq, Show)

-- | One constructor allocation or match use inside a block. The tag
-- and field representations must agree with the declared constructor
-- in the accompanying v2 request.
data ConUse = ConUse
  { cuCon :: LM.Identity
  , cuTag :: Int
  , cuFieldReps :: [String]
  } deriving (Eq, Show)

-- | One owned plan block: its label, role, replayable method plan,
-- and the call/constructor sites that block contains.
data BodyBlock = BodyBlock
  { bbLabel :: String
  , bbRole :: BodyRole
  , bbPlan :: Plan
  , bbCalls :: [CallSite]
  , bbConUses :: [ConUse]
  } deriving (Eq, Show)

-- | The complete body contract for one planned binding: the update
-- kind and cost-centre tag from the validated closure, the saved
-- free-variable identities (possibly empty, as in the observed
-- program), the entry block label, and every owned block. Document
-- and source hashes bind each embedded plan to its request, exactly
-- as the v2 envelope binds its scalar plans.
data BodyContract = BodyContract
  { bcBinding :: LM.Identity
  , bcUpdate :: UpdateKind
  , bcCcs :: String
  , bcCaptures :: [LM.Identity]
  , bcEntry :: String
  , bcBlocks :: [BodyBlock]
  , bcDocHash :: String
  , bcSrcHash :: String
  } deriving (Eq, Show)

-- | Canonical JSON text of one contract. Key order is sorted at every
-- level by construction.
encodeBodyContract :: BodyContract -> String
encodeBodyContract = renderJson . encodeBodyContractValue

-- | The contract as a JSON value, for embedding and testing.
encodeBodyContractValue :: BodyContract -> PJson
encodeBodyContractValue contract =
  PObj
    [ ("binding", encodeIdentity (bcBinding contract))
    , ("blocks", PArr (map encodeBlock (bcBlocks contract)))
    , ("body_schema", PInt bodySchema)
    , ("captures", PArr (map encodeIdentity (bcCaptures contract)))
    , ("ccs", PStr (bcCcs contract))
    , ("doc_sha256", PStr (bcDocHash contract))
    , ("entry", PStr (bcEntry contract))
    , ("profile", PStr bodyProfile)
    , ("source_sha256", PStr (bcSrcHash contract))
    , ("update", PStr (renderUpdateKind (bcUpdate contract)))
    ]

-- | Parse canonical contract text strictly.
parseBodyContract :: String -> Either String BodyContract
parseBodyContract text = parseJson text >>= decodeBodyContract

-- | Strict decoding over 'Jstg.Json' values, mirroring the manifest
-- codec: exact keys everywhere, no missing, extra or duplicated
-- keys, schema and profile constants pinned.
decodeBodyContract :: JVal -> Either String BodyContract
decodeBodyContract val = do
  kvs <- asObj "body" val
  checkKeys "body" required [] kvs
  schema <- planField "body_schema" kvs >>= asInt "body.body_schema"
  unless (schema == bodySchema) (Left ("unexpected body.body_schema: " ++ show schema))
  profile <- planField "profile" kvs >>= asStr "body.profile"
  unless (profile == bodyProfile) (Left ("unexpected body.profile: " ++ show profile))
  binding <- planField "binding" kvs >>= decodeIdentity "body.binding"
  update <- planField "update" kvs >>= asStr "body.update" >>= parseUpdateKind "body.update"
  ccs <- planField "ccs" kvs >>= reqNonempty "body.ccs"
  captures <- planField "captures" kvs >>= asArr "body.captures"
    >>= mapM (decodeIdentity "body.captures[]")
  entry <- planField "entry" kvs >>= reqNonempty "body.entry"
  blocks <- planField "blocks" kvs >>= asArr "body.blocks"
    >>= mapM (decodeBlock "body.blocks[]")
  docHash <- planField "doc_sha256" kvs >>= reqNonempty "body.doc_sha256"
  srcHash <- planField "source_sha256" kvs >>= reqNonempty "body.source_sha256"
  pure (BodyContract binding update ccs captures entry blocks docHash srcHash)
  where
    required =
      [ "binding", "blocks", "body_schema", "captures", "ccs"
      , "doc_sha256", "entry", "profile", "source_sha256", "update"
      ]

-- | Key-shape check: no duplicates, no unknowns, all required present.
checkKeys :: String -> [String] -> [String] -> [(String, JVal)] -> Either String ()
checkKeys ctx required optional kvs = checkKeysSet ctx required optional kvs

-- | Key-shape check over one 'Set': @O(N log N)@ with the same
-- first-missing \/ first-unknown diagnostics as the old scan
-- (See Note [B3 Body Single-Pass Validation]).
checkKeysSet :: String -> [String] -> [String] -> [(String, JVal)] -> Either String ()
checkKeysSet ctx required optional kvs = do
  let keys = map fst kvs
      keySet = Set.fromList keys
  unless (Set.size keySet == length keys) (Left (ctx ++ ": duplicated key"))
  case filter (`Set.notMember` keySet) required of
    (missing : _) -> Left (ctx ++ ": missing key \"" ++ missing ++ "\"")
    [] -> Right ()
  let allowed = Set.fromList (required ++ optional)
  case filter (`Set.notMember` allowed) keys of
    (bad : _) -> Left (ctx ++ ": unknown key \"" ++ bad ++ "\"")
    [] -> Right ()

reqNonempty :: String -> JVal -> Either String String
reqNonempty ctx val = do
  text <- asStr ctx val
  unless (not (null text)) (Left ("empty string at " ++ ctx))
  pure text

-- | Full seven-field identity codec, mirroring the v2 envelope table
-- meanings (@ord@/@parent@ optional, key order sorted).
encodeIdentity :: LM.Identity -> PJson
encodeIdentity ident =
  PObj
    ( [ ("entity", PStr (LM.identEntity ident))
      , ("module", PStr (LM.identModule ident))
      , ("name", PStr (LM.identName ident))
      , ("ns", PStr (LM.identNs ident))
      ]
        ++ maybeField "ord" (fmap (PInt . toInteger) (LM.identOrd ident))
        ++ maybeField "parent" (fmap PStr (LM.identParent ident))
        ++ [("unit", PStr (LM.identUnit ident))]
    )

decodeIdentity :: String -> JVal -> Either String LM.Identity
decodeIdentity ctx val = do
  kvs <- asObj ctx val
  checkKeys ctx ["entity", "module", "name", "ns", "unit"] ["ord", "parent"] kvs
  entity <- planField "entity" kvs >>= reqNonempty (ctx ++ ".entity")
  modul <- planField "module" kvs >>= reqNonempty (ctx ++ ".module")
  name <- planField "name" kvs >>= reqNonempty (ctx ++ ".name")
  ns <- planField "ns" kvs >>= reqNonempty (ctx ++ ".ns")
  unit <- planField "unit" kvs >>= reqNonempty (ctx ++ ".unit")
  ordVal <- case lookup "ord" kvs of
    Nothing -> pure Nothing
    Just _ -> Just <$> (planField "ord" kvs >>= asInt (ctx ++ ".ord") >>= checkWord32 (ctx ++ ".ord"))
  parentVal <- case lookup "parent" kvs of
    Nothing -> pure Nothing
    Just _ -> Just <$> (planField "parent" kvs >>= asStr (ctx ++ ".parent"))
  pure (LM.Identity entity unit modul name ns (fmap fromInteger ordVal) parentVal)

-- | Manifest word-32 number domain for @ord@, @tag@ and @arity@.
checkWord32 :: String -> Integer -> Either String Integer
checkWord32 ctx n
  | 0 <= n && n <= 2147483647 = Right n
  | otherwise = Left ("out-of-range manifest number at " ++ ctx ++ ": " ++ show n)

maybeField :: String -> Maybe PJson -> [(String, PJson)]
maybeField _ Nothing = []
maybeField key (Just value) = [(key, value)]

encodeBlock :: BodyBlock -> PJson
encodeBlock block =
  PObj
    [ ("calls", PArr (map encodeCall (bbCalls block)))
    , ("con_uses", PArr (map encodeConUse (bbConUses block)))
    , ("label", PStr (bbLabel block))
    , ("plan", encodePlanValue (bbPlan block))
    , ("role", PStr (renderBodyRole (bbRole block)))
    ]

decodeBlock :: String -> JVal -> Either String BodyBlock
decodeBlock ctx val = do
  kvs <- asObj ctx val
  checkKeys ctx ["calls", "con_uses", "label", "plan", "role"] [] kvs
  calls <- planField "calls" kvs >>= asArr (ctx ++ ".calls")
    >>= mapM (decodeCall (ctx ++ ".calls[]"))
  conUses <- planField "con_uses" kvs >>= asArr (ctx ++ ".con_uses")
    >>= mapM (decodeConUse (ctx ++ ".con_uses[]"))
  label <- planField "label" kvs >>= reqNonempty (ctx ++ ".label")
  plan <- planField "plan" kvs >>= decodePlan
  role <- planField "role" kvs >>= asStr (ctx ++ ".role") >>= parseBodyRole (ctx ++ ".role")
  pure (BodyBlock label role plan calls conUses)

-- Key order is code-point sorted at every level, as the canonical
-- manifest codec requires (@arg_reps@ sorts before @arity@: @g@ < @i@).
encodeCall :: CallSite -> PJson
encodeCall call = PObj $ case csFun call of
  CallBinding ident ->
    [ ("arg_reps", PArr (map PStr (csArgReps call)))
    , ("arity", PInt (toInteger (csArity call)))
    , ("callee", encodeIdentity ident)
    , ("kind", PStr "binding")
    , ("result_reps", PArr (map PStr (csResultReps call)))
    ]
  CallValue ident ->
    [ ("arg_reps", PArr (map PStr (csArgReps call)))
    , ("arity", PInt (toInteger (csArity call)))
    , ("callee", encodeIdentity ident)
    , ("kind", PStr "value")
    , ("result_reps", PArr (map PStr (csResultReps call)))
    ]
  CallPrimop name ->
    [ ("arg_reps", PArr (map PStr (csArgReps call)))
    , ("arity", PInt (toInteger (csArity call)))
    , ("kind", PStr "primop")
    , ("primop", PStr name)
    , ("result_reps", PArr (map PStr (csResultReps call)))
    ]

decodeCall :: String -> JVal -> Either String CallSite
decodeCall ctx val = do
  kvs <- asObj ctx val
  kind <- planField "kind" kvs >>= asStr (ctx ++ ".kind")
  fun <- case kind of
    "binding" -> do
      checkKeys ctx ["arity", "arg_reps", "callee", "kind", "result_reps"] [] kvs
      CallBinding <$> (planField "callee" kvs >>= decodeIdentity (ctx ++ ".callee"))
    "value" -> do
      checkKeys ctx ["arity", "arg_reps", "callee", "kind", "result_reps"] [] kvs
      CallValue <$> (planField "callee" kvs >>= decodeIdentity (ctx ++ ".callee"))
    "primop" -> do
      checkKeys ctx ["arity", "arg_reps", "kind", "primop", "result_reps"] [] kvs
      CallPrimop <$> (planField "primop" kvs >>= reqNonempty (ctx ++ ".primop"))
    _ -> Left (ctx ++ ": unknown call kind \"" ++ kind ++ "\"")
  arity <- planField "arity" kvs >>= asInt (ctx ++ ".arity") >>= checkWord32 (ctx ++ ".arity")
  argReps <- planField "arg_reps" kvs >>= asArr (ctx ++ ".arg_reps")
    >>= mapM (reqNonempty (ctx ++ ".arg_reps[]"))
  resultReps <- planField "result_reps" kvs >>= asArr (ctx ++ ".result_reps")
    >>= mapM (reqNonempty (ctx ++ ".result_reps[]"))
  pure (CallSite fun (fromInteger arity) argReps resultReps)

encodeConUse :: ConUse -> PJson
encodeConUse use =
  PObj
    [ ("con", encodeIdentity (cuCon use))
    , ("field_reps", PArr (map PStr (cuFieldReps use)))
    , ("tag", PInt (toInteger (cuTag use)))
    ]

decodeConUse :: String -> JVal -> Either String ConUse
decodeConUse ctx val = do
  kvs <- asObj ctx val
  checkKeys ctx ["con", "field_reps", "tag"] [] kvs
  con <- planField "con" kvs >>= decodeIdentity (ctx ++ ".con")
  fieldReps <- planField "field_reps" kvs >>= asArr (ctx ++ ".field_reps")
    >>= mapM (reqNonempty (ctx ++ ".field_reps[]"))
  tag <- planField "tag" kvs >>= asInt (ctx ++ ".tag") >>= checkWord32 (ctx ++ ".tag")
  pure (ConUse con (fromInteger tag) fieldReps)

-- | Structural validation against the accompanying v2 request tables:
-- the binding pool holds every identity the contract may name, the
-- import pool holds externals, and the constructor list carries the
-- declared tags and field representations each 'ConUse' must match.
-- The contract never invents a binding, import or constructor.
-- | Membership pool over the canonical identity key: one 'Set'
-- construction serves every call\/capture\/binding probe in the
-- contract (See Note [B3 Body Single-Pass Validation]).
memberPoolSet :: [LM.Identity] -> Set.Set String
memberPoolSet = Set.fromList . map LM.identityKey

-- | Constructor pool keyed by constructor identity: one 'Map'
-- construction serves every 'ConUse' probe. First declaration wins,
-- exactly like the old list scan
-- (See Note [B3 Body Single-Pass Validation]).
ctorPoolMap :: [LM.Constructor] -> Map.Map String LM.Constructor
ctorPoolMap ctors =
  Map.fromListWith (\_ old -> old) [(LM.identityKey (LM.ctorId ctor), ctor) | ctor <- ctors]

validateBodyContract :: [LM.Identity] -> [LM.Identity] -> [LM.Constructor] -> BodyContract -> Either String ()
validateBodyContract providedIds importIds ctors contract = do
  let ctx = "body(" ++ LM.prettyIdentity (bcBinding contract) ++ ")"
      providedSet = memberPoolSet providedIds
      bothSet = Set.union providedSet (memberPoolSet importIds)
      ctorMap = ctorPoolMap ctors
      blockLabels = Set.fromList (map bbLabel (bcBlocks contract))
  unless (Set.member (LM.identityKey (bcBinding contract)) providedSet)
    (Left ("unresolved contract binding at " ++ ctx))
  unless (not (null (bcCcs contract))) (Left (ctx ++ ": empty ccs tag"))
  unless (not (null (bcDocHash contract))) (Left (ctx ++ ": empty doc_sha256"))
  unless (not (null (bcSrcHash contract))) (Left (ctx ++ ": empty source_sha256"))
  unless (not (null (bcBlocks contract))) (Left (ctx ++ ": no blocks"))
  uniqueLabelsSet ctx (map bbLabel (bcBlocks contract))
  unless (Set.member (bcEntry contract) blockLabels)
    (Left (ctx ++ ": entry block \"" ++ bcEntry contract ++ "\" is not an owned block"))
  mapM_ (validateBlock ctx (bcBinding contract) (bcDocHash contract) (bcSrcHash contract) providedSet bothSet ctorMap) (bcBlocks contract)
  mapM_ (requireMemberSet (ctx ++ ".captures") bothSet) (bcCaptures contract)

-- | One block agrees with the contract binding: the embedded plan
-- worker carries the contract binding identity (unit, module, name,
-- namespace) and the plan hashes bind to the contract document, then
-- the plan itself validates, its calls resolve, and its constructor
-- uses match the declared constructors.
validateBlock :: String -> LM.Identity -> String -> String -> Set.Set String -> Set.Set String -> Map.Map String LM.Constructor -> BodyBlock -> Either String ()
validateBlock ctx binding docHash srcHash providedSet bothSet ctorMap block = do
  let bctx = ctx ++ ".block(" ++ bbLabel block ++ ")"
  unless (not (null (bbLabel block))) (Left (bctx ++ ": empty block label"))
  let worker = pWorker (bbPlan block)
  unless (wUnit worker == LM.identUnit binding
    && wModule worker == LM.identModule binding
    && wName worker == LM.identName binding
    && wNs worker == LM.identNs binding)
    (Left (bctx ++ ": block plan worker disagrees with the contract binding"))
  unless (pDocHash (bbPlan block) == docHash && pSrcHash (bbPlan block) == srcHash)
    (Left (bctx ++ ": block plan hashes differ from the contract"))
  validatePlan (bbPlan block)
  mapM_ (validateCall bctx providedSet bothSet) (bbCalls block)
  mapM_ (validateConUse bctx ctorMap) (bbConUses block)

-- | A call site resolves: binding callees to provided bindings or
-- imports, primop names to a non-empty operator spelling. Arity is a
-- manifest word-32 number; representation lists are pinned non-empty.
validateCall :: String -> Set.Set String -> Set.Set String -> CallSite -> Either String ()
validateCall ctx providedSet bothSet call = do
  let cctx = ctx ++ ".call"
  case csFun call of
    CallBinding ident ->
      unless (Set.member (LM.identityKey ident) bothSet)
        (Left ("unresolved call binding at " ++ cctx ++ ": " ++ LM.prettyIdentity ident))
    CallValue ident -> do
      unless (LM.identEntity ident == "binding" && LM.identNs ident == "v"
          && Set.member (LM.identityKey ident) providedSet && csArity call > 0
          && length (csArgReps call) == csArity call)
        (Left (cctx ++ ": invalid generic binding-value application"))
    CallPrimop name ->
      unless (not (null name)) (Left (cctx ++ ": empty primop name"))
  unless (0 <= csArity call && toInteger (csArity call) <= 2147483647)
    (Left (cctx ++ ": out-of-range arity"))
  mapM_ (requireNonempty (cctx ++ ".arg_reps[]")) (csArgReps call)
  mapM_ (requireNonempty (cctx ++ ".result_reps[]")) (csResultReps call)

-- | A constructor use matches one declared constructor exactly: tag
-- and field representations agree, so the writer replays the layout
-- instead of inferring it.
validateConUse :: String -> Map.Map String LM.Constructor -> ConUse -> Either String ()
validateConUse ctx ctorMap use =
  case Map.lookup (LM.identityKey (cuCon use)) ctorMap of
    Nothing -> Left ("unresolved constructor use at " ++ ctx ++ ": " ++ LM.prettyIdentity (cuCon use))
    Just ctor -> do
      unless (fromInteger (toInteger (LM.ctorTag ctor)) == cuTag use)
        (Left (ctx ++ ": constructor tag disagrees with the declaration"))
      unless (LM.ctorFieldReps ctor == cuFieldReps use)
        (Left (ctx ++ ": constructor field reps disagree with the declaration"))

-- | Label uniqueness over one 'Set': @O(N log N)@
-- (See Note [B3 Body Single-Pass Validation]).
uniqueLabelsSet :: String -> [String] -> Either String ()
uniqueLabelsSet ctx labels = do
  unless (all (not . null) labels) (Left (ctx ++ ": empty block label"))
  unless (Set.size (Set.fromList labels) == length labels) (Left (ctx ++ ": duplicated block label"))

-- | Pool membership over the prebuilt key 'Set'
-- (See Note [B3 Body Single-Pass Validation]).
requireMemberSet :: String -> Set.Set String -> LM.Identity -> Either String ()
requireMemberSet ctx pool ident =
  unless (Set.member (LM.identityKey ident) pool)
    (Left ("unresolved reference at " ++ ctx ++ ": " ++ LM.prettyIdentity ident))

requireNonempty :: String -> String -> Either String ()
requireNonempty ctx text =
  unless (not (null text)) (Left ("empty string at " ++ ctx))
