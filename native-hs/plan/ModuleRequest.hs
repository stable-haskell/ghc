-- SPDX-License-Identifier: Apache-2.0
-- | Finished-module emission request v2: the Haskell-owned whole-module
-- contract consumed by the mechanical Java ClassFile API writer.
--
-- A request covers exactly ONE module completely (@coverage@ is always
-- @"full"@; anything else refuses at decode). Every supported binding
-- ships as a complete 'Plan' in the exact 'PlanModel' wire shape, so the
-- Java side replays each binding with the existing single-plan consumer
-- and emits only fixed CodeABI constructor/run/info boilerplate plus the
-- explicit tables below — except closed REF\/VOID tail bodies (GOAL29
-- decision d911), which ride an explicit AST-derived 'RefBodyAlt'
-- instead of a scalar plan: the alternative carries the validated
-- placement facts, and lowering plus assembly re-derive the exact
-- 'FinishedMethod' from the same source and compare. Java must never
-- infer STG semantics, call the reader/admission/codegen, or use opaque
-- callbacks to fill gaps: a missing table entry or an uncovered worker
-- refuses here first.
--
-- Identity, import, static, constructor and literal table meanings are
-- exactly 'LinkMetadata''s (seven-field identities with @ord@/@parent@,
-- per-kind binding keys, import arity plus representation lists,
-- constructor tags plus field representations, static definitions with
-- constructor payload arguments). The wire below mirrors the manifest
-- key shapes so the Java side reuses its manifest field readers; the
-- request envelope, per-binding bodies, inventory agreement and
-- refusal accounting are new.
--
-- The normatives are docs/adr/0030-module-request-v1.md (this envelope)
-- and docs/adr/0026-whole-method-plan-v1.md (each binding body).
module ModuleRequest
  ( moduleSchema
  , moduleProfile
  , moduleCoverage
  , word32Max
  , BodyInfo (..)
  , ModuleBinding (..)
  , ProgramEntry (..)
  , RefBodyAlt (..)
  , CaseResume (..)
  , crSavedW
  , crIncomingW
  , LifecycleClaim (..)
  , LifecycleLevel (..)
  , bodyAltLifecycleClaim
  , bodyAltLexicalInfos
  , bodyAltLocalFunctionInfos
  , bodyAltAlgebraicInfos
  , encodeIdentity, decodeIdentity
  , bodyAltLiteralUses
  , bodyAltPrivateInfos
  , encodePrivateInfo
  , bodyAltResumes
  , RefusedBinding (..)
  , LiteralEntry (..)
  , ModuleRequest (..)
  , encodeModuleRequest
  , encodeModuleRequestValue
  , parseModuleRequest
  , decodeModuleRequest
  , validateModuleRequest
  , validateSourceModuleRequest
  , validateSourceStaticDefinitions
  , validateBodyAlt
  , uniqueKeysSet, poolSet, requireMemberSet, hasNoDupsOn, proofFieldMap
  , validateStaticArgSets
  ) where

import Control.Monad (unless)
import Data.Char (isHexDigit)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import FinishedMethod (InfoKind (..))
import Jstg.Json (JVal (..), parseJson)
import Jstg.Ast (AstDoc, AstIdent (..), Entity (BindingEntity))
import ModuleLexicalInfo
import Data.Maybe (isNothing)
import ModuleLocalFunctionInfo
  ( LocalFunctionInfo (..), decodeLocalFunctionInfo, deriveLexicalInfosWithMembers
  , encodeLocalFunctionInfo, validateLocalFunctionInfoRows
  )
import ModuleAlgebraicInfo
import ModuleLexicalThunkPlan (analyzeLexicalThunkPlan, docLocalFunctionGroups)
import ModulePrivateInfo (PrivateInfo (..), sourcePrivateInfos)
import StaticImportSource
import qualified LinkMetadata as LM
import PlanModel
  ( MethodRef (..)
  , PJson (..)
  , Plan (..)
  , WorkerIdent (..)
  , asArr
  , asInt
  , asObj
  , asStr
  , decodePlan
  , encodePlanValue
  , planField
  , renderJson
  , validatePlan
  )

-- Note [B3 Request Key Sets]
-- Request decoding used to re-scan keys with 'nub' plus linear
-- 'notElem' filters at every object level: @O(N^2)@ on large
-- requests. 'checkKeysSet' funnels every key-shape check through
-- one 'Set', preserving the first-missing \/ first-unknown
-- diagnostics exactly (See Note [B3 Native Plan Core Perf] in
-- PlanModel).

-- | Required @module_schema@ value. Version 1 lacked full identities,
-- inventory agreement, refusal accounting and typed tables; version 2
-- is the corrected contract; version 3 adds the closed REF\/VOID
-- body-alternative track (GOAL29 decision d911): requests carrying
-- body alternatives refuse older readers at the schema gate, and old
-- wires without the required @body_alts@ key refuse here.
moduleSchema :: Integer
moduleSchema = 3

-- | Required wire profile tag.
moduleProfile :: String
moduleProfile = "mplan-module-v2"

-- | Required coverage marker. Only whole-module requests exist in v2:
-- the inventory must agree and both refusal lists must be empty.
moduleCoverage :: String
moduleCoverage = "full"

-- | Largest manifest-domain number: @ord@, @tag@, @arity@ and @label@
-- mirror the manifest @JNum@ domain.
word32Max :: Integer
word32Max = 2147483647

-- | Lowered body metadata carried alongside a planned binding. The
-- descriptor names the info-table entry, formals are the formal
-- parameter representation spellings, captures are the saved
-- free-variable identities, and the resume owner is present exactly
-- for suspending bodies.
data BodyInfo = BodyInfo
  { biDescriptor :: String
  , biFormals :: [String]
  , biCaptures :: [LM.Identity]
  , biResume :: Maybe LM.Identity
  } deriving (Eq, Show)

-- | One module binding. The identity is full (including @ord@/@parent@)
-- and must agree with the embedded plan's worker on unit, module, name
-- and namespace; the plan's document and source hashes must equal the
-- request's. @mbBody@/'mbInfo' are present exactly for planned kinds
-- (function, caf, static); @mbBytes@ exactly for addresses;
-- @mbRefusal@ exactly for refused bindings.
data ModuleBinding = ModuleBinding
  { mbId :: LM.Identity
  , mbKind :: LM.BindingKind
  , mbLabel :: Maybe Integer
  , mbArity :: Maybe Integer
  , mbArgReps :: Maybe [String]
  , mbResultReps :: Maybe [String]
  , mbBytes :: Maybe String
  , mbRefusal :: Maybe String
  , mbRefs :: [LM.Identity]
  , mbBody :: Maybe Plan
  , mbInfo :: Maybe BodyInfo
  } deriving (Eq, Show)

-- | Compiler-recorded whole-program entry, separate from per-module
-- block entries. Libraries omit it. When present it is the exact
-- recorded identity (ordinarily @:Main.main@) plus its declaring
-- module; the worker must resolve to an emitted binding.
data ProgramEntry = ProgramEntry
  { peWorker :: LM.Identity
  , peDeclaringModule :: String
  } deriving (Eq, Show)

-- | An explicitly refused binding with its reason. Version 2 requires
-- both refusal lists to be empty under @"full"@ coverage: the fields
-- exist so a producer can account for gaps on the wire instead of
-- silently omitting them, but a full request carries none.
data RefusedBinding = RefusedBinding
  { rbId :: LM.Identity
  , rbReason :: String
  } deriving (Eq, Show)

-- | One interned literal. @litLabel@ is the literal's identity ref,
-- resolved by static-argument labels; @litKind@ is one of @string@,
-- @number@, @char@, @addr@, @float-bits@, @double-bits@ or @label@.
-- The value may be empty: an empty string literal is valid.
data LiteralEntry = LiteralEntry
  { litLabel :: String
  , litKind :: String
  , litValue :: String
  } deriving (Eq, Show)

-- | One AST-derived body alternative for a closed REF\/VOID tail body
-- (GOAL29 decision d911): the exact validated placement facts the
-- lowering and assembly re-derive the 'FinishedMethod' against. The
-- identity, label, kind, arity and infos-table index agree with the
-- binding row and the one module-global allocator (the infos index is
-- the label, matching the scalar assembly index rule); refs are every
-- global the tail spine mentions (direct callee, owned-function
-- operands and captures) so reachability never loses a live edge;
-- formal and result spells replay the validated closure. The helper
-- agrees every fact against the validated AST before minting a
-- method, so a forged alternative refuses at lowering, never emits.
-- 'RefCaseBodyAlt' adds an explicit nonempty @resumes@ list. Its labels
-- and lane counts are claims only: the full source re-derives the exact
-- entry/resume method set and saved-reference liveness. The legacy
-- constructor and wire remain unchanged.
data RefBodyAlt = RefBodyAlt
  { rbaIdent :: LM.Identity
  , rbaLabel :: Integer
  , rbaKind :: InfoKind
  , rbaArity :: Int
  , rbaInfoIndex :: Int
  , rbaRefs :: [LM.Identity]
  , rbaCaptures :: [LM.Identity]
  , rbaArgSpells :: [String]
  , rbaResultReps :: [String]
  }
  | RefCaseBodyAlt
  { rbaIdent :: LM.Identity
  , rbaLabel :: Integer
  , rbaKind :: InfoKind
  , rbaArity :: Int
  , rbaInfoIndex :: Int
  , rbaRefs :: [LM.Identity]
  , rbaCaptures :: [LM.Identity]
  , rbaArgSpells :: [String]
  , rbaResultReps :: [String]
  , rbaResumes :: [CaseResume]
  }
  | RefLetBodyAlt
  { rbaIdent :: LM.Identity
  , rbaLabel :: Integer
  , rbaKind :: InfoKind
  , rbaArity :: Int
  , rbaInfoIndex :: Int
  , rbaRefs :: [LM.Identity]
  , rbaCaptures :: [LM.Identity]
  , rbaArgSpells :: [String]
  , rbaResultReps :: [String]
  , rbaPrivateInfos :: [PrivateInfo]
  }
  | RefLexicalBodyAlt
  { rbaIdent :: LM.Identity
  , rbaLabel :: Integer
  , rbaKind :: InfoKind
  , rbaArity :: Int
  , rbaInfoIndex :: Int
  , rbaRefs :: [LM.Identity]
  , rbaCaptures :: [LM.Identity]
  , rbaArgSpells :: [String]
  , rbaResultReps :: [String]
  , rbaLexicalInfos :: [LexicalInfo]
  , rbaLocalFunctionInfos :: [LocalFunctionInfo]
  , rbaLiteralUses :: [LiteralUse]
  }
  | RefAlgebraicBodyAlt
  { rbaIdent :: LM.Identity
  , rbaLabel :: Integer
  , rbaKind :: InfoKind
  , rbaArity :: Int
  , rbaInfoIndex :: Int
  , rbaRefs :: [LM.Identity]
  , rbaCaptures :: [LM.Identity]
  , rbaArgSpells :: [String]
  , rbaResultReps :: [String]
  , rbaAlgebraicInfos :: [AlgebraicInfo]
  }
  | RefLifecycleBodyAlt
  { rbaIdent :: LM.Identity
  , rbaLabel :: Integer
  , rbaKind :: InfoKind
  , rbaArity :: Int
  , rbaInfoIndex :: Int
  , rbaRefs :: [LM.Identity]
  , rbaCaptures :: [LM.Identity]
  , rbaArgSpells :: [String]
  , rbaResultReps :: [String]
  , rbaLifecycle :: LifecycleClaim
  } deriving (Eq, Show)


data CaseResume = CaseResume
  { crLabel :: Integer, crIncomingR :: Int, crSavedR :: Int }
  | CaseWordResume { crLabel :: Integer, crIncomingR :: Int, crSavedR :: Int, crWordCount :: Int }
  | CaseWordResultResume { crLabel :: Integer, crIncomingR :: Int, crSavedR :: Int, crResultWords :: Int }
  deriving (Eq, Show)

-- | One verified lifecycle chain level as carried by the ByteArray
-- family body alternative: the primop name (a closed-set key, never
-- a dispatcher), its arity, its result representation spellings and
-- its alternative class (@solo@ for @MkSolo#@, @unit@ for @(##)@,
-- @default@ for pure primitive-typed levels). The lowering
-- re-derives every level from the validated document and agrees it
-- against these claims before minting a method; a forged claim
-- refuses at lowering, never emits.
data LifecycleLevel = LifecycleLevel
  { llPrim :: String
  , llArity :: Int
  , llResultReps :: [String]
  , llAlt :: String
  } deriving (Eq, Show)

-- | The ByteArray lifecycle claim: the per-level rows in source
-- order plus the terminal tag. The only admitted terminal is the
-- recognized let-no-escape fingerprint join
-- (@fingerprint-join-blocked@); anything else refuses at lowering.
data LifecycleClaim = LifecycleClaim
  { lcLevels :: [LifecycleLevel]
  , lcTerminal :: String
  } deriving (Eq, Show)

crSavedW :: CaseResume -> Int
crSavedW CaseResume{} = 0
crSavedW CaseWordResume{crWordCount=n} = n
crSavedW CaseWordResultResume{} = 0

crIncomingW :: CaseResume -> Int
crIncomingW CaseWordResultResume{crResultWords=n} = n
crIncomingW _ = 0

bodyAltResumes :: RefBodyAlt -> [CaseResume]
bodyAltResumes RefBodyAlt{} = []
bodyAltResumes RefLetBodyAlt{} = []
bodyAltResumes RefLexicalBodyAlt{} = []
bodyAltResumes RefAlgebraicBodyAlt{} = []
bodyAltResumes RefLifecycleBodyAlt{} = []
bodyAltResumes RefCaseBodyAlt{rbaResumes = rs} = rs

bodyAltLifecycleClaim :: RefBodyAlt -> Maybe LifecycleClaim
bodyAltLifecycleClaim RefLifecycleBodyAlt{rbaLifecycle = claim} = Just claim
bodyAltLifecycleClaim _ = Nothing

bodyAltAlgebraicInfos :: RefBodyAlt -> [AlgebraicInfo]
bodyAltAlgebraicInfos RefAlgebraicBodyAlt{rbaAlgebraicInfos=rows}=rows
bodyAltAlgebraicInfos _=[]

bodyAltLexicalInfos :: RefBodyAlt -> [LexicalInfo]
bodyAltLexicalInfos RefLexicalBodyAlt{rbaLexicalInfos=rows}=rows
bodyAltLexicalInfos _=[]
bodyAltLocalFunctionInfos :: RefBodyAlt -> [LocalFunctionInfo]
bodyAltLocalFunctionInfos RefLexicalBodyAlt{rbaLocalFunctionInfos=rows}=rows
bodyAltLocalFunctionInfos _=[]
bodyAltLiteralUses :: RefBodyAlt -> [LiteralUse]
bodyAltLiteralUses RefLexicalBodyAlt{rbaLiteralUses=rows}=rows
bodyAltLiteralUses _=[]

bodyAltPrivateInfos :: RefBodyAlt -> [PrivateInfo]
bodyAltPrivateInfos RefLetBodyAlt{rbaPrivateInfos=rows}=rows
bodyAltPrivateInfos _=[]

-- | Finished whole-module request. @mrBlockEntries@ are the module's
-- exported roots and must resolve to bindings; @mrInventory@ is the
-- validated JSTG top-level binding inventory and must be covered by
-- bindings and statics (callable imports are external and never
-- inventoried, and constructors are covered at their use sites
-- instead). Imported values used as REF operands ride static rows and
-- join the inventory through those rows: the rows are the coverage,
-- never the import table.
-- @mrBodyAlts@ declares the closed REF\/VOID body alternatives: a
-- planned-kind binding carries either an embedded scalar plan or
-- exactly one alternative, never neither and never both invented.
data ModuleRequest = ModuleRequest
  { mrUnit :: String
  , mrModule :: String
  , mrDocHash :: String
  , mrSrcHash :: String
  , mrBlockEntries :: [LM.Identity]
  , mrProgramEntry :: Maybe ProgramEntry
  , mrImports :: [LM.Import]
  , mrStatics :: [LM.StaticEntry]
  , mrStaticDefs :: [LM.StaticDef]
  , mrConstructors :: [LM.Constructor]
  , mrLiterals :: [LiteralEntry]
  , mrBindings :: [ModuleBinding]
  , mrInventory :: [LM.Identity]
  , mrRefusedBindings :: [RefusedBinding]
  , mrRefusedRefs :: [LM.Identity]
  , mrBodyAlts :: [RefBodyAlt]
  } deriving (Eq, Show)

-- | Canonical JSON text of the whole request. Key order is sorted at
-- every level by construction. The request must validate first:
-- missing fields for the binding kind are programmer errors, not
-- refusals, at this boundary.
encodeModuleRequest :: ModuleRequest -> String
encodeModuleRequest = renderJson . encodeModuleRequestValue

-- | The whole request as a JSON value, for embedding and testing.
-- Rendering and key order are exactly 'encodeModuleRequest'.
encodeModuleRequestValue :: ModuleRequest -> PJson
encodeModuleRequestValue r =
  PObj
    ( [ ("bindings", PArr (map encodeBinding (mrBindings r)))
      , ("block_entries", PArr (map encodeIdentity (mrBlockEntries r)))
      , ("body_alts", PArr (map encodeRefBodyAlt (mrBodyAlts r)))
      , ("constructors", PArr (map encodeConstructor (mrConstructors r)))
      , ("coverage", PStr moduleCoverage)
      , ("doc_sha256", PStr (mrDocHash r))
      , ("imports", PArr (map encodeImport (mrImports r)))
      , ("inventory", PArr (map encodeIdentity (mrInventory r)))
      , ("literals", PArr (map encodeLiteral (mrLiterals r)))
      , ("module", PStr (mrModule r))
      , ("module_schema", PInt moduleSchema)
      , ("profile", PStr moduleProfile)
      ]
        -- Optional entries are omitted when absent, mirroring the manifest
        -- codec: no nulls on the wire. Key order stays sorted.
        ++ maybeField "program_entry" (fmap encodeProgramEntry (mrProgramEntry r))
        ++ [ ("refused_bindings", PArr (map encodeRefused (mrRefusedBindings r)))
           , ("refused_refs", PArr (map encodeIdentity (mrRefusedRefs r)))
           , ("source_sha256", PStr (mrSrcHash r))
           , ("static_defs", PArr (map encodeStaticDef (mrStaticDefs r)))
           , ("statics", PArr (map encodeStatic (mrStatics r)))
           , ("unit", PStr (mrUnit r))
           ]
    )

-- | Parse canonical request text strictly.
parseModuleRequest :: String -> Either String ModuleRequest
parseModuleRequest text = parseJson text >>= decodeModuleRequest

-- | Strict decoding: exact keys everywhere, no extras. Coverage must be
-- @"full"@ and the schema/profile constants must match.
decodeModuleRequest :: JVal -> Either String ModuleRequest
decodeModuleRequest val = do
  kvs <- asObj "request" val
  checkKeys "request" required optional kvs
  schema <- planField "module_schema" kvs >>= asInt "request.module_schema"
  unlessEq "request.module_schema" schema moduleSchema
  profile <- planField "profile" kvs >>= asStr "request.profile"
  unlessEq "request.profile" profile moduleProfile
  coverage <- planField "coverage" kvs >>= asStr "request.coverage"
  unlessEq "request.coverage" coverage moduleCoverage
  unit <- planField "unit" kvs >>= reqNonempty "request.unit"
  modul <- planField "module" kvs >>= reqNonempty "request.module"
  docHash <- planField "doc_sha256" kvs >>= reqNonempty "request.doc_sha256"
  srcHash <- planField "source_sha256" kvs >>= reqNonempty "request.source_sha256"
  blockEntries <- planField "block_entries" kvs >>= asArr "request.block_entries"
    >>= mapM (decodeIdentity "request.block_entries[]")
  programEntry <- case lookup "program_entry" kvs of
    Nothing -> pure Nothing
    Just entryVal -> Just <$> decodeProgramEntry "request.program_entry" entryVal
  imports <- planField "imports" kvs >>= asArr "request.imports"
    >>= mapM (decodeImport "request.imports[]")
  statics <- planField "statics" kvs >>= asArr "request.statics"
    >>= mapM (decodeStaticRow "request.statics[]")
  staticDefs <- planField "static_defs" kvs >>= asArr "request.static_defs"
    >>= mapM (decodeStaticDef "request.static_defs[]")
  constructors <- planField "constructors" kvs >>= asArr "request.constructors"
    >>= mapM (decodeConstructor "request.constructors[]")
  literals <- planField "literals" kvs >>= asArr "request.literals"
    >>= mapM (decodeLiteral "request.literals[]")
  bindings <- planField "bindings" kvs >>= asArr "request.bindings"
    >>= mapM (decodeBinding "request.bindings[]")
  inventory <- planField "inventory" kvs >>= asArr "request.inventory"
    >>= mapM (decodeIdentity "request.inventory[]")
  refusedBindings <- planField "refused_bindings" kvs >>= asArr "request.refused_bindings"
    >>= mapM (decodeRefused "request.refused_bindings[]")
  refusedRefs <- planField "refused_refs" kvs >>= asArr "request.refused_refs"
    >>= mapM (decodeIdentity "request.refused_refs[]")
  bodyAlts <- planField "body_alts" kvs >>= asArr "request.body_alts"
    >>= mapM (decodeRefBodyAlt "request.body_alts[]")
  pure (ModuleRequest unit modul docHash srcHash blockEntries programEntry
    imports statics staticDefs constructors literals bindings inventory
    refusedBindings refusedRefs bodyAlts)
  where
    required =
      [ "bindings", "block_entries", "body_alts", "constructors", "coverage"
      , "doc_sha256", "imports", "inventory", "literals", "module"
      , "module_schema", "profile", "refused_bindings", "refused_refs"
      , "source_sha256", "static_defs", "statics", "unit"
      ]
    optional = ["program_entry"]

-- | Key-shape check with required and optional keys: no duplicates, no
-- unknowns, all required present.
checkKeys :: String -> [String] -> [String] -> [(String, JVal)] -> Either String ()
checkKeys ctx required optional kvs = checkKeysSet ctx required optional kvs

-- | Key-shape check over one 'Set': @O(N log N)@ with the same
-- first-unknown \/ first-missing diagnostics as the old scan
-- (See Note [B3 Request Key Sets]).
checkKeysSet :: String -> [String] -> [String] -> [(String, JVal)] -> Either String ()
checkKeysSet ctx required optional kvs = do
  let keys = map fst kvs
      keySet = Set.fromList keys
  unless (Set.size keySet == length keys) (Left (ctx ++ ": duplicated key"))
  let allowed = Set.fromList (required ++ optional)
  case filter (`Set.notMember` allowed) keys of
    (bad : _) -> Left (ctx ++ ": unknown key \"" ++ bad ++ "\"")
    [] -> Right ()
  case filter (`Set.notMember` keySet) required of
    (missing : _) -> Left (ctx ++ ": missing key \"" ++ missing ++ "\"")
    [] -> Right ()

reqNonempty :: String -> JVal -> Either String String
reqNonempty ctx val = do
  text <- asStr ctx val
  unless (not (null text)) (Left ("empty string at " ++ ctx))
  pure text

unlessEq :: (Eq a, Show a) => String -> a -> a -> Either String ()
unlessEq ctx got want
  | got == want = Right ()
  | otherwise = Left ("unexpected " ++ ctx ++ ": " ++ show got)

-- | Manifest word-32 number domain for @ord@, @tag@, @arity@, @label@.
checkWord32 :: String -> Integer -> Either String Integer
checkWord32 ctx n
  | 0 <= n && n <= word32Max = Right n
  | otherwise = Left ("out-of-range manifest number at " ++ ctx ++ ": " ++ show n)

maybeField :: String -> Maybe PJson -> [(String, PJson)]
maybeField _ Nothing = []
maybeField key (Just value) = [(key, value)]

-- | Optional boolean for the @null_addr@ static argument shape.
asBool :: String -> JVal -> Either String Bool
asBool _ (JBool flag) = Right flag
asBool ctx _ = Left (ctx ++ ": expected a boolean")

-- --------------------------------------------------------------- tables

-- | Full identity: the seven manifest fields with @ord@/@parent@
-- optional, mirroring the manifest codec key order and meanings. The
-- @entity@ vocabulary is the producer's (binding, constructor, static,
-- and so on); emptiness refuses, but the set is not closed here the
-- way the link manifest closes it for the linker.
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

encodeProgramEntry :: ProgramEntry -> PJson
encodeProgramEntry entry =
  PObj
    [ ("declaring_module", PStr (peDeclaringModule entry))
    , ("worker", encodeIdentity (peWorker entry))
    ]

decodeProgramEntry :: String -> JVal -> Either String ProgramEntry
decodeProgramEntry ctx val = do
  kvs <- asObj ctx val
  checkKeys ctx ["declaring_module", "worker"] [] kvs
  modul <- planField "declaring_module" kvs >>= reqNonempty (ctx ++ ".declaring_module")
  worker <- planField "worker" kvs >>= decodeIdentity (ctx ++ ".worker")
  pure (ProgramEntry worker modul)

encodeImport :: LM.Import -> PJson
encodeImport imp =
  PObj
    ( [ ("arg_reps", PArr (map PStr (LM.importArgReps imp)))
      , ("arity", PInt (toInteger (LM.importArity imp)))
      , ("id", encodeIdentity (LM.importId imp))
      ]
        ++ maybeField "result_reps" (fmap (PArr . map PStr) (LM.importResultReps imp))
    )

decodeImport :: String -> JVal -> Either String LM.Import
decodeImport ctx val = do
  kvs <- asObj ctx val
  checkKeys ctx ["arg_reps", "arity", "id"] ["result_reps"] kvs
  argReps <- planField "arg_reps" kvs >>= asArr (ctx ++ ".arg_reps")
    >>= mapM (reqNonempty (ctx ++ ".arg_reps[]"))
  arity <- planField "arity" kvs >>= asInt (ctx ++ ".arity") >>= checkWord32 (ctx ++ ".arity")
  ident <- planField "id" kvs >>= decodeIdentity (ctx ++ ".id")
  resultReps <- case lookup "result_reps" kvs of
    Nothing -> pure Nothing
    Just _ -> Just <$> (planField "result_reps" kvs >>= asArr (ctx ++ ".result_reps")
      >>= mapM (reqNonempty (ctx ++ ".result_reps[]")))
  pure (LM.Import ident (fromInteger arity) argReps resultReps)

encodeStatic :: LM.StaticEntry -> PJson
encodeStatic entry =
  PObj
    [ ("id", encodeIdentity (LM.staticEntryId entry))
    , ("kind", PStr (LM.staticEntryKind entry))
    ]

decodeStaticRow :: String -> JVal -> Either String LM.StaticEntry
decodeStaticRow ctx val = do
  kvs <- asObj ctx val
  checkKeys ctx ["id", "kind"] [] kvs
  ident <- planField "id" kvs >>= decodeIdentity (ctx ++ ".id")
  kind <- planField "kind" kvs >>= asStr (ctx ++ ".kind")
  pure (LM.StaticEntry ident kind)

encodeConstructor :: LM.Constructor -> PJson
encodeConstructor ctor =
  PObj
    [ ("field_reps", PArr (map PStr (LM.ctorFieldReps ctor)))
    , ("id", encodeIdentity (LM.ctorId ctor))
    , ("tag", PInt (toInteger (LM.ctorTag ctor)))
    ]

decodeConstructor :: String -> JVal -> Either String LM.Constructor
decodeConstructor ctx val = do
  kvs <- asObj ctx val
  checkKeys ctx ["field_reps", "id", "tag"] [] kvs
  fieldReps <- planField "field_reps" kvs >>= asArr (ctx ++ ".field_reps")
    >>= mapM (reqNonempty (ctx ++ ".field_reps[]"))
  ident <- planField "id" kvs >>= decodeIdentity (ctx ++ ".id")
  tag <- planField "tag" kvs >>= asInt (ctx ++ ".tag") >>= checkWord32 (ctx ++ ".tag")
  pure (LM.Constructor ident (fromInteger tag) fieldReps)

encodeStaticArg :: LM.StaticArg -> PJson
encodeStaticArg arg = case arg of
  LM.ArgWord word -> PObj [("word", PStr word)]
  LM.ArgNullAddr -> PObj [("null_addr", PBool True)]
  LM.ArgLabel name -> PObj [("label", PStr name)]
  LM.ArgStatic ident kind -> PObj [("kind", PStr kind), ("static", encodeIdentity ident)]

decodeStaticArg :: String -> JVal -> Either String LM.StaticArg
decodeStaticArg ctx val = do
  kvs <- asObj ctx val
  checkKeys ctx [] ["word", "null_addr", "label", "static", "kind"] kvs
  case (lookup "word" kvs, lookup "null_addr" kvs, lookup "label" kvs, lookup "static" kvs, lookup "kind" kvs) of
    (Just wordVal, Nothing, Nothing, Nothing, Nothing) ->
      LM.ArgWord <$> asStr (ctx ++ ".word") wordVal
    (Nothing, Just nullVal, Nothing, Nothing, Nothing) -> do
      flag <- asBool (ctx ++ ".null_addr") nullVal
      unless flag (Left (ctx ++ ": \"null_addr\" must be true"))
      pure LM.ArgNullAddr
    (Nothing, Nothing, Just labelVal, Nothing, Nothing) -> do
      name <- reqNonempty (ctx ++ ".label") labelVal
      pure (LM.ArgLabel name)
    (Nothing, Nothing, Nothing, Just staticVal, Just kindVal) -> do
      ident <- decodeIdentity (ctx ++ ".static") staticVal
      kind <- asStr (ctx ++ ".kind") kindVal
      unless (kind == "binding" || kind == "constructor" || kind == "addr")
        (Left (ctx ++ ": unknown static kind \"" ++ kind ++ "\""))
      pure (LM.ArgStatic ident kind)
    _ -> Left (ctx ++ ": expected exactly one of \"word\", \"null_addr\", \"label\", or \"static\"+\"kind\"")

encodeStaticDef :: LM.StaticDef -> PJson
encodeStaticDef def =
  PObj
    [ ("args", PArr (map encodeStaticArg (LM.staticDefArgs def)))
    , ("con", encodeIdentity (LM.staticDefCon def))
    , ("id", encodeIdentity (LM.staticDefId def))
    ]

decodeStaticDef :: String -> JVal -> Either String LM.StaticDef
decodeStaticDef ctx val = do
  kvs <- asObj ctx val
  checkKeys ctx ["args", "con", "id"] [] kvs
  args <- planField "args" kvs >>= asArr (ctx ++ ".args") >>= mapM (decodeStaticArg (ctx ++ ".args[]"))
  con <- planField "con" kvs >>= decodeIdentity (ctx ++ ".con")
  ident <- planField "id" kvs >>= decodeIdentity (ctx ++ ".id")
  pure (LM.StaticDef ident con args)

encodeLiteral :: LiteralEntry -> PJson
encodeLiteral lit = PObj [("kind", PStr (litKind lit)), ("label", PStr (litLabel lit)), ("value", PStr (litValue lit))]

decodeLiteral :: String -> JVal -> Either String LiteralEntry
decodeLiteral ctx val = do
  kvs <- asObj ctx val
  checkKeys ctx ["kind", "label", "value"] [] kvs
  kind <- planField "kind" kvs >>= asStr (ctx ++ ".kind")
  unless (kind `elem` literalKinds) (Left (ctx ++ ": unknown literal kind \"" ++ kind ++ "\""))
  label <- planField "label" kvs >>= reqNonempty (ctx ++ ".label")
  value <- planField "value" kvs >>= asStr (ctx ++ ".value")
  pure (LiteralEntry label kind value)

-- | Closed literal kinds. Anything else is a producer refusal, never a
-- silent generic literal. The value may be empty: an empty string
-- literal is valid.
literalKinds :: [String]
literalKinds = ["string", "number", "char", "addr", "float-bits", "double-bits", "label"]

-- ---------------------------------------------- body alternatives

encodeRefBodyAlt :: RefBodyAlt -> PJson
encodeRefBodyAlt alt = PObj $
  [("algebraic_infos",PArr (map (encodeAlgebraicInfo encodeIdentity) (bodyAltAlgebraicInfos alt))) | case alt of RefAlgebraicBodyAlt{}->True;_->False] ++
  [ ("arg_reps", PArr (map PStr (rbaArgSpells alt)))
  , ("arity", PInt (toInteger (rbaArity alt)))
  , ("captures", PArr (map encodeIdentity (rbaCaptures alt)))
  , ("id", encodeIdentity (rbaIdent alt))
  , ("info_index", PInt (toInteger (rbaInfoIndex alt)))
  , ("kind", PStr (encodeRefKind (rbaKind alt)))
  , ("label", PInt (rbaLabel alt))
  ] ++ [("lexical_infos",PArr (map (encodeLexicalInfo encodeIdentity) (bodyAltLexicalInfos alt))) | case alt of RefLexicalBodyAlt{}->True; _->False]
    ++ [("local_function_infos",PArr (map (encodeLocalFunctionInfo encodeIdentity) (bodyAltLocalFunctionInfos alt))) | not (null (bodyAltLocalFunctionInfos alt))]
    ++ [("literal_uses",PArr (map encodeLiteralUse (bodyAltLiteralUses alt))) | not (null (bodyAltLiteralUses alt))]
    ++ [("private_infos",PArr (map encodePrivateInfo (bodyAltPrivateInfos alt))) | not (null (bodyAltPrivateInfos alt))] ++
  [ ("refs", PArr (map encodeIdentity (rbaRefs alt)))
  , ("result_reps", PArr (map PStr (rbaResultReps alt)))
  ] ++ case alt of
    RefBodyAlt{} -> []
    RefLetBodyAlt{} -> []
    RefLexicalBodyAlt{} -> []
    RefAlgebraicBodyAlt{} -> []
    RefLifecycleBodyAlt{} -> [("lifecycle", encodeLifecycleClaim (rbaLifecycle alt))]
    RefCaseBodyAlt{} -> [("resumes",PArr [PObj ([("incoming_r",PInt (toInteger (crIncomingR r)))] ++ [("incoming_w",PInt (toInteger (crIncomingW r))) | crIncomingW r /= 0] ++ [("label",PInt (crLabel r)),("saved_r",PInt (toInteger (crSavedR r)))] ++ [("saved_w",PInt (toInteger (crSavedW r))) | crSavedW r /= 0]) | r <- bodyAltResumes alt])]

encodeLifecycleClaim :: LifecycleClaim -> PJson
encodeLifecycleClaim claim = PObj
  [ ("levels", PArr (map encodeLifecycleLevel (lcLevels claim)))
  , ("terminal", PStr (lcTerminal claim))
  ]

encodeLifecycleLevel :: LifecycleLevel -> PJson
encodeLifecycleLevel level = PObj
  [ ("alt", PStr (llAlt level))
  , ("arity", PInt (toInteger (llArity level)))
  , ("primop", PStr (llPrim level))
  , ("result_reps", PArr (map PStr (llResultReps level)))
  ]

decodeRefBodyAlt :: String -> JVal -> Either String RefBodyAlt
decodeRefBodyAlt ctx val = do
  kvs <- asObj ctx val
  checkKeys ctx
    [ "arg_reps", "arity", "captures", "id", "info_index", "kind"
    , "label", "refs", "result_reps"
    ] ["resumes","private_infos","lexical_infos","local_function_infos","literal_uses","algebraic_infos","lifecycle"] kvs
  argSpells <- planField "arg_reps" kvs >>= asArr (ctx ++ ".arg_reps")
    >>= mapM (reqNonempty (ctx ++ ".arg_reps[]"))
  arity <- reqWord kvs "arity"
  captures <- planField "captures" kvs >>= asArr (ctx ++ ".captures")
    >>= mapM (decodeIdentity (ctx ++ ".captures[]"))
  ident <- planField "id" kvs >>= decodeIdentity (ctx ++ ".id")
  infoIndex <- reqWord kvs "info_index"
  kind <- planField "kind" kvs >>= decodeRefKind (ctx ++ ".kind")
  label <- reqWord kvs "label"
  refs <- planField "refs" kvs >>= asArr (ctx ++ ".refs")
    >>= mapM (decodeIdentity (ctx ++ ".refs[]"))
  resultReps <- planField "result_reps" kvs >>= asArr (ctx ++ ".result_reps")
    >>= mapM (reqNonempty (ctx ++ ".result_reps[]"))
  case (lookup "lifecycle" kvs, lookup "algebraic_infos" kvs) of
    (Just values, _) -> do
      unless (all (\key -> lookup key kvs == Nothing)
        ["resumes","private_infos","lexical_infos","local_function_infos","literal_uses","algebraic_infos"])
        (Left "lifecycle claim cannot coexist with another continuation/private profile")
      claim <- decodeLifecycleClaim (ctx ++ ".lifecycle") values
      unless (kind == Function && arity == 1 && infoIndex == label && null captures
        && argSpells == ["int"] && resultReps == ["int"])
        (Left "lifecycle alternative must be the source FUNCTION1 int worker")
      pure (RefLifecycleBodyAlt ident label kind (fromInteger arity) (fromInteger infoIndex) refs captures argSpells resultReps claim)
    (Nothing, Just values)->do
      unless (all (\key -> lookup key kvs == Nothing) ["resumes","private_infos","lexical_infos","local_function_infos","literal_uses"])
        (Left "algebraic infos cannot coexist with another continuation/private profile")
      infos<-asArr (ctx++".algebraic_infos") values >>= mapM (decodeAlgebraicInfo decodeIdentity (ctx++".algebraic_infos[]"))
      unless (kind==Function && arity==1 && infoIndex==label && null captures && argSpells==["lifted"] && resultReps==["lifted"])
        (Left "algebraic alternative must be the source FUNCTION1R")
      validateAlgebraicInfoRows ident label infos
      pure (RefAlgebraicBodyAlt ident label kind 1 (fromInteger infoIndex) refs captures argSpells resultReps infos)
    (Nothing, Nothing)->do
      case lookup "lexical_infos" kvs of
        Just values -> do
          unless (lookup "resumes" kvs==Nothing && lookup "private_infos" kvs==Nothing)
            (Left "lexical infos cannot coexist with legacy resumes/private infos")
          infos<-asArr (ctx++".lexical_infos") values >>= mapM (decodeLexicalInfo decodeIdentity (ctx++".lexical_infos[]"))
          unless (not (null infos)) (Left "empty lexical Info table")
          unless (kind==Thunk && arity==0 && infoIndex==label && null captures && null argSpells && resultReps==["lifted"])
            (Left "lexical alternative must be a closed public THUNK0")
          localFunctions<-case lookup "local_function_infos" kvs of
            Nothing->pure []
            Just functions->do
              rows<-asArr (ctx++".local_function_infos") functions
                >>= mapM (decodeLocalFunctionInfo decodeIdentity (ctx++".local_function_infos[]"))
              let entryRows=[row | row<-infos, isNothing (lexicalInfoFunction row)]
                  firstLocal=case reverse entryRows of
                    row:_->lexicalInfoLabel row+1
                    []->label+1
              validateLocalFunctionInfoRows ident firstLocal rows
              pure rows
          validateLexicalInfoRowsWithLocals ident label
            [lfiLabel row | row<-localFunctions]
            [(lfiIdentity row,lfiLabel row) | row<-localFunctions] infos
          literals<-case lookup "literal_uses" kvs of
            Nothing->pure []
            Just uses->asArr (ctx++".literal_uses") uses >>= mapM decodeLiteralUse
          validateLiteralUses label [row | row<-infos, isNothing (lexicalInfoFunction row)] literals
          pure (RefLexicalBodyAlt ident label kind (fromInteger arity) (fromInteger infoIndex) refs captures argSpells resultReps infos localFunctions literals)
        Nothing -> do
          unless (lookup "literal_uses" kvs==Nothing && lookup "local_function_infos" kvs==Nothing) (Left "literal uses and local-function Infos require lexical infos")
          case (lookup "resumes" kvs,lookup "private_infos" kvs) of
            (Nothing,Nothing) -> pure (RefBodyAlt ident label kind (fromInteger arity) (fromInteger infoIndex) refs captures argSpells resultReps)
            (Nothing,Just values) -> do
              rows <- asArr (ctx ++ ".private_infos") values >>= mapM decodePrivateInfo
              unless (not (null rows)) (Left "empty private Info table")
              pure (RefLetBodyAlt ident label kind (fromInteger arity) (fromInteger infoIndex) refs captures argSpells resultReps rows)
            (Just _,Just _) -> Left "private thunk entries cannot also be case resumes"
            (Just rs,Nothing) -> do
              resumes <- asArr (ctx ++ ".resumes") rs >>= mapM resume
              unless (not (null resumes)) (Left (ctx ++ ": empty case resumes"))
              pure (RefCaseBodyAlt ident label kind (fromInteger arity) (fromInteger infoIndex) refs captures argSpells resultReps resumes)
  where
    resume value = do
      fields <- asObj "case resume" value
      checkKeys "case resume" ["label","incoming_r","saved_r"] ["saved_w","incoming_w"] fields
      label <- reqWord fields "label"
      incoming <- reqWord fields "incoming_r"
      saved <- reqWord fields "saved_r"
      unless (incoming <= 1 && saved <= 63) (Left "case resume lanes out of bounds")
      case (lookup "incoming_w" fields,lookup "saved_w" fields) of
        (Nothing,Nothing) -> pure (CaseResume label (fromInteger incoming) (fromInteger saved))
        (Just _,Nothing) -> do
          incomingWords <- reqWord fields "incoming_w"
          unless (incomingWords == 1 && incoming == 0 && saved == 0)
            (Left "word-result case resume lanes out of bounds")
          pure (CaseWordResultResume label 0 0 1)
        (Nothing,Just _) -> do
          wordsSaved <- reqWord fields "saved_w"
          unless (wordsSaved == 1 && incoming == 1 && saved == 0)
            (Left "word case resume lanes out of bounds")
          pure (CaseWordResume label (fromInteger incoming) (fromInteger saved) 1)
        _ -> Left "mixed incoming/saved word case resume is outside the bounded family"
    -- 'kvs' is do-local, so it cannot be captured from the enclosing
    -- scope: it travels as an explicit parameter (same defect class as
    -- the earlier envelope 'req' fix).
    reqWord kvs_ key = case lookup key kvs_ of
      Nothing -> Left (ctx ++ ": body alternative needs \"" ++ key ++ "\"")
      Just _ -> planField key kvs_ >>= asInt (ctx ++ "." ++ key) >>= checkWord32 (ctx ++ "." ++ key)

decodeLifecycleClaim :: String -> JVal -> Either String LifecycleClaim
decodeLifecycleClaim ctx val = do
  kvs <- asObj ctx val
  checkKeys ctx ["levels", "terminal"] [] kvs
  levels <- planField "levels" kvs >>= asArr (ctx ++ ".levels")
    >>= mapM (decodeLifecycleLevel (ctx ++ ".levels[]"))
  unless (not (null levels)) (Left (ctx ++ ": empty lifecycle levels"))
  terminal <- planField "terminal" kvs >>= reqNonempty (ctx ++ ".terminal")
  unless (terminal == "fingerprint-join-blocked")
    (Left (ctx ++ ": lifecycle terminal outside the recognized join"))
  pure (LifecycleClaim levels terminal)

decodeLifecycleLevel :: String -> JVal -> Either String LifecycleLevel
decodeLifecycleLevel ctx val = do
  kvs <- asObj ctx val
  checkKeys ctx ["alt", "arity", "primop", "result_reps"] [] kvs
  alt <- planField "alt" kvs >>= reqNonempty (ctx ++ ".alt")
  unless (alt == "solo" || alt == "unit" || alt == "default")
    (Left (ctx ++ ": lifecycle alternative class outside solo/unit/default"))
  arity <- planField "arity" kvs >>= asInt (ctx ++ ".arity") >>= checkWord32 (ctx ++ ".arity")
  primop <- planField "primop" kvs >>= reqNonempty (ctx ++ ".primop")
  reps <- planField "result_reps" kvs >>= asArr (ctx ++ ".result_reps")
    >>= mapM (reqNonempty (ctx ++ ".result_reps[]"))
  pure (LifecycleLevel primop (fromInteger arity) reps alt)

encodePrivateInfo :: PrivateInfo -> PJson
encodePrivateInfo row=PObj
 [("info_index",PInt (toInteger (piInfoIndex row))),("label",PInt (piLabel row))
 ,("local",PObj
   ([("entity",PStr "binding"),("name",PStr (identName local)),("ns",PStr "v")]
    ++maybeField "ord" (fmap PInt (identOrdinal local))
    ++maybeField "parent" (fmap PStr (identParent local))))
 ,("owner",encodeIdentity (piOwner row))
 ,("path",PArr (map (PInt . toInteger) (piPath row)))]
 where local=piLocal row

decodePrivateInfo :: JVal -> Either String PrivateInfo
decodePrivateInfo value=do
 fields<-asObj "private Info" value
 checkKeys "private Info" ["owner","local","path","label","info_index"] [] fields
 owner<-planField "owner" fields >>= decodeIdentity "private Info.owner"
 localFields<-planField "local" fields >>= asObj "private Info.local"
 checkKeys "private Info.local" ["entity","ns","name","ord"] ["parent"] localFields
 entity<-planField "entity" localFields >>= asStr "private Info.local.entity"
 ns<-planField "ns" localFields >>= asStr "private Info.local.ns"
 name<-planField "name" localFields >>= reqNonempty "private Info.local.name"
 ordinal<-planField "ord" localFields >>= asInt "private Info.local.ord"
 parent<-case lookup "parent" localFields of Nothing->pure Nothing;Just v->Just <$> asStr "private Info.local.parent" v
 path<-planField "path" fields >>= asArr "private Info.path" >>= mapM (asInt "private Info.path[]")
 label<-planField "label" fields >>= asInt "private Info.label"
 index<-planField "info_index" fields >>= asInt "private Info.info_index"
 unless (entity=="binding" && ns=="v" && ordinal>=0 && ordinal<=2147483647
   && all (`elem` [0,1]) path && label>=0 && label<=2147483647 && index==label)
   (Left "invalid private Info identity/path/placement")
 pure (PrivateInfo owner (AstIdent BindingEntity Nothing Nothing ns name parent (Just ordinal)) (map fromInteger path) label (fromInteger index))

-- | Closed alternative-kind spellings. A body alternative is a lowered
-- tail-call shape: only @function@ (reentrant, formal-counting) and
-- @thunk@ (updatable, nullary) exist; anything else — including
-- @return-point@ — refuses at decode, never widens at lowering.
encodeRefKind :: InfoKind -> String
encodeRefKind Function = "function"
encodeRefKind Thunk = "thunk"
encodeRefKind ReturnPoint = "return-point"

decodeRefKind :: String -> JVal -> Either String InfoKind
decodeRefKind ctx val = do
  spelling <- asStr ctx val
  case spelling of
    "function" -> Right Function
    "thunk" -> Right Thunk
    _ -> Left (ctx ++ ": unknown body-alternative kind \"" ++ spelling ++ "\"")

-- ------------------------------------------------------------ bindings

-- | Binding kind parse, mirroring the manifest codec exactly.
parseKind :: String -> String -> Either String LM.BindingKind
parseKind ctx raw = case raw of
  "refused" -> Right LM.KindRefused
  "function" -> Right LM.KindFunction
  "caf" -> Right LM.KindCaf
  "addr" -> Right LM.KindAddr
  "static" -> Right LM.KindStatic
  _ -> Left (ctx ++ ": unknown binding kind \"" ++ raw ++ "\"")

encodeBodyInfo :: BodyInfo -> PJson
encodeBodyInfo info =
  PObj
    ( [ ("captures", PArr (map encodeIdentity (biCaptures info)))
      , ("descriptor", PStr (biDescriptor info))
      , ("formals", PArr (map PStr (biFormals info)))
      ]
        ++ maybeField "resume" (fmap encodeIdentity (biResume info))
    )

decodeBodyInfo :: String -> JVal -> Either String BodyInfo
decodeBodyInfo ctx val = do
  kvs <- asObj ctx val
  checkKeys ctx ["captures", "descriptor", "formals"] ["resume"] kvs
  captures <- planField "captures" kvs >>= asArr (ctx ++ ".captures")
    >>= mapM (decodeIdentity (ctx ++ ".captures[]"))
  descriptor <- planField "descriptor" kvs >>= reqNonempty (ctx ++ ".descriptor")
  formals <- planField "formals" kvs >>= asArr (ctx ++ ".formals")
    >>= mapM (reqNonempty (ctx ++ ".formals[]"))
  resume <- case lookup "resume" kvs of
    Nothing -> pure Nothing
    Just _ -> Just <$> (planField "resume" kvs >>= decodeIdentity (ctx ++ ".resume"))
  pure (BodyInfo descriptor formals captures resume)

-- | Per-kind key shapes mirror the manifest's 'bindingKeys': planned
-- kinds carry the body plan plus body metadata, addresses carry raw
-- bytes, refused bindings carry the reason and nothing else.
-- | Per-kind objects list every key in sorted order by construction,
-- mirroring the manifest key order for the shared shapes.
encodeBinding :: ModuleBinding -> PJson
encodeBinding binding = PObj $ case mbKind binding of
  LM.KindFunction ->
    [ ("arg_reps", PArr (map PStr (expectList "arg_reps" (mbArgReps binding))))
    , ("arity", PInt (expectNum "arity" (mbArity binding)))
    ]
    ++ maybeField "body" (fmap encodePlanValue (mbBody binding))
    ++ [ ("id", encodeIdentity (mbId binding))
       , ("info", encodeBodyInfo (expectInfo binding))
       , ("kind", PStr "function")
       , ("label", PInt (expectNum "label" (mbLabel binding)))
       , ("refs", PArr (map encodeIdentity (mbRefs binding)))
       ]
    ++ maybeField "result_reps" (fmap (PArr . map PStr) (mbResultReps binding))
  LM.KindCaf ->
    maybeField "body" (fmap encodePlanValue (mbBody binding))
    ++ [ ("id", encodeIdentity (mbId binding))
       , ("info", encodeBodyInfo (expectInfo binding))
       , ("kind", PStr "caf")
       , ("label", PInt (expectNum "label" (mbLabel binding)))
       , ("refs", PArr (map encodeIdentity (mbRefs binding)))
       ]
  -- Static rows resolve through the static definition table plus
  -- refs; they carry no executable body and never a dummy plan.
  LM.KindStatic ->
    [ ("id", encodeIdentity (mbId binding))
    , ("kind", PStr "static")
    , ("refs", PArr (map encodeIdentity (mbRefs binding)))
    ]
  LM.KindAddr ->
    [ ("bytes", PStr (expectStr "bytes" (mbBytes binding)))
    , ("id", encodeIdentity (mbId binding))
    , ("kind", PStr "addr")
    , ("refs", PArr (map encodeIdentity (mbRefs binding)))
    ]
  LM.KindRefused ->
    [ ("id", encodeIdentity (mbId binding))
    , ("kind", PStr "refused")
    , ("refs", PArr (map encodeIdentity (mbRefs binding)))
    , ("refusal", PStr (expectStr "refusal" (mbRefusal binding)))
    ]
  -- 'LM.KindBottomCaf' is a manifest link kind (@caf@ plus
  -- @dead_end@:true), never a plan kind: 'parseKind' yields only
  -- 'LM.KindCaf' for @caf@ and the plan wire forbids @dead_end@, and
  -- 'validateBinding' refuses a hand-built bottom row. Encoding one
  -- as a plain CAF would silently drop the marker, so this arm is a
  -- programmer error on an unvalidated request, like 'expectInfo'.
  LM.KindBottomCaf ->
    error "ModuleRequest.kind: bottom CAF kind is not a plan binding kind"
  -- A forwarding claim is only meaningful in a class-bound link record.
  -- Keep the marker even on an unvalidated plan, so its encoding cannot
  -- round-trip to an ordinary function or crash on a missing body.
  LM.KindForwardFunction ->
    [ ("forwarded", PBool True)
    , ("id", encodeIdentity (mbId binding))
    , ("kind", PStr "function")
    , ("refs", PArr (map encodeIdentity (mbRefs binding)))
    ]

-- | Partial field accessors below are total on validated requests:
-- the decoder only builds the matching shape per kind, and
-- 'validateModuleRequest' re-checks the agreement.
expectList :: String -> Maybe [String] -> [String]
expectList _ (Just items) = items
expectList ctx Nothing = error ("ModuleRequest." ++ ctx ++ ": missing field on validated binding")

expectNum :: String -> Maybe Integer -> Integer
expectNum _ (Just n) = n
expectNum ctx Nothing = error ("ModuleRequest." ++ ctx ++ ": missing field on validated binding")

expectStr :: String -> Maybe String -> String
expectStr _ (Just text) = text
expectStr ctx Nothing = error ("ModuleRequest." ++ ctx ++ ": missing field on validated binding")

expectPlan :: ModuleBinding -> Plan
expectPlan binding = case mbBody binding of
  Just plan -> plan
  Nothing -> error "ModuleRequest.body: missing plan on validated binding"

expectInfo :: ModuleBinding -> BodyInfo
expectInfo binding = case mbInfo binding of
  Just info -> info
  Nothing -> error "ModuleRequest.info: missing info on validated binding"

decodeBinding :: String -> JVal -> Either String ModuleBinding
decodeBinding ctx val = do
  kvs <- asObj ctx val
  kind <- planField "kind" kvs >>= asStr (ctx ++ ".kind") >>= parseKind (ctx ++ ".kind")
  let (required, optional) = bindingKeys kind
  checkKeys ctx required optional kvs
  ident <- planField "id" kvs >>= decodeIdentity (ctx ++ ".id")
  refs <- planField "refs" kvs >>= asArr (ctx ++ ".refs")
    >>= mapM (decodeIdentity (ctx ++ ".refs[]"))
  label <- optWord ctx kvs "label"
  arity <- optWord ctx kvs "arity"
  argReps <- optReps ctx kvs "arg_reps"
  resultReps <- optReps ctx kvs "result_reps"
  bytes <- case lookup "bytes" kvs of
    Nothing -> pure Nothing
    Just _ -> Just <$> (planField "bytes" kvs >>= asStr (ctx ++ ".bytes"))
  refusal <- case lookup "refusal" kvs of
    Nothing -> pure Nothing
    Just _ -> Just <$> (planField "refusal" kvs >>= asStr (ctx ++ ".refusal"))
  body <- case lookup "body" kvs of
    Nothing -> pure Nothing
    Just bodyVal -> Just <$> decodePlan bodyVal
  info <- case lookup "info" kvs of
    Nothing -> pure Nothing
    Just infoVal -> Just <$> decodeBodyInfo (ctx ++ ".info") infoVal
  pure (ModuleBinding ident kind label arity argReps resultReps bytes refusal refs body info)

-- | Required and optional keys per kind, mirroring the manifest codec
-- plus the body/info envelope for planned kinds. @body@ is optional
-- for planned kinds because a closed REF\/VOID tail body rides a
-- 'RefBodyAlt' instead of an embedded scalar plan; validation still
-- demands exactly one of the two, never neither.
bindingKeys :: LM.BindingKind -> ([String], [String])
bindingKeys kind = case kind of
  LM.KindFunction -> (["id", "kind", "refs", "label", "arity", "arg_reps", "info"], ["result_reps", "body"])
  LM.KindCaf -> (["id", "kind", "refs", "label", "info"], ["body"])
  LM.KindStatic -> (["id", "kind", "refs"], [])
  LM.KindAddr -> (["id", "kind", "refs", "bytes"], [])
  LM.KindRefused -> (["id", "kind", "refs", "refusal"], [])
  -- Unreachable: 'decodeBinding' only passes 'parseKind' results,
  -- which never yield 'LM.KindBottomCaf', and the plan wire forbids
  -- the @dead_end@ key. Admitting it here would silently drop the
  -- marker at decode, so this arm refuses like 'expectInfo'.
  LM.KindBottomCaf ->
    error "ModuleRequest.kind: bottom CAF kind is not a plan binding kind"
  -- A plan function never accepts the manifest-only forwarded key.
  LM.KindForwardFunction -> bindingKeys LM.KindFunction

optWord :: String -> [(String, JVal)] -> String -> Either String (Maybe Integer)
optWord ctx kvs key = case lookup key kvs of
  Nothing -> pure Nothing
  Just _ -> Just <$> (planField key kvs >>= asInt (ctx ++ "." ++ key) >>= checkWord32 (ctx ++ "." ++ key))

optReps :: String -> [(String, JVal)] -> String -> Either String (Maybe [String])
optReps ctx kvs key = case lookup key kvs of
  Nothing -> pure Nothing
  Just _ -> Just <$> (planField key kvs >>= asArr (ctx ++ "." ++ key)
    >>= mapM (reqNonempty (ctx ++ "." ++ key ++ "[]")))

encodeRefused :: RefusedBinding -> PJson
encodeRefused refused =
  PObj
    [ ("id", encodeIdentity (rbId refused))
    , ("reason", PStr (rbReason refused))
    ]

decodeRefused :: String -> JVal -> Either String RefusedBinding
decodeRefused ctx val = do
  kvs <- asObj ctx val
  checkKeys ctx ["id", "reason"] [] kvs
  ident <- planField "id" kvs >>= decodeIdentity (ctx ++ ".id")
  reason <- planField "reason" kvs >>= reqNonempty (ctx ++ ".reason")
  pure (RefusedBinding ident reason)

-- ------------------------------------------------------------ validation

-- | Structural validation after decoding: hashes, entry resolution,
-- inventory coverage with empty refusals under @"full"@ coverage,
-- identity uniqueness, kind/body agreement, hash binding of embedded
-- plans, and every cross-table reference.
validateModuleRequest :: ModuleRequest -> Either String ()
validateModuleRequest = validateRequestWithStaticImports []

-- | Only the source-aware entry may admit an external binding in a static
-- field. Exact per-occurrence permissions are re-derived, never decoded.
validateSourceModuleRequest :: AstDoc -> ModuleRequest -> Either String ()
validateSourceModuleRequest doc r = do
  proofs <- checkedStaticImports doc (mrStatics r) (mrConstructors r)
  validateRequestWithStaticImports proofs r
  mapM_ checkPrivate (mrBodyAlts r)
  mapM_ checkLexical (mrBodyAlts r)
  mapM_ checkAlgebraic (mrBodyAlts r)
  where
    checkAlgebraic alt@RefAlgebraicBodyAlt{}=do
      validateAlgebraicSourceRows doc (rbaIdent alt) (rbaLabel alt) (bodyAltAlgebraicInfos alt)
      refs<-algebraicFunctionRefs doc (rbaIdent alt)
      unless (rbaRefs alt==refs) (Left "algebraic function references disagree with source")
    checkAlgebraic alt=case deriveAlgebraicFunctionInfos doc (rbaIdent alt) (rbaLabel alt) of
      Right _->Left "source-owned algebraic declarations are missing"
      Left _->Right ()
    checkLexical alt@RefLexicalBodyAlt{}=do
      (expected, expectedLocal)<-deriveLexicalInfosWithMembers doc (rbaIdent alt) (rbaLabel alt)
      uses<-deriveLiteralUses doc (rbaIdent alt) (rbaLabel alt)
      refs<-lexicalGlobalRefs doc (rbaIdent alt)
      unless (bodyAltLexicalInfos alt==expected && bodyAltLocalFunctionInfos alt==expectedLocal
        && bodyAltLiteralUses alt==uses && rbaRefs alt==refs)
        (Left "lexical/local-function entry, literal or reference declarations disagree with source")
    checkLexical alt=case (analyzeLexicalThunkPlan doc (rbaIdent alt),sourcePrivateInfos doc (rbaIdent alt) (rbaLabel alt)) of
      (Right _,Left _)->case docLocalFunctionGroups doc (rbaIdent alt) of
        Right groups | not (null groups)->pure ()
        _->Left "source-owned lexical declarations are missing"
      _->pure ()
    checkPrivate alt=case (alt,sourcePrivateInfos doc (rbaIdent alt) (rbaLabel alt)) of
      (RefLetBodyAlt{},Right expected) ->
        unless (bodyAltPrivateInfos alt==expected) (Left "private Info declarations disagree with source")
      (RefLetBodyAlt{},Left why) -> Left why
      (_,Right _) -> Left "source-owned private thunk declarations are missing"
      (_,Left _) -> pure ()

validateSourceStaticDefinitions :: AstDoc -> ModuleRequest -> Either String ()
validateSourceStaticDefinitions doc r = do
  proofs <- checkedStaticImports doc (mrStatics r) (mrConstructors r)
  checkStaticImportDefinitions proofs (mrStaticDefs r)
  mapM_ (validateStaticDef (mrBindings r) (map LM.staticEntryId (mrStatics r))
    (map LM.ctorId (mrConstructors r)) (map litLabel (mrLiterals r)) proofs) (mrStaticDefs r)

validateRequestWithStaticImports :: [StaticImport] -> ModuleRequest -> Either String ()
validateRequestWithStaticImports proofs r = do
  checkStaticImportDefinitions proofs (mrStaticDefs r)
  unless (not (null (mrUnit r))) (Left "request.unit is empty")
  unless (not (null (mrModule r))) (Left "request.module is empty")
  unless (not (null (mrDocHash r))) (Left "request.doc_sha256 is empty")
  unless (not (null (mrSrcHash r))) (Left "request.source_sha256 is empty")
  unless (not (null (mrBlockEntries r))) (Left "request.block_entries is empty")
  unless (null (mrRefusedBindings r) && null (mrRefusedRefs r))
    (Left "request coverage \"full\" requires empty refused bindings and references")
  let bindingIds = map mbId (mrBindings r)
      staticIds = map LM.staticEntryId (mrStatics r)
      ctorIds = map LM.ctorId (mrConstructors r)
      importIds = map LM.importId (mrImports r)
      providedIds = bindingIds ++ staticIds ++ ctorIds
      literalLabels = map litLabel (mrLiterals r)
      plannedBindings = [binding | binding <- mrBindings r, hasBody binding]
  -- Uniqueness is enforced WITHIN each table; a CAF binding may also be
  -- indexed as a static row, with cross-table agreement checked by
  -- references below (never a silent cross-table duplicate refusal).
  uniqueKeys "request bindings" (map LM.identityKey bindingIds)
  uniqueKeys "request statics" (map LM.identityKey staticIds)
  uniqueKeys "request constructors" (map LM.identityKey ctorIds)
  uniqueKeys "request imports" (map LM.identityKey importIds)
  uniqueKeys "request literals" literalLabels
  uniqueKeys "request static definitions" (map (LM.identityKey . LM.staticDefId) (mrStaticDefs r))
  uniqueKeys "request body alternatives" (map (LM.identityKey . rbaIdent) (mrBodyAlts r))
  -- Under "full" coverage no binding may carry the refused kind: refusals
  -- live only in the (empty) refusal rows, never as silent bindings.
  mapM_ (forbidRefusedKind "request.bindings[]") (mrBindings r)
  mapM_ (validateImport r) (mrImports r)
  mapM_ (validateStaticDef (mrBindings r) staticIds ctorIds literalLabels proofs) (mrStaticDefs r)
  mapM_ (validateBinding r providedIds importIds) (mrBindings r)
  mapM_ (validateBodyAlt r providedIds importIds) (mrBodyAlts r)
  -- Methods live in generated classes: uniqueness is the
  -- (owner, name) pair, so per-binding owners may repeat block labels
  -- while same-class collisions still refuse.
  uniqueKeys "request methods"
    [ mOwner (pMethod (expectPlan binding)) ++ "." ++ mName (pMethod (expectPlan binding))
    | binding <- plannedBindings
    ]
  uniqueKeys "request labels"
    [show label | binding <- mrBindings r, Just label <- [mbLabel binding]]
  mapM_ (requireMember "request.block_entries" bindingIds) (mrBlockEntries r)
  case mrProgramEntry r of
    Nothing -> pure ()
    Just entry -> do
      unless (not (null (peDeclaringModule entry)))
        (Left "request.program_entry.declaring_module is empty")
      -- The recorded entry carries its declaring module separately from
      -- the worker identity (the root wrapper lives in @:Main@ while
      -- its declaring module is the owning module, e.g. @Main@):
      -- agreement binds the declared module to the request's owning
      -- module, never to a colon-stripped worker module. The worker
      -- must be @main@ and must resolve to an emitted binding;
      -- libraries omit the entry.
      unless (LM.identName (peWorker entry) == "main")
        (Left "request.program_entry.worker is not main")
      unless (peDeclaringModule entry == mrModule r)
        (Left "request.program_entry.declaring_module disagrees with the request module")
      requireMember "request.program_entry.worker" bindingIds (peWorker entry)
  -- Inventory agreement runs both ways for bindings and statics:
  -- every validated inventory entry must resolve to a provided
  -- binding/static/constructor, and every provided binding/static must
  -- appear in the inventory, so a co-omitted entry cannot pass. An
  -- empty inventory with bindings is refused; the independent
  -- admission-time JSTG inventory check owns the authoritative
  -- agreement. Constructors are not top-level bindings: imported
  -- constructor descriptors never join the binding inventory. A used
  -- constructor is covered at its use site instead (a block
  -- constructor use, matched alternative or static definition naming
  -- an undeclared constructor refuses loudly), so dead table weight
  -- cannot hide a gap.
  unless (null (mrBindings r) || not (null (mrInventory r)))
    (Left "request.inventory is empty while bindings are present")
  -- The forward pool is bindings plus statics only: a constructor
  -- identity in the binding-only inventory is refused, never passed
  -- through the constructor table.
  mapM_ (requireMember "request.inventory" (bindingIds ++ staticIds)) (mrInventory r)
  mapM_ (requireMember "request.bindings-in-inventory" (mrInventory r)) bindingIds
  mapM_ (requireMember "request.statics-in-inventory" (mrInventory r)) staticIds

uniqueKeys :: String -> [String] -> Either String ()
uniqueKeys ctx keys = uniqueKeysSet ctx keys

-- | Uniqueness over one 'Set': @O(N log N)@
-- (See Note [B3 Request Key Sets]).
uniqueKeysSet :: String -> [String] -> Either String ()
uniqueKeysSet ctx keys =
  unless (Set.size (Set.fromList keys) == length keys) (Left ("duplicated entry at " ++ ctx))

-- | Identity pool over the canonical key: one 'Set' construction
-- serves every membership probe of its scope
-- (See Note [B3 Request Key Sets]).
poolSet :: [LM.Identity] -> Set.Set String
poolSet = Set.fromList . map LM.identityKey

requireMember :: String -> [LM.Identity] -> LM.Identity -> Either String ()
requireMember ctx pool ident = requireMemberSet ctx (poolSet pool) ident

-- | Pool membership over a prebuilt key 'Set': @O(log N)@ per probe,
-- no per-call list concatenation
-- (See Note [B3 Request Key Sets]).
requireMemberSet :: String -> Set.Set String -> LM.Identity -> Either String ()
requireMemberSet ctx pool ident =
  unless (Set.member (LM.identityKey ident) pool)
    (Left ("unresolved reference at " ++ ctx ++ ": " ++ LM.prettyIdentity ident))

-- | Duplicate probe over a projected key in @O(N log N)@: 'True'
-- exactly when a dedup would keep every element
-- (See Note [B3 Request Key Sets]).
hasNoDupsOn :: Ord b => (a -> b) -> [a] -> Bool
hasNoDupsOn key xs = Set.size (Set.fromList (map key xs)) == length xs

-- | A binding carries an embedded plan exactly for the planned kinds.
hasBody :: ModuleBinding -> Bool
hasBody binding = case mbBody binding of
  Just _ -> True
  Nothing -> False

-- | Under "full" coverage the refused binding kind is prohibited: the
-- refusal rows above already enforce empty refusals, so a refused-kind
-- binding would be a silent gap rather than an accounted refusal.
forbidRefusedKind :: String -> ModuleBinding -> Either String ()
forbidRefusedKind ctx binding = case mbKind binding of
  LM.KindRefused -> Left (ctx ++ ": refused kind prohibited under full coverage")
  LM.KindBottomCaf -> Left (ctx ++ ": bottom CAF kind is not a plan binding kind")
  LM.KindForwardFunction -> Left (ctx ++ ": forwarded function kind is not a plan binding kind")
  _ -> Right ()

-- | Imports are external: an import must not reference the request
-- module itself. Representation lists are already pinned non-empty
-- at decode.
validateImport :: ModuleRequest -> LM.Import -> Either String ()
validateImport r imp =
  unless (LM.identUnit (LM.importId imp) /= mrUnit r
    || LM.identModule (LM.importId imp) /= mrModule r)
    (Left "request.imports[] references the request module itself")

-- | Static definitions resolve: the constructor must be declared, the
-- defined identity must be a declared static row, labels must resolve
-- to interned literals, and static references must resolve to a pool
-- matching their kind (bindings, constructors, or address bindings).
-- Every newly authorized definition is pinned before iterating request
-- payloads: truncation or changing the constructor cannot erase permissions.
checkStaticImportDefinitions :: [StaticImport] -> [LM.StaticDef] -> Either String ()
checkStaticImportDefinitions proofs defs = mapM_ check (Map.toList byDefinition)
  where
    -- One 'Map' groups proofs by definition and one counts
    -- definitions: each list is walked once instead of re-scanned
    -- per proof (See Note [B3 Request Key Sets]).
    byDefinition :: Map.Map String [StaticImport]
    byDefinition = Map.fromListWith (++) [(LM.identityKey (siDefinition p), [p]) | p <- proofs]
    defCounts :: Map.Map String Int
    defCounts = Map.fromListWith (+) [(LM.identityKey (LM.staticDefId d), 1) | d <- defs]
    defByKey :: Map.Map String LM.StaticDef
    defByKey = Map.fromList [(LM.identityKey (LM.staticDefId d), d) | d <- defs]
    check (key, ps) = case (Map.findWithDefault 0 key defCounts, Map.lookup key defByKey) of
      (1, Just def) -> mapM_ (one def) ps
      _ -> Left "new static reference definition is not present exactly once"
    one def p = do
      unless (LM.staticDefCon def==siConstructor p && length (LM.staticDefArgs def)==siArgumentCount p)
        (Left "new static reference definition constructor/argument count disagrees with source")
      unless (case drop (siArgument p) (LM.staticDefArgs def) of
          arg:_ -> arg==LM.ArgStatic (siTarget p) (if siLifetime p=="constructor" then "constructor" else "binding")
          _ -> False) (Left "new static reference source permission is not consumed at its exact argument")

validateStaticDef :: [ModuleBinding] -> [LM.Identity] -> [LM.Identity] -> [String] -> [StaticImport] -> LM.StaticDef -> Either String ()
validateStaticDef bindings staticIds ctorIds literalLabels proofs def = do
  let ctorSet = poolSet ctorIds
      staticSet = poolSet staticIds
      labelSet = Set.fromList literalLabels
      proofMap = proofFieldMap proofs
      -- Occurrence proofs eligible as binding targets, counted by
      -- target identity: one 'Map' serves every binding-kind probe
      -- with the exact old existential-uniqueness verdict
      -- (See Note [B3 Request Key Sets]).
      targetCounts = Map.fromListWith (+)
        [(LM.identityKey (siTarget p), 1) | p <- proofs, siLifetime p `elem` ["caf", "static", "closure"]]
  requireMemberSet "request.static_defs[].con" ctorSet (LM.staticDefCon def)
  requireMemberSet "request.static_defs[].id" staticSet (LM.staticDefId def)
  mapM_ (\(n,arg) -> do
    let atField = case Map.lookup (LM.identityKey (LM.staticDefId def), LM.identityKey (LM.staticDefCon def), n) proofMap of
          Just ps -> ps
          Nothing -> []
    case atField of
      [] -> pure ()
      [p] -> unless (arg==LM.ArgStatic (siTarget p) (if siLifetime p=="constructor" then "constructor" else "binding"))
        (Left "static argument disagrees with its exact source occurrence")
      _ -> Left "static source occurrence permission is ambiguous"
    validateStaticArgSets bindings ctorSet labelSet targetCounts arg)
    (zip [0..] (LM.staticDefArgs def))

-- | Source-occurrence proofs grouped by (definition, constructor,
-- argument) in one pass: each proof is visited once instead of
-- re-scanned per static argument
-- (See Note [B3 Request Key Sets]).
proofFieldMap :: [StaticImport] -> Map.Map (String, String, Int) [StaticImport]
proofFieldMap proofs =
  Map.fromListWith (++) [(proofFieldKey p, [p]) | p <- proofs]
  where
    proofFieldKey p = (LM.identityKey (siDefinition p), LM.identityKey (siConstructor p), siArgument p)

validateStaticArgSets :: [ModuleBinding] -> Set.Set String -> Set.Set String -> Map.Map String Int -> LM.StaticArg -> Either String ()
validateStaticArgSets bindings ctorSet labelSet targetCounts arg = case arg of
  LM.ArgWord _ -> pure ()
  LM.ArgNullAddr -> pure ()
  LM.ArgLabel name ->
    unless (Set.member name labelSet)
      (Left ("unresolved literal label: " ++ name))
  LM.ArgStatic ident kind -> case kind of
    "binding" | Set.member (LM.identityKey ident) bindingSet -> Right ()
      | Map.findWithDefault 0 (LM.identityKey ident) targetCounts == 1 -> Right ()
      | otherwise -> requireMemberSet "request.static_defs[].args[].static" bindingSet ident
    "constructor" -> requireMemberSet "request.static_defs[].args[].static" ctorSet ident
    "addr" -> requireMemberSet "request.static_defs[].args[].static" addrSet ident
    _ -> Left ("unknown static kind: " ++ kind)
  where
    bindingSet = poolSet (map mbId bindings)
    addrSet = poolSet [mbId binding | binding <- bindings, mbKind binding == LM.KindAddr]

-- | Binding agreement: kind and field presence match, the full identity
-- agrees with the embedded plan worker, the plan hashes bind to the
-- request, per-binding references resolve to provided bindings,
-- statics, constructors or imports, and body metadata is present
-- exactly for planned kinds.
validateBinding :: ModuleRequest -> [LM.Identity] -> [LM.Identity] -> ModuleBinding -> Either String ()
validateBinding r providedIds importIds binding = do
  let ident = mbId binding
      ctx = "request.bindings[] (" ++ LM.prettyIdentity ident ++ ")"
  case mbKind binding of
    LM.KindFunction -> do
      requirePresent ctx "label" (mbLabel binding)
      requirePresent ctx "arity" (mbArity binding)
      requirePresent ctx "arg_reps" (mbArgReps binding)
      forbidPresent ctx "bytes" (mbBytes binding)
      forbidPresent ctx "refusal" (mbRefusal binding)
      requirePlanned ctx (mrBodyAlts r) binding
    LM.KindCaf -> do
      requirePresent ctx "label" (mbLabel binding)
      forbidPresent ctx "arity" (mbArity binding)
      forbidPresent ctx "arg_reps" (mbArgReps binding)
      forbidPresent ctx "result_reps" (mbResultReps binding)
      forbidPresent ctx "bytes" (mbBytes binding)
      forbidPresent ctx "refusal" (mbRefusal binding)
      requirePlanned ctx (mrBodyAlts r) binding
    -- Static rows resolve through the static definition table plus
    -- refs; like addresses they carry no executable body, and a dummy
    -- plan is refused rather than silently accepted. A static binding
    -- without its matching static definition refuses: the table owns
    -- the payload, never the binding alone.
    LM.KindStatic -> do
      forbidPresent ctx "label" (mbLabel binding)
      forbidPresent ctx "arity" (mbArity binding)
      forbidPresent ctx "arg_reps" (mbArgReps binding)
      forbidPresent ctx "result_reps" (mbResultReps binding)
      forbidPresent ctx "bytes" (mbBytes binding)
      forbidPresent ctx "refusal" (mbRefusal binding)
      forbidPresent ctx "body" (mbBody binding)
      forbidPresent ctx "info" (mbInfo binding)
      unless (ident `elem` map LM.staticDefId (mrStaticDefs r))
        (Left (ctx ++ ": static binding without a matching static definition"))
    LM.KindAddr -> do
      forbidPresent ctx "label" (mbLabel binding)
      forbidPresent ctx "arity" (mbArity binding)
      forbidPresent ctx "arg_reps" (mbArgReps binding)
      forbidPresent ctx "result_reps" (mbResultReps binding)
      forbidPresent ctx "body" (mbBody binding)
      forbidPresent ctx "info" (mbInfo binding)
      forbidPresent ctx "refusal" (mbRefusal binding)
      case mbBytes binding of
        Nothing -> Left (ctx ++ ": address binding needs \"bytes\"")
        Just bytes -> unless (all isHexDigit bytes && even (length bytes))
          (Left (ctx ++ ": \"bytes\" must be even-length hexadecimal"))
    LM.KindRefused -> do
      forbidPresent ctx "label" (mbLabel binding)
      forbidPresent ctx "arity" (mbArity binding)
      forbidPresent ctx "arg_reps" (mbArgReps binding)
      forbidPresent ctx "result_reps" (mbResultReps binding)
      forbidPresent ctx "bytes" (mbBytes binding)
      forbidPresent ctx "body" (mbBody binding)
      forbidPresent ctx "info" (mbInfo binding)
      case mbRefusal binding of
        Nothing -> Left (ctx ++ ": refused binding needs a reason")
        Just reason -> unless (not (null reason)) (Left (ctx ++ ": empty refusal reason"))
    -- 'LM.KindBottomCaf' is a manifest link kind, not a plan input:
    -- no plan wire or producer yields it, so a hand-built bottom row
    -- refuses here instead of aliasing to the ordinary CAF arm.
    LM.KindBottomCaf ->
      Left (ctx ++ ": bottom CAF kind is not a plan binding kind")
    -- 'LM.KindForwardFunction' is a manifest link kind, not a plan
    -- input: no plan wire or producer yields it, so a hand-built
    -- forwarded row refuses here instead of aliasing to the
    -- ordinary function arm (which would drop the marker).
    LM.KindForwardFunction ->
      Left (ctx ++ ": forwarded function kind is not a plan binding kind")
  -- The full identity binds to the embedded plan: unit, module, name
  -- and namespace must agree, and the plan hashes to the request.
  case mbBody binding of
    Nothing -> pure ()
    Just plan -> do
      let worker = pWorker plan
      unless (wUnit worker == LM.identUnit ident
        && wModule worker == LM.identModule ident
        && wName worker == LM.identName ident
        && wNs worker == LM.identNs ident)
        (Left (ctx ++ ": identity disagrees with the embedded plan worker"))
      unless (pDocHash plan == mrDocHash r && pSrcHash plan == mrSrcHash r)
        (Left (ctx ++ ": embedded plan hashes differ from the request"))
      validatePlan plan
  -- Body metadata agreement for planned kinds: one pooled 'Set'
  -- serves every capture\/resume\/ref probe of this binding instead
  -- of a per-call list concatenation plus linear scan
  -- (See Note [B3 Request Key Sets]).
  let bothSet = poolSet (providedIds ++ importIds)
      resumeSet = poolSet ([mbId planned | planned <- mrBindings r] ++ importIds)
  case mbInfo binding of
    Nothing -> pure ()
    Just info -> do
      unless (not (null (biDescriptor info))) (Left (ctx ++ ": empty info descriptor"))
      mapM_ (requireMemberSet (ctx ++ ".captures") bothSet) (biCaptures info)
      case biResume info of
        Nothing -> pure ()
        Just resume -> requireMemberSet (ctx ++ ".resume") resumeSet resume
  mapM_ (requireMemberSet (ctx ++ ".refs") bothSet) (mbRefs binding)

requirePresent :: String -> String -> Maybe a -> Either String ()
requirePresent ctx key value = case value of
  Just _ -> Right ()
  Nothing -> Left (ctx ++ ": planned binding needs \"" ++ key ++ "\"")

forbidPresent :: String -> String -> Maybe a -> Either String ()
forbidPresent ctx key value = case value of
  Nothing -> Right ()
  Just _ -> Left (ctx ++ ": binding must not carry \"" ++ key ++ "\"")

-- | Planned kinds ship an embedded scalar plan except for closed
-- REF\/VOID tail bodies, which ride exactly one 'RefBodyAlt' (GOAL29
-- decision d911): a plan-less binding must name its alternative, and
-- a binding with a plan must not also claim one, so neither a silent
-- gap nor a double carrier can pass.
requirePlanned :: String -> [RefBodyAlt] -> ModuleBinding -> Either String ()
requirePlanned ctx alts binding = do
  forbidPresent ctx "bytes" (mbBytes binding)
  forbidPresent ctx "refusal" (mbRefusal binding)
  case mbBody binding of
    Just _ -> Right ()
    Nothing -> unless (mbId binding `elem` map rbaIdent alts)
      (Left (ctx ++ ": planned binding needs a body plan"))
  case mbInfo binding of
    Nothing -> Left (ctx ++ ": planned binding needs body metadata")
    Just _ -> Right ()

-- | Body-alternative agreement: the alternative names an admitted
-- binding and inventory entry, carries exactly one binding row whose
-- label, kind, arity and formal spells it repeats exactly, uses the
-- label as its infos-table index (the scalar assembly index rule),
-- and references only provided bindings, statics, constructors or
-- imports. A forged alternative — wrong label, kind, arity, spells
-- or index — refuses here; subtler source disagreements refuse at
-- lowering, where the helper agrees every fact against the validated
-- AST before minting a method.
validateBodyAlt :: ModuleRequest -> [LM.Identity] -> [LM.Identity] -> RefBodyAlt -> Either String ()
validateBodyAlt r providedIds importIds alt = do
  let ident = rbaIdent alt
      ctx = "request.body_alts[] (" ++ LM.prettyIdentity ident ++ ")"
      -- One pooled 'Set' per scope serves every probe of this
      -- alternative instead of a per-call concatenation plus scan
      -- (See Note [B3 Request Key Sets]).
      providedSet = poolSet providedIds
      bothSet = poolSet (providedIds ++ importIds)
  requireMemberSet (ctx ++ ".id") providedSet ident
  requireMember (ctx ++ ".id") (mrInventory r) ident
  binding <- case [candidate | candidate <- mrBindings r, mbId candidate == ident] of
    [one] -> Right one
    _ -> Left (ctx ++ ": body alternative without exactly one binding row")
  case mbLabel binding of
    Just label -> unless (label == rbaLabel alt)
      (Left (ctx ++ ": alternative label disagrees with the binding row"))
    Nothing -> Left (ctx ++ ": alternative binding row needs a label")
  case mbBody binding of
    Nothing -> Right ()
    Just _ -> Left (ctx ++ ": alternative binding must not carry a body plan")
  -- Local duplicated metadata must agree exactly: the alternative's
  -- refs replay the binding row, and its captures and formal spells
  -- replay the body info (REP spellings, not variable names). A
  -- mutated positive that renames any of these while the row stays
  -- put is a local contradiction and refuses here; AST re-derivation
  -- at lowering remains the semantic backstop, never a replacement.
  unless (rbaRefs alt == mbRefs binding)
    (Left (ctx ++ ": alternative refs disagree with the binding row"))
  case mbInfo binding of
    Nothing -> Left (ctx ++ ": alternative binding row needs body info")
    Just info -> do
      unless (rbaCaptures alt == biCaptures info)
        (Left (ctx ++ ": alternative captures disagree with the body info"))
      unless (rbaArgSpells alt == biFormals info)
        (Left (ctx ++ ": alternative formal spells disagree with the body info"))
  case (mbKind binding, rbaKind alt) of
    (LM.KindFunction, Function) -> do
      case mbArity binding of
        Just arity -> unless (arity == toInteger (rbaArity alt))
          (Left (ctx ++ ": alternative arity disagrees with the binding row"))
        Nothing -> Left (ctx ++ ": alternative binding row needs arity")
      case mbArgReps binding of
        Just spells -> unless (spells == rbaArgSpells alt)
          (Left (ctx ++ ": alternative formal spells disagree with the binding row"))
        Nothing -> Left (ctx ++ ": alternative binding row needs formal spells")
      case mbResultReps binding of
        Just reps -> unless (reps == rbaResultReps alt)
          (Left (ctx ++ ": alternative result reps disagree with the binding row"))
        Nothing -> pure ()
      unless (length (rbaArgSpells alt) == rbaArity alt)
        (Left (ctx ++ ": alternative formal spells disagree with its arity"))
    (LM.KindCaf, Thunk) -> do
      unless (rbaArity alt == 0)
        (Left (ctx ++ ": thunk alternative needs zero arity"))
      unless (null (rbaArgSpells alt))
        (Left (ctx ++ ": thunk alternative needs no formal spells"))
    -- A forwarded row is a link-only kind, never an alternative
    -- carrier: refuse explicitly rather than by the generic arm.
    (LM.KindForwardFunction, _) ->
      Left (ctx ++ ": forwarded function kind is not a plan binding kind")
    _ -> Left (ctx ++ ": alternative kind disagrees with the binding row")
  unless (rbaInfoIndex alt == fromInteger (rbaLabel alt))
    (Left (ctx ++ ": alternative infos index disagrees with its label"))
  unless (0 <= rbaLabel alt && rbaLabel alt <= word32Max)
    (Left (ctx ++ ": alternative label out of range"))
  unless (0 <= toInteger (rbaArity alt) && toInteger (rbaArity alt) <= word32Max)
    (Left (ctx ++ ": alternative arity out of range"))
  case alt of
    RefAlgebraicBodyAlt{}->do
      unless (rbaKind alt==Function && rbaArity alt==1 && null (rbaCaptures alt)
        && rbaArgSpells alt==["lifted"] && rbaResultReps alt==["lifted"])
        (Left (ctx++": algebraic public entry must be FUNCTION1R"))
      validateAlgebraicInfoRows (rbaIdent alt) (rbaLabel alt) (bodyAltAlgebraicInfos alt)
    RefLexicalBodyAlt{}->do
      unless (rbaKind alt==Thunk && rbaArity alt==0 && null (rbaCaptures alt)
        && null (rbaArgSpells alt) && rbaResultReps alt==["lifted"])
        (Left (ctx++": lexical public entry must remain a closed THUNK0"))
      let entryRows=[row | row<-bodyAltLexicalInfos alt, isNothing (lexicalInfoFunction row)]
      validateLexicalInfoRowsWithLocals (rbaIdent alt) (rbaLabel alt)
        [lfiLabel row | row<-bodyAltLocalFunctionInfos alt]
        [(lfiIdentity row,lfiLabel row) | row<-bodyAltLocalFunctionInfos alt]
        (bodyAltLexicalInfos alt)
      validateLiteralUses (rbaLabel alt) entryRows (bodyAltLiteralUses alt)
      unless (null (bodyAltLocalFunctionInfos alt)) $ do
        let firstLocal=case reverse entryRows of
              row:_->lexicalInfoLabel row+1
              []->rbaLabel alt+1
        validateLocalFunctionInfoRows (rbaIdent alt) firstLocal (bodyAltLocalFunctionInfos alt)
    _->pure ()
  let privateRows=bodyAltPrivateInfos alt
  unless ((case alt of RefLetBodyAlt{} -> not (null privateRows); _ -> null privateRows)
      && (null privateRows || (rbaKind alt==Thunk && rbaArity alt==0
      && null (rbaCaptures alt) && null (rbaArgSpells alt)
      && map piOwner privateRows==replicate (length privateRows) (rbaIdent alt)
      && map piLabel privateRows==[rbaLabel alt+1..rbaLabel alt+toInteger (length privateRows)]
      && all (\row->toInteger (piInfoIndex row)==piLabel row && piLabel row<=2147483647
           && all (`elem` [0,1]) (piPath row)
           && (case piLocal row of
             AstIdent BindingEntity Nothing Nothing "v" name _ (Just ordinal) -> not (null name) && ordinal>=0 && ordinal<=2147483647
             _ -> False)) privateRows
      && hasNoDupsOn show (map piLocal privateRows)
      && hasNoDupsOn show (map piPath privateRows))))
    (Left (ctx ++ ": invalid private thunk entry placement"))
  let rs = bodyAltResumes alt
  -- See Note [Nested data dispatch with multi-save resumes] in
  -- ModuleRefCaseLower: unboxed pair multi-results deliver two
  -- incoming references, so the ordinary resume lane admits up to 63
  -- incoming refs (matching the saved-ref bound). The frozen
  -- word-result rows keep their exact shapes.
  unless (all (\x -> crLabel x > rbaLabel alt && crLabel x <= word32Max
      && crIncomingR x >= 0 && crIncomingR x <= 63 && crSavedR x >= 0 && crSavedR x <= 63
      && (case x of CaseResume{} -> True; CaseWordResume{} -> crSavedW x == 1 && crIncomingR x == 1 && crSavedR x == 0; CaseWordResultResume{} -> crIncomingW x == 1 && crIncomingR x == 0 && crSavedR x == 0)) rs
      && hasNoDupsOn id (map crLabel rs))
    (Left (ctx ++ ": invalid case resume placement"))
  mapM_ (requireMemberSet (ctx ++ ".refs") bothSet) (rbaRefs alt)
  mapM_ (requireMemberSet (ctx ++ ".captures") bothSet) (rbaCaptures alt)
