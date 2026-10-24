-- SPDX-License-Identifier: Apache-2.0
-- | Finished-module emission request v1: the Haskell-owned whole-module
-- contract consumed by the mechanical Java ClassFile API writer.
--
-- A request covers ONE module completely (@coverage@ is always @"full"@;
-- anything else refuses). Every supported binding of the module ships as
-- a complete 'Plan' in the exact 'PlanModel' wire shape, so the Java
-- side replays each binding with the existing single-plan consumer and
-- emits only fixed CodeABI constructor/run/info boilerplate plus the
-- explicit tables below. Java must never infer STG semantics, call the
-- reader/admission/codegen, or use opaque callbacks to fill gaps: a
-- missing table entry or an uncovered worker refuses here first.
--
-- The normatives are docs/adr/0030-module-request-v1.md (this envelope)
-- and docs/adr/0026-whole-method-plan-v1.md (each binding body).
-- Canonical JSON has sorted keys at every level by construction; the
-- decoder refuses any extra, missing, or duplicated key.
module ModuleRequest
  ( moduleSchema
  , moduleProfile
  , moduleCoverage
  , BindingKind (..)
  , ModuleBinding (..)
  , StaticEntry (..)
  , CafEntry (..)
  , ConstructorLayout (..)
  , ConstructorEntry (..)
  , LiteralEntry (..)
  , ModuleRequest (..)
  , encodeModuleRequest
  , encodeModuleRequestValue
  , parseModuleRequest
  , decodeModuleRequest
  , validateModuleRequest
  ) where

import Control.Monad (unless)
import Data.List (nub)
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
  , decodeWorker
  , encodePlanValue
  , encodeWorker
  , exactKeys
  , field
  , renderJson
  , validatePlan
  )

-- | Required @module_schema@ value.
moduleSchema :: Integer
moduleSchema = 1

-- | Required wire profile tag.
moduleProfile :: String
moduleProfile = "mplan-module-v1"

-- | Required coverage marker. Only whole-module requests exist in v1.
moduleCoverage :: String
moduleCoverage = "full"

-- | Closed binding body classes. Anything outside these refuses at the
-- producer: foreign imports, dynamic calls and unlowered primops never
-- reach the wire.
data BindingKind
  = BFunction
  | BThunk
  | BConstructor
  | BCaf
  | BStatic
  deriving (Eq, Show)

-- | One supported module binding with its owned lowered body.
data ModuleBinding = ModuleBinding
  { mbWorker :: WorkerIdent
  , mbKind :: BindingKind
  , mbPlan :: Plan
  } deriving (Eq, Show)

-- | One static (top-level unlifted or pinned) definition with its body.
data StaticEntry = StaticEntry
  { seWorker :: WorkerIdent
  , sePlan :: Plan
  } deriving (Eq, Show)

-- | One constant applicative form with its evaluated body.
data CafEntry = CafEntry
  { ceWorker :: WorkerIdent
  , cePlan :: Plan
  } deriving (Eq, Show)

-- | Closed constructor layout: field representation spellings, or an
-- unboxed layout spelling. Both spellings come from the pinned JSTG
-- vocabulary; anything else refuses at decode.
data ConstructorLayout
  = FieldReps [String]
  | UnboxedRep String
  deriving (Eq, Show)

-- | One data constructor of the module.
data ConstructorEntry = ConstructorEntry
  { coUnit :: String
  , coModule :: String
  , coName :: String
  , coTag :: Integer
  , coArity :: Integer
  , coLayout :: ConstructorLayout
  } deriving (Eq, Show)

-- | One literal referenced by binding bodies. @litKind@ is one of
-- @string@, @number@, @char@, @addr@, @float-bits@, @double-bits@ or
-- @label@; the value is the canonical spelling (empty refuses).
data LiteralEntry = LiteralEntry
  { litKind :: String
  , litValue :: String
  } deriving (Eq, Show)

-- | Finished whole-module request. @mrEntry@ must resolve to one of the
-- binding or CAF workers; worker identities are unique across bindings,
-- statics and CAFs.
data ModuleRequest = ModuleRequest
  { mrUnit :: String
  , mrModule :: String
  , mrEntry :: WorkerIdent
  , mrDocHash :: String
  , mrSrcHash :: String
  , mrImports :: [String]
  , mrStatics :: [StaticEntry]
  , mrCafs :: [CafEntry]
  , mrConstructors :: [ConstructorEntry]
  , mrLiterals :: [LiteralEntry]
  , mrBindings :: [ModuleBinding]
  , mrLinkRefs :: [String]
  } deriving (Eq, Show)

-- | Canonical JSON text of the whole request. Key order is sorted at
-- every level by construction.
encodeModuleRequest :: ModuleRequest -> String
encodeModuleRequest = renderJson . encodeModuleRequestValue

-- | The whole request as a JSON value, for embedding and testing.
-- Rendering and key order are exactly 'encodeModuleRequest'.
encodeModuleRequestValue :: ModuleRequest -> PJson
encodeModuleRequestValue r =
  PObj
    [ ("bindings", PArr (map encodeBinding (mrBindings r)))
    , ("cafs", PArr (map encodeCaf (mrCafs r)))
    , ("constructors", PArr (map encodeConstructor (mrConstructors r)))
    , ("coverage", PStr moduleCoverage)
    , ("doc_sha256", PStr (mrDocHash r))
    , ("entry", encodeWorker (mrEntry r))
    , ("imports", PArr (map PStr (mrImports r)))
    , ("link_refs", PArr (map PStr (mrLinkRefs r)))
    , ("literals", PArr (map encodeLiteral (mrLiterals r)))
    , ("module", PStr (mrModule r))
    , ("module_schema", PInt moduleSchema)
    , ("profile", PStr moduleProfile)
    , ("source_sha256", PStr (mrSrcHash r))
    , ("statics", PArr (map encodeStatic (mrStatics r)))
    , ("unit", PStr (mrUnit r))
    ]

-- | Parse canonical request text strictly.
parseModuleRequest :: String -> Either String ModuleRequest
parseModuleRequest text = parseJson text >>= decodeModuleRequest

-- | Strict decoding: exact keys everywhere, no extras. Coverage must be
-- @"full"@ and the schema/profile constants must match.
decodeModuleRequest :: JVal -> Either String ModuleRequest
decodeModuleRequest val = do
  kvs <- asObj "request" val
  exact <-
    exactKeys
      "request"
      [ "bindings", "cafs", "constructors", "coverage", "doc_sha256"
      , "entry", "imports", "link_refs", "literals", "module"
      , "module_schema", "profile", "source_sha256", "statics", "unit"
      ]
      kvs
  schema <- field "module_schema" exact >>= asInt "request.module_schema"
  unlessEq "request.module_schema" schema moduleSchema
  profile <- field "profile" exact >>= asStr "request.profile"
  unlessEq "request.profile" profile moduleProfile
  coverage <- field "coverage" exact >>= asStr "request.coverage"
  unlessEq "request.coverage" coverage moduleCoverage
  unit <- field "unit" exact >>= asStr "request.unit"
  modul <- field "module" exact >>= asStr "request.module"
  entry <- field "entry" exact >>= decodeWorker "request.entry"
  docHash <- field "doc_sha256" exact >>= asStr "request.doc_sha256"
  srcHash <- field "source_sha256" exact >>= asStr "request.source_sha256"
  imports <- field "imports" exact >>= asArr "request.imports" >>= mapM (asStr "request.imports[]")
  statics <- field "statics" exact >>= asArr "request.statics" >>= mapM (decodeStatic "request.statics[]")
  cafs <- field "cafs" exact >>= asArr "request.cafs" >>= mapM (decodeCaf "request.cafs[]")
  constructors <-
    field "constructors" exact >>= asArr "request.constructors"
      >>= mapM (decodeConstructor "request.constructors[]")
  literals <-
    field "literals" exact >>= asArr "request.literals"
      >>= mapM (decodeLiteral "request.literals[]")
  bindings <-
    field "bindings" exact >>= asArr "request.bindings"
      >>= mapM (decodeBinding "request.bindings[]")
  linkRefs <- field "link_refs" exact >>= asArr "request.link_refs" >>= mapM (asStr "request.link_refs[]")
  pure
    (ModuleRequest unit modul entry docHash srcHash imports statics cafs
      constructors literals bindings linkRefs)

-- | Structural validation after decoding: hashes, names, entry
-- resolution, uniqueness, table shapes, and every embedded plan.
validateModuleRequest :: ModuleRequest -> Either String ()
validateModuleRequest r = do
  nonempty "request.unit" (mrUnit r)
  nonempty "request.module" (mrModule r)
  nonempty "request.doc_sha256" (mrDocHash r)
  nonempty "request.source_sha256" (mrSrcHash r)
  mapM_ (nonempty "request.imports[]") (mrImports r)
  mapM_ (nonempty "request.link_refs[]") (mrLinkRefs r)
  let workers =
        map mbWorker (mrBindings r)
          ++ map seWorker (mrStatics r)
          ++ map ceWorker (mrCafs r)
  unique "request worker identities" (map workerKey workers)
  unless (mrEntry r `elem` (map mbWorker (mrBindings r) ++ map ceWorker (mrCafs r)))
    (Left "request.entry does not resolve to a binding or CAF worker")
  mapM_ validateStatic (mrStatics r)
  mapM_ validateCaf (mrCafs r)
  mapM_ validateConstructor (mrConstructors r)
  mapM_ validateLiteral (mrLiterals r)
  mapM_ (validatePlan . mbPlan) (mrBindings r)

workerKey :: WorkerIdent -> (String, String, String, String)
workerKey w = (wUnit w, wModule w, wName w, wNs w)

nonempty :: String -> String -> Either String ()
nonempty ctx text
  | null text = Left ("empty string at " ++ ctx)
  | otherwise = Right ()

unique :: Eq a => String -> [a] -> Either String ()
unique ctx values
  | length (nub values) == length values = Right ()
  | otherwise = Left ("duplicated entry at " ++ ctx)

unlessEq :: (Eq a, Show a) => String -> a -> a -> Either String ()
unlessEq ctx got want
  | got == want = Right ()
  | otherwise = Left ("unexpected " ++ ctx ++ ": " ++ show got)

encodeBinding :: ModuleBinding -> PJson
encodeBinding b =
  PObj
    [ ("kind", PStr (renderKind (mbKind b)))
    , ("plan", encodePlanValue (mbPlan b))
    ]

decodeBinding :: String -> JVal -> Either String ModuleBinding
decodeBinding ctx val = do
  kvs <- asObj ctx val
  exact <- exactKeys ctx ["kind", "plan"] kvs
  kind <- field "kind" exact >>= parseKind (ctx ++ ".kind")
  plan <- field "plan" exact >>= decodePlan
  pure (ModuleBinding (pWorker plan) kind plan)

renderKind :: BindingKind -> String
renderKind BFunction = "function"
renderKind BThunk = "thunk"
renderKind BConstructor = "constructor"
renderKind BCaf = "caf"
renderKind BStatic = "static"

parseKind :: String -> JVal -> Either String BindingKind
parseKind ctx val = do
  raw <- asStr ctx val
  case raw of
    "function" -> Right BFunction
    "thunk" -> Right BThunk
    "constructor" -> Right BConstructor
    "caf" -> Right BCaf
    "static" -> Right BStatic
    _ -> Left ("unknown binding kind at " ++ ctx ++ ": " ++ raw)

encodeStatic :: StaticEntry -> PJson
encodeStatic s =
  PObj
    [ ("plan", encodePlanValue (sePlan s))
    , ("worker", encodeWorker (seWorker s))
    ]

decodeStatic :: String -> JVal -> Either String StaticEntry
decodeStatic ctx val = do
  kvs <- asObj ctx val
  exact <- exactKeys ctx ["plan", "worker"] kvs
  plan <- field "plan" exact >>= decodePlan
  worker <- field "worker" exact >>= decodeWorker (ctx ++ ".worker")
  unlessEq (ctx ++ ".worker") worker (pWorker plan)
  pure (StaticEntry worker plan)

validateStatic :: StaticEntry -> Either String ()
validateStatic s = validatePlan (sePlan s)

encodeCaf :: CafEntry -> PJson
encodeCaf c =
  PObj
    [ ("plan", encodePlanValue (cePlan c))
    , ("worker", encodeWorker (ceWorker c))
    ]

decodeCaf :: String -> JVal -> Either String CafEntry
decodeCaf ctx val = do
  kvs <- asObj ctx val
  exact <- exactKeys ctx ["plan", "worker"] kvs
  plan <- field "plan" exact >>= decodePlan
  worker <- field "worker" exact >>= decodeWorker (ctx ++ ".worker")
  unlessEq (ctx ++ ".worker") worker (pWorker plan)
  pure (CafEntry worker plan)

validateCaf :: CafEntry -> Either String ()
validateCaf c = validatePlan (cePlan c)

encodeConstructor :: ConstructorEntry -> PJson
encodeConstructor c =
  PObj
    [ ("arity", PInt (coArity c))
    , ("layout", encodeLayout (coLayout c))
    , ("module", PStr (coModule c))
    , ("name", PStr (coName c))
    , ("tag", PInt (coTag c))
    , ("unit", PStr (coUnit c))
    ]

decodeConstructor :: String -> JVal -> Either String ConstructorEntry
decodeConstructor ctx val = do
  kvs <- asObj ctx val
  exact <- exactKeys ctx ["arity", "layout", "module", "name", "tag", "unit"] kvs
  arity <- field "arity" exact >>= asInt (ctx ++ ".arity")
  layout <- field "layout" exact >>= decodeLayout (ctx ++ ".layout")
  modul <- field "module" exact >>= asStr (ctx ++ ".module")
  name <- field "name" exact >>= asStr (ctx ++ ".name")
  tag <- field "tag" exact >>= asInt (ctx ++ ".tag")
  unit <- field "unit" exact >>= asStr (ctx ++ ".unit")
  pure (ConstructorEntry unit modul name tag arity layout)

validateConstructor :: ConstructorEntry -> Either String ()
validateConstructor c = do
  nonempty "request.constructors[].unit" (coUnit c)
  nonempty "request.constructors[].module" (coModule c)
  nonempty "request.constructors[].name" (coName c)
  unless (coTag c >= 0) (Left "negative constructor tag")
  unless (coArity c >= 0) (Left "negative constructor arity")
  case coLayout c of
    FieldReps reps -> mapM_ (nonempty "request.constructors[].layout.reps[]") reps
    UnboxedRep spelling -> nonempty "request.constructors[].layout.spelling" spelling

encodeLayout :: ConstructorLayout -> PJson
encodeLayout (FieldReps reps) = PObj [("form", PStr "fields"), ("reps", PArr (map PStr reps))]
encodeLayout (UnboxedRep spelling) = PObj [("form", PStr "unboxed"), ("spelling", PStr spelling)]

decodeLayout :: String -> JVal -> Either String ConstructorLayout
decodeLayout ctx val = do
  kvs <- asObj ctx val
  form <- field "form" kvs >>= asStr (ctx ++ ".form")
  case form of
    "fields" -> do
      exact <- exactKeys ctx ["form", "reps"] kvs
      reps <- field "reps" exact >>= asArr (ctx ++ ".reps") >>= mapM (asStr (ctx ++ ".reps[]"))
      pure (FieldReps reps)
    "unboxed" -> do
      exact <- exactKeys ctx ["form", "spelling"] kvs
      spelling <- field "spelling" exact >>= asStr (ctx ++ ".spelling")
      pure (UnboxedRep spelling)
    _ -> Left ("unknown constructor layout form at " ++ ctx ++ ": " ++ form)

encodeLiteral :: LiteralEntry -> PJson
encodeLiteral l = PObj [("kind", PStr (litKind l)), ("value", PStr (litValue l))]

decodeLiteral :: String -> JVal -> Either String LiteralEntry
decodeLiteral ctx val = do
  kvs <- asObj ctx val
  exact <- exactKeys ctx ["kind", "value"] kvs
  kind <- field "kind" exact >>= asStr (ctx ++ ".kind")
  value <- field "value" exact >>= asStr (ctx ++ ".value")
  unless (kind `elem` literalKinds) (Left ("unknown literal kind at " ++ ctx ++ ": " ++ kind))
  nonempty (ctx ++ ".value") value
  pure (LiteralEntry kind value)

validateLiteral :: LiteralEntry -> Either String ()
validateLiteral l = do
  unless (litKind l `elem` literalKinds) (Left ("unknown literal kind: " ++ litKind l))
  nonempty "request.literals[].value" (litValue l)

-- | Closed literal kinds. Anything else is a producer refusal, never a
-- silent generic literal.
literalKinds :: [String]
literalKinds = ["string", "number", "char", "addr", "float-bits", "double-bits", "label"]
