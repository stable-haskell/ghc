-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Generic native module collection seam: the one additive
-- module-profile/carrier interface joining the delivered pure plan
-- families to generic native module production.
--
-- The pure lanes ('PlanRoute' projectors, 'FinishedBodyAdapter',
-- 'ModuleProduce') already admit real modules structurally, but each
-- pins its own end: 'ModuleProduce' numbers bindings per binding while
-- the emitter backend keys block plans per block, and 'ModuleScaffold'
-- plus 'ModuleCodeWriter' pin the exact Hello five-method/zero-word
-- geometry. This module is the shared middle that neither end owns:
--
-- * 'nativeUniqueAdmitted' admits each native exactly once over
--   complete full identities from the REAL resolved source document
--   (the bound validated JSTG inventory at admission, never another
--   producer list);
-- * 'binaryOwner' builds the generated-class owner in slash binary
--   form, never raw @A.B@ (the finished-method validator refuses
--   dotted owners);
-- * 'nativeBankGeometry' maps declared formal spells to the native
--   physical/formal bank geometry with VOID erasure (an erased formal
--   counts toward the formal arity but rides no physical word or
--   reference; the fixed @w0,w1->w0@ banks stay with the plan lanes):
--   lifted, unlifted, boxed, address and vector spells ride the
--   reference bank under the established @Jstg.Rep@ bank semantics,
--   unboxed machine words ride the word bank, and unknown spells
--   refuse instead of defaulting to a bank. CAFs never pass the
--   nonempty spell gate: they take 'cafBankGeometry' (formal 0, no
--   physical traffic) directly;
-- * 'CollectionMethod'/'collectionInfo' allocate the module-global
--   labels and Info records (one info per entry method, index IS the
--   global label);
-- * 'CollectionGeometry' serializes the shared carriers, registration
--   and declarations (owner, entry label, per-method placements,
--   imports/statics/data tables) through one additive
--   module-profile/carrier interface both the Haskell join and the
--   Java writer consume.
--
-- Scope fences, stated once so no later seam can misread them: resolved
-- tail transfers (v1.5 @get_own_info@/@put_next@) and reserve/resume
-- frames (v1.11) do NOT join here -- a method carrying them refuses at
-- adaptation with its owning seam named, and 'nativeBankGeometry' pins
-- saved counts and full-width capture to zero/False. The first useful
-- consumer is a real NOINLINE @Int#@ worker CALLED by @Main@ (plus its
-- wrapper and the entry wrapper with full wrapper attribution): the
-- structural carrier already resolves sibling calls, so this seam only
-- has to not refuse that shape -- several own-code bindings, a call
-- graph among them, nonzero word geometry, general tables, one entry.
-- Handbuilt plans and source-only tests are not proof, but the seam
-- must be able to carry it, which is what the placement and geometry
-- gates below pin. Selection into the collection is document-driven:
-- 'collectEntryMethods' admits the bound document inventory and
-- demands every placed entry resolve to exactly one admitted full
-- identity whose embedded plan worker and module-global label agree,
-- so bodies join against their real document, identity and context
-- instead of a caller list.
module ModuleCollection
  ( collectionSchema
  , collectionProfile
  , collectionCoverage
  , AdmittedBinding
  , abIdentity
  , abExported
  , nativeUniqueAdmitted
  , admitTopIdentity
  , entitySpelling
  , binaryOwner
  , BankGeometry (..)
  , nativeBankGeometry
  , cafBankGeometry
  , CollectionMethod (..)
  , collectionInfo
  , CollectionGeometry (..)
  , collectionPlacements
  , collectEntryMethods
  , collectionGeometry
  , encodeCollectionGeometry
  , encodeCollectionGeometryValue
  , parseCollectionGeometry
  , decodeCollectionGeometry
  ) where

import Control.Monad (foldM, unless)
import Data.List (nub)
import qualified LinkMetadata as LM
import FinishedMethod (InfoKind (..), MethodInfo (..))
import Jstg.Ast
  ( AstBind (AstBind)
  , AstBinder
  , AstDoc
  , AstItem (AstBindGroup, AstString)
  , Entity (BindingEntity, ConstructorEntity, TyconEntity)
  , astItems
  , binderExported
  , binderIdent
  , identEntity
  , identModule
  , identName
  , identNamespace
  , identOrdinal
  , identParent
  , identUnit
  )
import Jstg.Json (JVal, parseJson)
import ModuleBody (decodeIdentity, encodeIdentity)
import ModuleRequest
  ( ModuleRequest
  , mbArgReps
  , mbBody
  , mbId
  , mbKind
  , mbLabel
  , mrBindings
  , mrImports
  , mrModule
  , mrProgramEntry
  , mrStatics
  , mrUnit
  , peWorker
  )
import PlanModel
  ( MethodRef (mName)
  , PJson (..)
  , Plan
  , WorkerIdent (..)
  , asArr
  , asInt
  , asObj
  , asStr
  , field
  , pMethod
  , pWorker
  , renderJson
  )

-- | Required collection schema version. Version 1 is the first
-- generic native module profile; it moves only with consequential
-- review, exactly like the method and request schemas.
collectionSchema :: Integer
collectionSchema = 1

-- | Required wire profile tag for the generic collection geometry,
-- distinct from the finished-method, module-request and envelope
-- profiles so no consumer can mistake one carrier for another.
collectionProfile :: String
collectionProfile = "finished-collection-v1"

-- | Required coverage marker. Only whole collections exist: the
-- inventory agrees, every placed method resolves, and no refused row
-- is ever emitted.
collectionCoverage :: String
collectionCoverage = "full"

-- | One natively admitted top-level item: its complete full identity
-- plus the compiler-recorded exported flag. Ordinal and parent are the
-- parts only local binders omit, so they are carried, never refused,
-- apart from the wire int32 bound the manifest codec pins.
data AdmittedBinding = AdmittedBinding
  { abIdentity :: LM.Identity
  , abExported :: Bool
  } deriving (Eq, Show)

-- | Admit the bound document's top-level inventory: string items and
-- singleton bind groups, in document order, each exactly once. Every
-- identity is complete (unit, module, name and namespace present) with
-- the exported flag present; anything else -- a foreign or local
-- binder, a non-singleton group, a missing flag, a duplicate full
-- identity -- refuses with 'Left'. The inventory comes from the REAL
-- resolved source document passed in, never from another producer
-- list, so a co-omitted or duplicated entry cannot pass.
nativeUniqueAdmitted :: AstDoc -> Either String [AdmittedBinding]
nativeUniqueAdmitted doc = do
  bound <- mapM admitItem (astItems doc)
  let keys = map (LM.identityKey . abIdentity) bound
  unless (length (nub keys) == length keys)
    (Left "native admission is not unique: a top-level identity is bound more than once")
  pure bound
  where
    admitItem (AstString binder _) =
      uncurry AdmittedBinding <$> admitTopIdentity "native admission.string item" binder
    admitItem (AstBindGroup _ binds) = case binds of
      [AstBind binder _] ->
        uncurry AdmittedBinding <$> admitTopIdentity "native admission.binding" binder
      _ -> Left "native admission supports only singleton bind groups"

-- | The complete-identity gate one top-level binder must pass: unit,
-- module, name and namespace present, then the full seven-field
-- identity plus the compiler-recorded exported flag. An absent flag
-- refuses rather than guessing root membership. This is the single
-- source of truth the structural producer reuses, so the two gates
-- cannot drift.
admitTopIdentity :: String -> AstBinder -> Either String (LM.Identity, Bool)
admitTopIdentity ctx binder = do
  let ident = binderIdent binder
  unit <- requireField (ctx ++ ".unit") (identUnit ident)
  modul <- requireField (ctx ++ ".module") (identModule ident)
  unless (not (null (identName ident))) (Left (ctx ++ ": empty name"))
  unless (not (null (identNamespace ident))) (Left (ctx ++ ": empty namespace"))
  let full = LM.Identity (entitySpelling (identEntity ident)) unit modul
        (identName ident) (identNamespace ident)
        (fmap fromInteger (identOrdinal ident)) (identParent ident)
  exported <- case binderExported binder of
    Just flag -> Right flag
    Nothing -> Left ("binding lacks the compiler-recorded exported flag: " ++ LM.identityKey full)
  pure (full, exported)

-- | One missing enclosing field on an admitted binder.
requireField :: String -> Maybe String -> Either String String
requireField ctx (Just text)
  | not (null text) = Right text
requireField ctx _ = Left ("admitted binder lacks " ++ ctx)

-- | Entity spelling shared with the structural producer: the manifest
-- key vocabulary both lanes admit.
entitySpelling :: Entity -> String
entitySpelling BindingEntity = "binding"
entitySpelling ConstructorEntity = "constructor"
entitySpelling TyconEntity = "tycon"

-- | Native physical/formal bank geometry for one placed method: the
-- declared formal arity, the incoming word/ref counts, the saved
-- word/ref counts, and the full-width capture flag. The declared
-- arity counts every formal including VOID-erased ones (the observed
-- @main1@ shape is formal 1 with zero physical traffic); saved counts
-- and full-width capture stay pinned to zero and 'False' on this seam
-- because explicit stacks and frame captures join with the v1.11
-- reserve/resume frame seam, never here.
data BankGeometry = BankGeometry
  { bgFormalArity :: Int
  , bgIncomingW :: Int
  , bgIncomingR :: Int
  , bgSavedW :: Int
  , bgSavedR :: Int
  , bgCaptureFullWidth :: Bool
  } deriving (Eq, Show)

-- | Generated-class owner for one module: @hs/<unit>/<module>@ with
-- dotted module segments in binary slash form, never raw @A.B@. The
-- finished-method validator ('isMethodOwner') refuses dotted owners,
-- so a dotted declaring module (for example @GHC.Internal.CString@)
-- maps to @GHC/Internal/CString@ here and everywhere an owner is
-- built or compared.
binaryOwner :: String -> String -> String
binaryOwner unit modul = "hs/" ++ unit ++ "/" ++ map slash modul
  where
    slash '.' = '/'
    slash c = c

-- | Map declared formal representation spells to bank geometry. Each
-- spell is one formal position so positions stay aligned with the
-- declared arity: @"void"@ is erased before any machine emission and
-- rides neither bank; lifted, unlifted and boxed values, addresses
-- and @vec:N:E@ vectors ride the reference bank (they are heap
-- references under the established @Jstg.Rep@ bank semantics, and the
-- statics table carries them as @Object@); the unboxed machine-word
-- spellings ride the word bank (unboxed machine words stay on the
-- plan lanes' fixed banks). Anything else refuses instead of
-- defaulting to a bank. Saved counts and full-width capture pin to
-- zero and 'False' because explicit stacks and frame captures join
-- with the v1.11 reserve/resume frame seam, never here.
nativeBankGeometry :: LM.Identity -> [String] -> Either String BankGeometry
nativeBankGeometry ident spells = do
  unless (not (null spells))
    (Left ("formal spell list is empty: " ++ LM.prettyIdentity ident))
  (liveW, liveR) <- foldM count (0, 0) spells
  pure (BankGeometry (length spells) liveW liveR 0 0 False)
  where
    count (w, r) "void" = Right (w, r)
    count (w, r) rep
      | rep `elem` ["lifted", "unlifted", "boxed", "addr"] || isVecRep rep =
          Right (w, r + 1)
      | rep `elem` ["int", "int8", "int16", "int32", "int64"
                   , "word", "word8", "word16", "word32", "word64"
                   , "float", "double"] = Right (w + 1, r)
      | otherwise =
          Left ("formal spelling without a bank mapping: " ++ rep
            ++ " (" ++ LM.prettyIdentity ident ++ ")")
    isVecRep ('v' : 'e' : 'c' : ':' : _) = True
    isVecRep _ = False

-- | Bank geometry of one CAF cell: formal 0 with no physical traffic
-- and no capture. CAFs take no formals, so they never pass the
-- nonempty spell gate above; the placement below assigns this
-- geometry directly.
cafBankGeometry :: BankGeometry
cafBankGeometry = BankGeometry 0 0 0 0 0 False

-- | One placed entry method: its full binding identity, its
-- module-global label (the method name is @"b"@ plus this label), its
-- info kind, and its bank geometry. The kind comes from the binding
-- kind (functions are FUNCTION, CAFs are THUNK); RETURN_POINT infos
-- belong to the v1.11 frame seam and never appear in a placement.
data CollectionMethod = CollectionMethod
  { cmBinding :: LM.Identity
  , cmLabel :: Integer
  , cmKind :: InfoKind
  , cmGeometry :: BankGeometry
  } deriving (Eq, Show)

-- | Allocate the method's Info record from its placement: the index IS
-- the module-global label (so the @run@ dispatcher, the @infos@ array
-- fill and the method name stay in one agreement), the name is the
-- owning method name, and every lane count replays the bank geometry.
-- The shared physical-entry convention (@e@) stays with the Hello tail
-- seam; generic methods are named after their own global label.
collectionInfo :: CollectionMethod -> MethodInfo
collectionInfo cm = MethodInfo
  { miIndex = fromInteger (cmLabel cm)
  , miKind = cmKind cm
  , miName = "b" ++ show (cmLabel cm)
  , miFormalArity = bgFormalArity geo
  , miIncomingW = bgIncomingW geo
  , miIncomingR = bgIncomingR geo
  , miSavedW = bgSavedW geo
  , miSavedR = bgSavedR geo
  , miCaptureFullWidth = bgCaptureFullWidth geo
  }
  where
    geo = cmGeometry cm

-- | The shared collection carriers, registration and declarations for
-- one module: the generated-class owner, the whole-program entry
-- label, one placement per entry method in module-global order, the
-- imports and statics tables, and the data bindings in document order.
-- This is the one additive interface both the Haskell join and the
-- Java writer consume, so the two sides cannot drift.
data CollectionGeometry = CollectionGeometry
  { cgOwner :: String
  , cgEntryLabel :: Integer
  , cgMethods :: [CollectionMethod]
  , cgImports :: [LM.Identity]
  , cgStatics :: [LM.Identity]
  , cgData :: [LM.Identity]
  } deriving (Eq, Show)

-- | Place every planned binding of a validated request: functions take
-- their declared formal spells through 'nativeBankGeometry', CAFs
-- take 'cafBankGeometry' directly (formal 0, no physical traffic: the
-- nonempty spell gate stays a function-only gate, so CAF placement
-- can never fail it), and anything without an embedded entry plan or
-- module-global label, or of a non-planned kind, refuses. Bindings
-- and labels must each be distinct full identities and module-global
-- labels; the request validator already pins both, and this re-pins
-- them at the seam boundary.
collectionPlacements :: ModuleRequest -> Either String [CollectionMethod]
collectionPlacements req = do
  methods <- mapM placement [binding | binding <- mrBindings req, hasEntryPlan binding]
  let keys = map (LM.identityKey . cmBinding) methods
  unless (length (nub keys) == length keys)
    (Left "collection methods are not distinct full identities")
  let labels = map cmLabel methods
  unless (length (nub labels) == length labels)
    (Left "collection labels are not distinct module-global labels")
  pure methods
  where
    hasEntryPlan binding = case mbBody binding of
      Just _ -> True
      Nothing -> False
    placement binding = do
      let ident = mbId binding
          ctx = "collection placement (" ++ LM.prettyIdentity ident ++ ")"
      label <- case mbLabel binding of
        Just placed -> Right placed
        Nothing -> Left (ctx ++ ": planned binding without a module-global label")
      kind <- case mbKind binding of
        LM.KindFunction -> Right Function
        LM.KindCaf -> Right Thunk
        _ -> Left (ctx ++ ": placement needs a planned function or CAF kind")
      geo <- case mbKind binding of
        LM.KindFunction -> case mbArgReps binding of
          Just spells -> nativeBankGeometry ident spells
          Nothing -> Left (ctx ++ ": function placement needs formal spellings")
        LM.KindCaf -> Right cafBankGeometry
        _ -> Left (ctx ++ ": placement needs a planned function or CAF kind")
      pure (CollectionMethod ident label kind geo)

-- | Collect the bound backend entry plans with their allocated infos:
-- one (binding, module-global label, entry plan, single info) per
-- placement, each plan exactly the request's embedded entry plan.
-- Selection is document-driven: the bound document inventory admits
-- every placed entry by full identity, and each plan's worker and
-- module-global label must agree, so bodies join against their real
-- document, identity and context instead of a caller list. The join
-- adapts these per content (pure bodies through the pure adapter,
-- tail wrappers through the resolved-target template, frames refused
-- on their seam) and demands byte equality with the supplied
-- methods, so a method adapted under one layout can never join an
-- assembly bound to another.
collectEntryMethods :: AstDoc -> ModuleRequest -> Either String [(LM.Identity, Integer, Plan, [MethodInfo])]
collectEntryMethods doc req = do
  admitted <- nativeUniqueAdmitted doc
  methods <- collectionPlacements req
  mapM (entryOf admitted) methods
  where
    entryOf inventory cm = case [binding | binding <- mrBindings req, mbId binding == cmBinding cm] of
      [binding] -> case mbBody binding of
        Just plan -> do
          verifyEntrySelection inventory (cmBinding cm) (cmLabel cm) plan
          Right (cmBinding cm, cmLabel cm, plan, [collectionInfo cm])
        Nothing -> Left ("collection placement without an embedded entry plan: "
          ++ LM.prettyIdentity (cmBinding cm))
      _ -> Left ("collection placement without exactly one binding row: "
        ++ LM.prettyIdentity (cmBinding cm))

-- | Document-driven selection for one placement: the placed identity
-- must be exactly one admitted document binding (full seven-field
-- identity, never a bare name), the embedded plan's worker must agree
-- with that identity on unit, module, name and namespace, and the
-- plan's method name must be the module-global @"b"@-label. A plan
-- recorded under a foreign layout, or a placement naming no document
-- binding, refuses here.
verifyEntrySelection :: [AdmittedBinding] -> LM.Identity -> Integer -> Plan -> Either String ()
verifyEntrySelection admitted ident label plan = do
  unless (ident `elem` map abIdentity admitted)
    (Left ("collection entry is not an admitted document binding: "
      ++ LM.prettyIdentity ident))
  let worker = pWorker plan
  unless (LM.identUnit ident == wUnit worker
      && LM.identModule ident == wModule worker
      && LM.identName ident == wName worker
      && LM.identNs ident == wNs worker)
    (Left ("collection entry plan worker disagrees with the placed identity: "
      ++ LM.prettyIdentity ident))
  unless (mName (pMethod plan) == "b" ++ show label)
    (Left ("collection entry plan method is not the module-global label: "
      ++ LM.prettyIdentity ident))

-- | Derive the whole shared geometry from a validated request: the
-- generated-class owner, the program entry's placed label, one
-- placement per entry method, and the imports, statics and data tables
-- in request order. An entry-less library refuses here: emitting a
-- @run@ dispatcher without a recorded entry invents dispatch, so
-- entry-less collections join without entry on a later seam.
collectionGeometry :: ModuleRequest -> Either String CollectionGeometry
collectionGeometry req = do
  methods <- collectionPlacements req
  entry <- case mrProgramEntry req of
    Nothing -> Left ("collection entry needs the recorded program entry: "
      ++ "entry-less libraries join without entry on a later seam")
    Just recorded -> case [cmLabel cm | cm <- methods, cmBinding cm == peWorker recorded] of
      [label] -> Right label
      _ -> Left "collection entry worker is not exactly one placed method"
  pure (CollectionGeometry
    { cgOwner = binaryOwner (mrUnit req) (mrModule req)
    , cgEntryLabel = entry
    , cgMethods = methods
    , cgImports = map LM.importId (mrImports req)
    , cgStatics = map LM.staticEntryId (mrStatics req)
    , cgData = [mbId binding | binding <- mrBindings req, isData binding]
    })
  where
    isData binding = case mbKind binding of
      LM.KindAddr -> True
      LM.KindStatic -> True
      _ -> False

-- | Canonical wire bytes for one collection geometry.
encodeCollectionGeometry :: CollectionGeometry -> String
encodeCollectionGeometry = renderJson . encodeCollectionGeometryValue

-- | Geometry as a JSON value, for embedding and testing. Key order is
-- sorted at every level by construction.
encodeCollectionGeometryValue :: CollectionGeometry -> PJson
encodeCollectionGeometryValue geo = PObj
  [ ("collection_schema", PInt collectionSchema)
  , ("coverage", PStr collectionCoverage)
  , ("data_bindings", PArr (map encodeIdentity (cgData geo)))
  , ("entry_label", PInt (cgEntryLabel geo))
  , ("imports", PArr (map encodeIdentity (cgImports geo)))
  , ("methods", PArr (map encodeCollectionMethod (cgMethods geo)))
  , ("owner", PStr (cgOwner geo))
  , ("profile", PStr collectionProfile)
  , ("statics", PArr (map encodeIdentity (cgStatics geo)))
  ]

-- | One placement as a JSON value.
encodeCollectionMethod :: CollectionMethod -> PJson
encodeCollectionMethod cm = PObj
  [ ("binding", encodeIdentity (cmBinding cm))
  , ("formal_arity", PInt (toInteger (bgFormalArity geo)))
  , ("incoming_r", PInt (toInteger (bgIncomingR geo)))
  , ("incoming_w", PInt (toInteger (bgIncomingW geo)))
  , ("kind", PStr (renderCollectionKind (cmKind cm)))
  , ("label", PInt (cmLabel cm))
  ]
  where
    geo = cmGeometry cm

-- | Placement kind spelling, mirroring the finished-method vocabulary
-- so both carriers decode through the same words.
renderCollectionKind :: InfoKind -> String
renderCollectionKind Thunk = "thunk"
renderCollectionKind ReturnPoint = "return-point"
renderCollectionKind Function = "function"

-- | Parse canonical wire bytes, then decode and validate.
parseCollectionGeometry :: String -> Either String CollectionGeometry
parseCollectionGeometry text = case parseJson text of
  Left why -> Left ("collection geometry is not canonical JSON: " ++ why)
  Right val -> decodeCollectionGeometry "collection geometry" val

-- | Decode one geometry value: exact keys, profile, schema and
-- coverage gates, then per-table identities and placements. Grammar
-- only -- placement coherence against the request is the join's job,
-- enforced at exactly one point.
decodeCollectionGeometry :: String -> JVal -> Either String CollectionGeometry
decodeCollectionGeometry ctx val = do
  kvs <- asObj ctx val
  checkExactKeys ctx
    ["collection_schema", "coverage", "data_bindings", "entry_label"
    , "imports", "methods", "owner", "profile", "statics"] kvs
  schema <- field "collection_schema" kvs >>= asInt (ctx ++ ".collection_schema")
  unless (schema == collectionSchema)
    (Left ("collection schema disagrees at " ++ ctx ++ ": " ++ show schema))
  coverage <- field "coverage" kvs >>= asStr (ctx ++ ".coverage")
  unless (coverage == collectionCoverage)
    (Left ("collection coverage disagrees at " ++ ctx ++ ": " ++ coverage))
  profile <- field "profile" kvs >>= asStr (ctx ++ ".profile")
  unless (profile == collectionProfile)
    (Left ("collection profile disagrees at " ++ ctx ++ ": " ++ profile))
  owner <- field "owner" kvs >>= reqNonempty (ctx ++ ".owner")
  entryVal <- field "entry_label" kvs >>= asInt (ctx ++ ".entry_label")
  unless (0 <= entryVal)
    (Left ("negative entry label at " ++ ctx ++ ".entry_label"))
  methodVals <- field "methods" kvs >>= asArr (ctx ++ ".methods")
  methods <- mapM (decodeCollectionMethod (ctx ++ ".methods[]")) methodVals
  importVals <- field "imports" kvs >>= asArr (ctx ++ ".imports")
  imports <- mapM (decodeIdentity (ctx ++ ".imports[]")) importVals
  staticVals <- field "statics" kvs >>= asArr (ctx ++ ".statics")
  statics <- mapM (decodeIdentity (ctx ++ ".statics[]")) staticVals
  dataVals <- field "data_bindings" kvs >>= asArr (ctx ++ ".data_bindings")
  datas <- mapM (decodeIdentity (ctx ++ ".data_bindings[]")) dataVals
  pure (CollectionGeometry owner entryVal methods imports statics datas)

-- | Decode one placement value.
decodeCollectionMethod :: String -> JVal -> Either String CollectionMethod
decodeCollectionMethod ctx val = do
  kvs <- asObj ctx val
  checkExactKeys ctx
    ["binding", "formal_arity", "incoming_r", "incoming_w", "kind", "label"] kvs
  binding <- field "binding" kvs >>= decodeIdentity (ctx ++ ".binding")
  formal <- field "formal_arity" kvs >>= asInt (ctx ++ ".formal_arity")
    >>= checkCollectionWord (ctx ++ ".formal_arity")
  incomingR <- field "incoming_r" kvs >>= asInt (ctx ++ ".incoming_r")
    >>= checkCollectionWord (ctx ++ ".incoming_r")
  incomingW <- field "incoming_w" kvs >>= asInt (ctx ++ ".incoming_w")
    >>= checkCollectionWord (ctx ++ ".incoming_w")
  kind <- field "kind" kvs >>= asStr (ctx ++ ".kind")
    >>= parseCollectionKind (ctx ++ ".kind")
  labelVal <- field "label" kvs >>= asInt (ctx ++ ".label")
  unless (0 <= labelVal)
    (Left ("negative label at " ++ ctx ++ ".label"))
  pure (CollectionMethod binding labelVal kind
    (BankGeometry formal incomingW incomingR 0 0 False))

-- | Kind spelling shared with the finished-method carrier.
parseCollectionKind :: String -> String -> Either String InfoKind
parseCollectionKind ctx text = case text of
  "thunk" -> Right Thunk
  "return-point" -> Right ReturnPoint
  "function" -> Right Function
  _ -> Left ("unknown info kind at " ++ ctx ++ ": " ++ text)

-- | Exact key agreement: no duplicate, unknown or missing keys, so a
-- geometry with a gap or a smuggled row refuses instead of decoding
-- around it.
checkExactKeys :: String -> [String] -> [(String, JVal)] -> Either String ()
checkExactKeys ctx required kvs = do
  let keys = map fst kvs
  unless (length (nub keys) == length keys)
    (Left (ctx ++ ": duplicated key"))
  case filter (`notElem` required) keys of
    (bad : _) -> Left (ctx ++ ": unknown key \"" ++ bad ++ "\"")
    [] -> Right ()
  case filter (`notElem` keys) required of
    (missing : _) -> Left (ctx ++ ": missing key \"" ++ missing ++ "\"")
    [] -> Right ()

-- | One required nonempty string.
reqNonempty :: String -> JVal -> Either String String
reqNonempty ctx val = do
  text <- asStr ctx val
  unless (not (null text)) (Left ("empty string at " ++ ctx))
  pure text

-- | One word-range count, mirroring the finished-method bound: lane
-- counts above the 16-bit word bound are not native counts.
checkCollectionWord :: String -> Integer -> Either String Int
checkCollectionWord ctx n
  | 0 <= n && n <= 65535 = Right (fromInteger n)
  | otherwise = Left ("out-of-range word at " ++ ctx ++ ": " ++ show n)
