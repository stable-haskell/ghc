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
  , verifyEntrySelection
  , collectionGeometry
  , encodeCollectionGeometry
  , encodeCollectionGeometryValue
  , parseCollectionGeometry
  , decodeCollectionGeometry
  , isTailOp
  , isFrameOp
  , WrapperTarget (..)
  , resolveWrapperTargets
  , checkTailIdentity
  , checkImportWrapper
  , ContinueSpec (..)
  , matchContinuation
  , matchPairContinuation
  , relocatePairPlans
  , classifyAndMatchContinuation
  , classifySelection
  , classifySelectionVerdict
  , findQuad
  , parseDiamond
  , splitPushRegion
  , parseEntryTail
  , parseResumeBody
  , resumeIndexFor
  , EntryKind (..)
  , classifyEntry
  , targetIdent
  , validateSpecialModule
  , validateRoutedRequest
  , hasNoDupsOnSet, checkExactKeys, checkExactKeysSet
  ) where

import Control.Monad (foldM, unless)
import Data.Char (isHexDigit)
import Data.List (elemIndex, sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified LinkMetadata as LM
import FinishedMethod (InfoKind (..), MethodInfo (..))
import Jstg.Ast
  ( AstBind (AstBind)
  , AstBinder
  , AstDoc
  , AstExpr (AstApp, AstCase)
  , AstItem (AstBindGroup, AstString)
  , AstRhs (AstClosure)
  , Entity (BindingEntity, ConstructorEntity, TyconEntity)
  , astItems
  , binderExported
  , binderIdent
  , closureBody
  , identEntity
  , identModule
  , identName
  , identNamespace
  , identOrdinal
  , identParent
  , identUnit
  )
import IntNonTailCallFrame
  ( InfoDescriptor (..)
  , NonTailCallPlan (..)
  , entryInfoDescriptor
  , resumeInfoDescriptor
  , validateNonTailCallPlan
  )
import Jstg.Json (JVal, parseJson)
import ModuleBody (decodeIdentity, encodeIdentity)
import ModuleLexicalInfo
import ModuleAlgebraicInfo
import ModulePrivateInfo
import ModuleLocalFunctionInfo (deriveLexicalInfosWithMembers, localFunctionMethodInfo)
import ModuleRefCaseLower (caseMethodInfos, casePrivateInfos)
import ModuleParkedInputLower
  (parkedBlockLayout, parkedInputShape, parkedMethodInfos, parkedPrivateFunctionRows, parkedSpineScopes)
import ModuleStmAppLower (stmSatPrivateMethodInfos)
import ModuleStmEntrySeq (entrySeqFacts, entrySeqResumeInfos, entrySeqShape)
import ModuleStmEntrySeqBypass (bypassBranchFacts, bypassBranchResumeInfos, bypassBranchShape, bypassFacts, bypassResumeInfos, bypassShape)
import ModuleStmEntrySeqForward (forwardFacts, forwardResumeInfos, forwardShape)
import ModuleStmEntrySeqHandler (handlerFacts, handlerResumeInfos, handlerShape)
import ModuleStmEntrySeqRebox (reboxFacts, reboxResumeInfos, reboxShape)
import ModuleStmSatNest (satNestShape, stmSatNestPrivateMethodInfos)
-- Shared-seam touch for the imported word-call CAF family (author
-- retained through fixes; flagged for Root consequential review):
-- the family carries the existing word-result carrier with
-- placement-derived labels, so its Info claims are agreed against the
-- authoritative placement here while the AST proof stays at produce
-- and lowering. ModuleRefCaseLower is untouched.
import ModuleBoxedWordCall (boxedWordCallResumeInfos, boxedWordCallShape)
import ModuleRequest
  ( ModuleBinding (..)
  , ModuleRequest
  , biCaptures
  , biDescriptor
  , biResume
  , litLabel
  , mbArgReps
  , mbArity
  , mbBody
  , mbBytes
  , mbId
  , mbInfo
  , mbKind
  , mbLabel
  , mbRefs
  , mbRefusal
  , mbResultReps
  , mrBodyAlts
  , mrBindings
  , mrBlockEntries
  , mrConstructors
  , mrDocHash
  , mrImports
  , mrInventory
  , mrLiterals
  , mrModule
  , mrProgramEntry
  , mrRefusedBindings
  , mrRefusedRefs
  , mrSrcHash
  , mrStaticDefs
  , mrStatics
  , mrUnit
  , peDeclaringModule
  , peWorker
  , CaseResume (..)
  , crSavedW
  , crIncomingW
  , bodyAltLexicalInfos
  , bodyAltLocalFunctionInfos
  , bodyAltAlgebraicInfos
  , bodyAltPrivateInfos
  , bodyAltResumes
  , rbaArity
  , rbaIdent
  , rbaKind
  , rbaLabel
  , validateBodyAlt
  , validateSourceModuleRequest
  , validateSourceStaticDefinitions
  )
import PlanAdmission (MethodSpec, WantedWorker)
import PlanModel
  ( Admission (..)
  , MethodRef (..)
  , Op (..)
  , PJson (..)
  , Plan (..)
  , SlotDecl (..)
  , SlotType (..)
  , TargetBinding (..)
  , WorkerIdent (..)
  , aGate
  , asArr
  , asInt
  , asObj
  , asStr
  , expandedEmissions
  , planField
  , limitMaxInstructions
  , limitMaxSlots
  , pAdmission
  , pCode
  , pDocHash
  , pMethod
  , pReserved
  , pSlots
  , pSrcHash
  , pWorker
  , planGateV111
  , planGateV14
  , planGateV15
  , renderJson
  , validatePlan
  )
import PlanRoute (LaneVerdict (..), classifyWorkerDoc)

-- Note [B3 Collection Set Probes]
-- Admission, placement, and geometry key checks used to re-scan
-- identities and labels with 'nub' plus linear 'notElem' filters:
-- @O(N^2)@ over module bindings. 'hasNoDupsOnSet' and
-- 'checkExactKeysSet' funnel every check through one 'Set', with
-- identical refusal verdicts and diagnostic order
-- (See Note [B3 Native Plan Core Perf] in PlanModel).

-- | Duplicate probe over a projected key in @O(N log N)@: 'True'
-- exactly when a dedup would keep every element
-- (See Note [B3 Collection Set Probes]).
hasNoDupsOnSet :: Ord b => (a -> b) -> [a] -> Bool
hasNoDupsOnSet key xs = Set.size (Set.fromList (map key xs)) == length xs

-- | Fixed-arity distinctness in @O(1)@: the same verdict as
-- @length (nub [a,b,c,d]) == 4@ with no allocation at all
-- (See Note [B3 Collection Set Probes]).
allDistinct4 :: Eq a => a -> a -> a -> a -> Bool
allDistinct4 a b c d = a /= b && a /= c && a /= d && b /= c && b /= d && c /= d

-- | Key agreement over one 'Set': same first-unknown \/
-- first-missing diagnostics as the old scan
-- (See Note [B3 Collection Set Probes]).
checkExactKeysSet :: String -> [String] -> [(String, JVal)] -> Either String ()
checkExactKeysSet ctx required kvs = do
  let keys = map fst kvs
      keySet = Set.fromList keys
  unless (Set.size keySet == length keys)
    (Left (ctx ++ ": duplicated key"))
  case filter (`Set.notMember` requiredSet) keys of
    (bad : _) -> Left (ctx ++ ": unknown key \"" ++ bad ++ "\"")
    [] -> Right ()
  case filter (`Set.notMember` keySet) required of
    (missing : _) -> Left (ctx ++ ": missing key \"" ++ missing ++ "\"")
    [] -> Right ()
  where
    requiredSet = Set.fromList required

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
-- every binding of every bind group, in document order, each exactly
-- once. GHC worker/worker splits and recursive groups bind several
-- binders in one group; each binder passes the same complete-identity
-- gate a singleton would, so group size never decides admission.
-- Every identity is complete (unit, module, name and namespace
-- present) with the exported flag present; anything else -- a foreign
-- or local binder, an empty group, a missing flag, a duplicate full
-- identity -- refuses with 'Left'. The inventory comes from the REAL
-- resolved source document passed in, never from another producer
-- list, so a co-omitted or duplicated entry cannot pass.
nativeUniqueAdmitted :: AstDoc -> Either String [AdmittedBinding]
nativeUniqueAdmitted doc = do
  bound <- concat <$> mapM admitItem (astItems doc)
  let keys = map (LM.identityKey . abIdentity) bound
  unless (hasNoDupsOnSet id keys)
    (Left "native admission is not unique: a top-level identity is bound more than once")
  pure bound
  where
    admitItem (AstString binder _) =
      (: []) . uncurry AdmittedBinding <$> admitTopIdentity "native admission.string item" binder
    admitItem (AstBindGroup _ binds) = case binds of
      [] -> Left "native admission refuses an empty bind group"
      _ -> mapM admitBind binds
    admitBind (AstBind binder _) =
      uncurry AdmittedBinding <$> admitTopIdentity "native admission.binding" binder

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
requireField _ctx (Just text)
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
  -- 'LM.KindBottomCaf' and 'LM.KindForwardFunction' are manifest
  -- link kinds, not plan inputs: a hand-built bottom or forwarded
  -- row refuses at this seam explicitly, plan-less or not, instead
  -- of being filtered out by 'hasCarrier' or aliased to the
  -- ordinary CAF\/function placements below (which would drop the
  -- @dead_end@\/@forwarded@ marker).
  mapM_ (\binding -> case mbKind binding of
    LM.KindBottomCaf -> Left ("collection placement (" ++ LM.prettyIdentity (mbId binding)
      ++ "): bottom CAF kind is not a plan binding kind")
    LM.KindForwardFunction -> Left ("collection placement (" ++ LM.prettyIdentity (mbId binding)
      ++ "): forwarded function kind is not a plan binding kind")
    _ -> Right ()) (mrBindings req)
  methods <- mapM placement [binding | binding <- mrBindings req, hasCarrier binding]
  let keys = map (LM.identityKey . cmBinding) methods
  unless (hasNoDupsOnSet id keys)
    (Left "collection methods are not distinct full identities")
  let labels = map cmLabel methods
  unless (hasNoDupsOnSet id labels)
    (Left "collection labels are not distinct module-global labels")
  pure methods
  where
    -- A binding carries a collection method when it has an embedded
    -- entry plan, or when it is a planned kind whose plan rides a
    -- body alternative (the closed REF lane). Plan-less bindings of
    -- any other kind stay unplaced; a plan-less planned binding
    -- without an alternative is refused later at entry collection
    -- with its identity named.
    hasCarrier binding = case mbBody binding of
      Just _ -> True
      Nothing -> mbKind binding == LM.KindFunction || mbKind binding == LM.KindCaf
    placement binding = do
      let ident = mbId binding
          ctx = "collection placement (" ++ LM.prettyIdentity ident ++ ")"
      label <- case mbLabel binding of
        Just placed -> Right placed
        Nothing -> Left (ctx ++ ": planned binding without a module-global label")
      kind <- case mbKind binding of
        LM.KindFunction -> Right Function
        LM.KindCaf -> Right Thunk
        LM.KindBottomCaf -> Left (ctx ++ ": bottom CAF kind is not a plan binding kind")
        LM.KindForwardFunction -> Left (ctx ++ ": forwarded function kind is not a plan binding kind")
        _ -> Left (ctx ++ ": placement needs a planned function or CAF kind")
      geo <- case mbKind binding of
        LM.KindFunction -> case mbArgReps binding of
          Just spells -> nativeBankGeometry ident spells
          Nothing -> Left (ctx ++ ": function placement needs formal spellings")
        LM.KindCaf -> Right cafBankGeometry
        LM.KindBottomCaf -> Left (ctx ++ ": bottom CAF kind is not a plan binding kind")
        LM.KindForwardFunction -> Left (ctx ++ ": forwarded function kind is not a plan binding kind")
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
collectEntryMethods :: AstDoc -> ModuleRequest -> Either String [(LM.Identity, Integer, Maybe Plan, [MethodInfo])]
collectEntryMethods doc req = do
  admitted <- nativeUniqueAdmitted doc
  methods <- collectionPlacements req
  mapM (entryOf admitted) methods
  where
    entryOf inventory cm = case [binding | binding <- mrBindings req, mbId binding == cmBinding cm] of
      [binding] -> case mbBody binding of
        Just plan -> do
          verifyEntrySelection inventory (cmBinding cm) (cmLabel cm) plan
          Right (cmBinding cm, cmLabel cm, Just plan, [collectionInfo cm])
        -- A plan-less placement rides a body alternative: the
        -- alternative's identity, label, kind and arity must agree
        -- with the placement, and the placement itself must be an
        -- admitted document binding. Deeper agreement (alternative
        -- against binding row at validation, helper against the AST
        -- at lowering) is pinned at its own layer; assembly
        -- re-derives the method and exact-compares.
        Nothing -> case [alt | alt <- mrBodyAlts req, rbaIdent alt == cmBinding cm] of
          [alt] -> do
            unless (cmBinding cm `elem` map abIdentity inventory)
              (Left ("collection entry is not an admitted document binding: "
                ++ LM.prettyIdentity (cmBinding cm)))
            unless (rbaLabel alt == cmLabel cm)
              (Left ("collection body alternative disagrees with the placement label: "
                ++ LM.prettyIdentity (cmBinding cm)))
            unless (rbaKind alt == cmKind cm && rbaArity alt == bgFormalArity (cmGeometry cm))
              (Left ("collection body alternative disagrees with the placed entry: "
                ++ LM.prettyIdentity (cmBinding cm)))
            let publicLexicalClaims = [row | row <- bodyAltLexicalInfos alt, lexicalInfoFunction row == Nothing]
                memberLexicalClaims = [row | row <- bodyAltLexicalInfos alt, lexicalInfoFunction row /= Nothing]
                -- Parked private-function rows never join the claims
                -- prefix: their MethodInfo joins through the parked
                -- private tail below. Rows never ride the alt; the
                -- envelope derives them beside the spine scopes from
                -- the same source proof, so the prefix comparison
                -- stays stable by construction.
                parkedLocals = if parkedInputShape doc (cmBinding cm)
                  then [] else map localFunctionMethodInfo (bodyAltLocalFunctionInfos alt)
                claims = collectionInfo cm : map algebraicMethodInfo (bodyAltAlgebraicInfos alt)
                  ++ map lexicalMethodInfo publicLexicalClaims
                  ++ parkedLocals
                  ++ map lexicalMethodInfo memberLexicalClaims
                  ++ map privateInfoMethodInfo (bodyAltPrivateInfos alt)
                  ++ [MethodInfo (fromInteger (crLabel r)) ReturnPoint ("b"++show (crLabel r))
                     (crIncomingW r+crIncomingR r) (crIncomingW r) (crIncomingR r)
                     (crSavedW r) (crSavedR r) False | r <- bodyAltResumes alt]
            unless (null (bodyAltAlgebraicInfos alt)) $ do
              validateAlgebraicSourceRows doc (cmBinding cm) (cmLabel cm) (bodyAltAlgebraicInfos alt)
            unless (null (bodyAltLexicalInfos alt)) $ do
              (expected, expectedLocal)<-deriveLexicalInfosWithMembers doc (cmBinding cm) (cmLabel cm)
              unless (bodyAltLexicalInfos alt==expected && bodyAltLocalFunctionInfos alt==expectedLocal)
                (Left "collection lexical/local-function Info claims disagree with source")
            unless (null (bodyAltPrivateInfos alt)) $ do
              expected<-sourcePrivateInfos doc (cmBinding cm) (cmLabel cm)
              unless (bodyAltPrivateInfos alt==expected) (Left "collection private Info claims disagree with source")
            schedPrivs <- casePrivateInfos doc (cmBinding cm)
            satPrivs <- if satNestShape doc (cmBinding cm)
              then stmSatNestPrivateMethodInfos doc (cmBinding cm) (cmLabel cm)
              else stmSatPrivateMethodInfos doc (cmBinding cm) (cmLabel cm)
            -- Parked roles carry their source-proven entry, resume
            -- and ($wprog sat-action) private rows: the claims
            -- prefix (entry plus alt-derived resumes) must equal
            -- the source-derived head, and no spine/sat private row
            -- may ride along. Foreign leaves (no resumes) skip
            -- this; their entry row is verified at lowering, like
            -- every other resumeless lane.
            parkedTail <- if parkedInputShape doc (cmBinding cm) && not (null (bodyAltResumes alt))
              then do
                layout <- parkedBlockLayout doc (cmBinding cm)
                unless (length (bodyAltResumes alt) == length layout)
                  (Left "collection parked resume count disagrees with source")
                infos <- parkedMethodInfos doc (cmBinding cm) (cmLabel cm)
                let (prefix, privates) = splitAt (length claims) infos
                unless (claims == prefix)
                  (Left "collection parked info claims disagree with source")
                unless (null schedPrivs && null satPrivs)
                  (Left "collection parked entry carries no spine/sat private rows")
                -- The parked private-function row and spine scopes
                -- never ride the alt: the envelope derives both from
                -- the same source proof. Prove here that both
                -- derivations succeed (the envelope re-derives the
                -- identical vectors), failing closed on source or
                -- placement disagreement.
                case parkedPrivateFunctionRows doc (cmBinding cm) (cmLabel cm) of
                  Left why -> Left ("collection parked private-function derivation disagrees with source: " ++ why)
                  Right _ -> pure ()
                case parkedSpineScopes doc (cmBinding cm) (cmLabel cm) of
                  Left why -> Left ("collection parked spine-scope derivation disagrees with source: " ++ why)
                  Right _ -> pure ()
                pure privates
              else pure []
            unless (null (bodyAltResumes alt) || parkedInputShape doc (cmBinding cm)) $ do
              expected <- if boxedWordCallShape doc (cmBinding cm)
                then Right (collectionInfo cm : boxedWordCallResumeInfos (cmLabel cm))
                -- The transact-then-observe entry-seq spine claims its
                -- entry row plus exactly the three sibling-owned
                -- resume rows for the proven shape (force-atom,
                -- force-read, word-terminal): the resume claim rows
                -- derive from 'bodyAltResumes' exactly like REF-case
                -- resumes ('CaseWordResume' carries its saved word
                -- count through 'crSavedW'), and the entry method
                -- never double-files a resume row (its infos carry
                -- only the entry row). All four supplied methods join
                -- under the one binding through
                -- 'checkStmEntrySeqJoin' at the assembly gate.
                else if entrySeqShape doc (cmBinding cm)
                then case entrySeqFacts doc (cmBinding cm) of
                  Just _ -> Right (collectionInfo cm : entrySeqResumeInfos (cmLabel cm))
                  Nothing -> Left ("collection STM entry-seq placement without a source-proven shape: "
                    ++ LM.prettyIdentity (cmBinding cm))
                else if reboxShape doc (cmBinding cm)
                then case reboxFacts doc (cmBinding cm) of
                  Just _ -> Right (collectionInfo cm : reboxResumeInfos (cmLabel cm))
                  Nothing -> Left ("collection STM solo-rebox placement without a source-proven shape: "
                    ++ LM.prettyIdentity (cmBinding cm))
                else if bypassBranchShape doc (cmBinding cm)
                then case bypassBranchFacts doc (cmBinding cm) of
                  Just _ -> Right (collectionInfo cm : bypassBranchResumeInfos (cmLabel cm))
                  Nothing -> Left ("collection STM retry-bypass branch placement without a source-proven shape: "
                    ++ LM.prettyIdentity (cmBinding cm))
                else if bypassShape doc (cmBinding cm)
                then case bypassFacts doc (cmBinding cm) of
                  Just _ -> Right (collectionInfo cm : bypassResumeInfos (cmLabel cm))
                  Nothing -> Left ("collection STM retry-bypass entry placement without a source-proven shape: "
                    ++ LM.prettyIdentity (cmBinding cm))
                else if forwardShape doc (cmBinding cm)
                then case forwardFacts doc (cmBinding cm) of
                  Just _ -> Right (collectionInfo cm : forwardResumeInfos (cmLabel cm))
                  Nothing -> Left ("collection STM int-forward placement without a source-proven shape: "
                    ++ LM.prettyIdentity (cmBinding cm))
                else if handlerShape doc (cmBinding cm)
                then case handlerFacts doc (cmBinding cm) of
                  Just _ -> Right (collectionInfo cm : handlerResumeInfos (cmLabel cm))
                  Nothing -> Left ("collection STM discard handler placement without a source-proven shape: "
                    ++ LM.prettyIdentity (cmBinding cm))
                else caseMethodInfos doc (cmBinding cm)
              unless (claims ++ schedPrivs == expected) (Left ("collection REF case info claims disagree with source: " ++ LM.prettyIdentity (cmBinding cm) ++ " got=" ++ show (claims ++ schedPrivs) ++ " expected=" ++ show expected))
            Right (cmBinding cm, cmLabel cm, Nothing, claims ++ schedPrivs ++ satPrivs ++ parkedTail)
          _ -> Left ("collection placement without an embedded entry plan or body alternative: "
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
  schema <- planField "collection_schema" kvs >>= asInt (ctx ++ ".collection_schema")
  unless (schema == collectionSchema)
    (Left ("collection schema disagrees at " ++ ctx ++ ": " ++ show schema))
  coverage <- planField "coverage" kvs >>= asStr (ctx ++ ".coverage")
  unless (coverage == collectionCoverage)
    (Left ("collection coverage disagrees at " ++ ctx ++ ": " ++ coverage))
  profile <- planField "profile" kvs >>= asStr (ctx ++ ".profile")
  unless (profile == collectionProfile)
    (Left ("collection profile disagrees at " ++ ctx ++ ": " ++ profile))
  owner <- planField "owner" kvs >>= reqNonempty (ctx ++ ".owner")
  entryVal <- planField "entry_label" kvs >>= asInt (ctx ++ ".entry_label")
  unless (0 <= entryVal)
    (Left ("negative entry label at " ++ ctx ++ ".entry_label"))
  methodVals <- planField "methods" kvs >>= asArr (ctx ++ ".methods")
  methods <- mapM (decodeCollectionMethod (ctx ++ ".methods[]")) methodVals
  importVals <- planField "imports" kvs >>= asArr (ctx ++ ".imports")
  imports <- mapM (decodeIdentity (ctx ++ ".imports[]")) importVals
  staticVals <- planField "statics" kvs >>= asArr (ctx ++ ".statics")
  statics <- mapM (decodeIdentity (ctx ++ ".statics[]")) staticVals
  dataVals <- planField "data_bindings" kvs >>= asArr (ctx ++ ".data_bindings")
  datas <- mapM (decodeIdentity (ctx ++ ".data_bindings[]")) dataVals
  pure (CollectionGeometry owner entryVal methods imports statics datas)

-- | Decode one placement value.
decodeCollectionMethod :: String -> JVal -> Either String CollectionMethod
decodeCollectionMethod ctx val = do
  kvs <- asObj ctx val
  checkExactKeys ctx
    ["binding", "formal_arity", "incoming_r", "incoming_w", "kind", "label"] kvs
  binding <- planField "binding" kvs >>= decodeIdentity (ctx ++ ".binding")
  formal <- planField "formal_arity" kvs >>= asInt (ctx ++ ".formal_arity")
    >>= checkCollectionWord (ctx ++ ".formal_arity")
  incomingR <- planField "incoming_r" kvs >>= asInt (ctx ++ ".incoming_r")
    >>= checkCollectionWord (ctx ++ ".incoming_r")
  incomingW <- planField "incoming_w" kvs >>= asInt (ctx ++ ".incoming_w")
    >>= checkCollectionWord (ctx ++ ".incoming_w")
  kind <- planField "kind" kvs >>= asStr (ctx ++ ".kind")
    >>= parseCollectionKind (ctx ++ ".kind")
  labelVal <- planField "label" kvs >>= asInt (ctx ++ ".label")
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
checkExactKeys ctx required kvs = checkExactKeysSet ctx required kvs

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

-- | Tail-transfer and closed frame vocabulary. The producer and the
-- join share this one boundary: tail-transfer bodies lower through
-- the v1.5 tail template, frame bodies lower through the
-- continuation template, and anything outside both refuses with its
-- owning seam named.
isTailOp :: Op -> Bool
isTailOp (OGetOwnInfo _) = True
isTailOp OPutNext = True
isTailOp _ = False

isFrameOp :: Op -> Bool
isFrameOp (OReserve _ _) = True
isFrameOp OReserveFailed = True
isFrameOp OPushW = True
isFrameOp OPushInfo = True
isFrameOp OPopInfo = True
isFrameOp OPopW = True
isFrameOp (OGetCalleeInfo _) = True
isFrameOp (OResumeInfo _) = True
isFrameOp _ = False

-- | Entry-kind classification: the typed boundary the producer and
-- the join route on. Frame ops dominate (a plan mixing frame and
-- tail ops is a frame candidate and refuses later with its owning
-- seam); a @get_own_info@ target that is not a sibling but is a
-- declared import marks an import-wrapper candidate. Anything else,
-- including a transfer that resolves nowhere, stays ordinary and
-- answers to the frozen request validator.
data EntryKind
  = OrdinaryEntry
  | ImportWrapperEntry
  | FrameContinuationEntry
  deriving (Eq, Show)

targetIdent :: TargetBinding -> LM.Identity
targetIdent tb =
  LM.Identity (tbEntity tb) (tbUnit tb) (tbModule tb) (tbName tb) (tbNs tb) (fmap fromInteger (tbOrd tb)) (tbParent tb)

classifyEntry :: [LM.Identity] -> [LM.Identity] -> Plan -> EntryKind
classifyEntry sibPool importPool plan
  | any isFrameOp (pCode plan) = FrameContinuationEntry
  | any isImportTarget (pCode plan) = ImportWrapperEntry
  | otherwise = OrdinaryEntry
  where
    -- One pooled 'Set' per pool serves every op probe of this plan
    -- instead of a per-op linear scan
    -- (See Note [B3 Collection Set Probes]).
    sibSet = Set.fromList (map LM.identityKey sibPool)
    importSet = Set.fromList (map LM.identityKey importPool)
    isImportTarget (OGetOwnInfo tb) =
      let k = LM.identityKey (targetIdent tb)
      in Set.notMember k sibSet && Set.member k importSet
    isImportTarget _ = False

-- | Unique RETURN_POINT allocation: one fresh module-global label per
-- continuation entry, strictly above every placed label, so it can
-- neither collide with a placed method nor disturb the placement
-- order. Both the producer (resume block globals) and the join
-- (resume methods) derive it from the same placed labels, so they
-- agree by construction; any drift refuses downstream on byte
-- equality.
resumeIndexFor :: CollectionGeometry -> Integer -> Integer
resumeIndexFor geo entryLabel = resumeBase + entryLabel
  where
    resumeBase = 1 + labelMaximum 0 (map cmLabel (cgMethods geo))
    -- | Total strict label maximum: explicit tail recursion with an
    -- evaluated accumulator, never partial 'maximum'
    -- (INV-QUAL-004). The seed 0 matches the old
    -- @maximum (0 : ...)@ on every input.
    labelMaximum acc [] = acc
    labelMaximum acc (label : rest) =
      let acc' = if label > acc then label else acc
      in acc' `seq` labelMaximum acc' rest

-- | A resolved tail-transfer target: a placed sibling method by its
-- module-global label, or a declared import by its full identity.
data WrapperTarget
  = SiblingTarget Integer
  | ImportTarget LM.Identity
  deriving (Eq, Show)

resolveWrapperTargets :: CollectionGeometry -> [LM.Identity] -> LM.Identity -> Plan -> Either String [(TargetBinding, WrapperTarget)]
resolveWrapperTargets geo provided ident plan =
  mapM resolveOne [tb | OGetOwnInfo tb <- pCode plan]
  where
    ctx = "collection." ++ LM.prettyIdentity ident ++ ".wrapper-target"
    -- One 'Set'\/'Map' per pool serves every target probe of this
    -- plan: no per-target list rebuild or linear scan
    -- (See Note [B3 Collection Set Probes]).
    providedSet = Set.fromList (map LM.identityKey provided)
    importSet = Set.fromList (map LM.identityKey (cgImports geo))
    sibMap = Map.fromList [(LM.identityKey (cmBinding cm), cmLabel cm) | cm <- cgMethods geo]
    resolveOne tb
      | Set.member (LM.identityKey (targetIdent tb)) providedSet = case Map.lookup (LM.identityKey (targetIdent tb)) sibMap of
          Just label -> do
            unless (mOwner (tbMethod tb) == cgOwner geo)
              (Left (ctx ++ ": recorded method owner disagrees with the collection owner"))
            unless (mName (tbMethod tb) == "b" ++ show label)
              (Left (ctx ++ ": recorded method ref is not pinned to the placed (owner, b<label>) pair"))
            pure (tb, SiblingTarget label)
          Nothing -> Left (ctx ++ ": sibling target without a placed method")
      | Set.member (LM.identityKey (targetIdent tb)) importSet =
          pure (tb, ImportTarget (targetIdent tb))
      | otherwise = Left (ctx ++ ": wrapper target resolves to neither the sibling placements nor the declared imports")

-- | Parent discipline limited to lists and the unit: wrapper targets
-- must be top-level bindings, because the plan tail vocabulary has
-- no encoding for nested code addresses.
checkImportTarget :: TargetBinding -> Either String ()
checkImportTarget tb
  | tbEntity tb /= "binding" = Left "import target entity is not a binding"
  | tbNs tb /= "v" = Left "import target namespace is not v"
  | tbParent tb /= Nothing = Left "import target parent is not top-level"
  | otherwise = case tbOrd tb of
      Nothing -> Right ()
      Just n -> if n >= 0 then Right () else Left "import target ordinal is negative"

-- | Boundary agreement between a planned entry, its worker and its
-- module-global label. Entry plans that fail this shape check are
-- refused before any lowering decision is made.
checkTailIdentity :: String -> LM.Identity -> Integer -> Plan -> Either String ()
checkTailIdentity owner ident label plan = do
  let worker = pWorker plan
      method = pMethod plan
  unless (LM.identEntity ident == "binding")
    (Left "wrapper identity entity is not a binding")
  unless (null (wName worker) || wName worker == LM.identName ident)
    (Left "wrapper method disagrees with the request identity")
  unless (null (wModule worker) || wModule worker == LM.identModule ident)
    (Left "wrapper module disagrees with the placement identity")
  unless (null (wNs worker) || wNs worker == LM.identNs ident)
    (Left "wrapper namespace disagrees with the placement identity")
  unless (null (wUnit worker) || wUnit worker == LM.identUnit ident)
    (Left "wrapper unit disagrees with the placement identity")
  unless (mOwner method == owner)
    (Left "wrapper owner disagrees with the module owner")
  unless (mName method == "b" ++ show label)
    (Left "wrapper plan method is not the module-global label")

-- | Slot table for the continuation regions: the reserved fiber and
-- receiver slots plus the plan's declared slots. Mirrors the frozen
-- slot validation (starts at 2 and up, long slots are category 2
-- and disjoint, total usage within the slot bound), so the linear
-- simulation below reasons about the same layout the frozen walk
-- would.
checkSlotTable :: [SlotDecl] -> Either String [(Int, SlotType)]
checkSlotTable decls = do
  mapM_ checkOne decls
  let ordered = sort [(sStart d, (sCat d, sType d)) | d <- decls]
  checkDisjoint ordered
  let occupied = [0, 1] ++ concatMap expand decls
      usage = slotMaximum 0 (map (+ 1) occupied)
  unless (usage <= limitMaxSlots)
    (Left ("slot usage exceeds max_slots of " ++ show limitMaxSlots))
  pure ([(0, TyRef), (1, TyRef)] ++ [(sStart d, sType d) | d <- decls])
  where
    checkOne d = do
      unless (sStart d >= 2)
        (Left "slot start below 2")
      case sType d of
        TyLong ->
          unless (sCat d == 2)
            (Left "long slot with cat /= 2")
        _ ->
          unless (sCat d == 1)
            (Left "int/ref slot with cat /= 1")
    expand d = [sStart d .. sStart d + sCat d - 1]
    checkDisjoint [] = Right ()
    checkDisjoint [_] = Right ()
    checkDisjoint ((s1, (c1, _)) : rest@((s2, _) : _))
      | s2 >= s1 + c1 = checkDisjoint rest
      | otherwise = Left "overlapping slot intervals"
    -- | Total strict usage maximum: explicit tail recursion with an
    -- evaluated accumulator, never partial 'maximum' (INV-QUAL-004).
    -- The occupied spine always carries slots 0 and 1, so the seed 0
    -- matches the old @maximum@ on every reachable input.
    slotMaximum acc [] = acc
    slotMaximum acc (need : rest) =
      let acc' = if need > acc then need else acc
      in acc' `seq` slotMaximum acc' rest

-- | Operand-stack types for the continuation regions. The seam admits
-- the v1.11 pure subset only (words, ints and references); float and
-- double carriers have no seam here and refuse with their own gate.
data ContTy = CLong | CInt | CRef
  deriving (Eq, Show)

-- | Linear simulation state: definite-initialization set plus the
-- operand stack. Regions are straight-line outside the pinned
-- reserve diamond, so one linear pass is exact -- no joins, no
-- fixpoint, and any branch outside the diamond refuses first.
data ContSt = ContSt
  { cInit :: [Int]
  , cStack :: [ContTy]
  } deriving (Eq, Show)

-- | One straight-line step, mirroring the frozen operand-stack
-- effects for the admitted subset. Labels, branches, terminals and
-- carriers are positional (the matcher pins every one of them), so
-- this step refuses anything it does not explicitly model:
-- fail-closed against future vocabulary.
simStep :: [(Int, SlotType)] -> String -> ContSt -> Op -> Either String ContSt
simStep table ctx st op = case op of
  OALoad n -> do
    _ <- requireSlot n TyRef "ref load of non-ref slot"
    pure st { cStack = CRef : cStack st }
  OLLoad n -> do
    _ <- requireSlot n TyLong "word load of non-long slot"
    pure st { cStack = CLong : cStack st }
  OILoad n -> do
    _ <- requireSlot n TyInt "int load of non-int slot"
    pure st { cStack = CInt : cStack st }
  OLStore n -> do
    _ <- declareSlot n TyLong "word store of non-long slot"
    case cStack st of
      (CLong : rest) -> pure st { cInit = sort (n : cInit st), cStack = rest }
      _ -> Left ("word store without a saved word on the stack at " ++ ctx)
  OIStore n -> do
    _ <- declareSlot n TyInt "int store of non-int slot"
    case cStack st of
      (CInt : rest) -> pure st { cInit = sort (n : cInit st), cStack = rest }
      _ -> Left ("int store without a saved int on the stack at " ++ ctx)
  OLdcLong n ->
    if -(2 ^ (63 :: Int)) <= n && n < 2 ^ (63 :: Int)
      then pure st { cStack = CLong : cStack st }
      else Left ("ldc_long out of int64 range at " ++ ctx)
  OLdcInt n ->
    if -(2 ^ (31 :: Int)) <= n && n < 2 ^ (31 :: Int)
      then pure st { cStack = CInt : cStack st }
      else Left ("ldc_int out of int32 range at " ++ ctx)
  OGetField -> case cStack st of
    (CRef : rest) -> pure st { cStack = CRef : rest }
    _ -> Left ("getfield needs a receiver on the stack at " ++ ctx)
  -- JVM @laload@ (and the frozen-plan @laload@ it replays) consumes
  -- the index plus the array reference ONLY: a word below them is
  -- @lastore@ shape, never a load. The pattern stays
  -- @(CInt : CRef : rest)@ so the genuine bank-read prefix (which
  -- leaves exactly index-on-array) admits and any piled-word shape
  -- refuses.
  OLALoad -> case cStack st of
    (CInt : CRef : rest) -> pure st { cStack = CLong : rest }
    _ -> Left ("laload needs index and receiver on the stack at " ++ ctx)
  OLAStore -> case cStack st of
    (CLong : CInt : CRef : rest) -> pure st { cStack = rest }
    _ -> Left ("lastore needs word, index and receiver on the stack at " ++ ctx)
  OLAdd -> arith
  OLSub -> arith
  OLMul -> arith
  OLAnd -> arith
  OLOr -> arith
  OLXor -> arith
  OLCmp -> case cStack st of
    (CLong : CLong : rest) -> pure st { cStack = CInt : rest }
    _ -> Left ("lcmp needs two words on the stack at " ++ ctx)
  OLShl -> shift
  OLShr -> shift
  OLUShr -> shift
  OL2I -> case cStack st of
    (CLong : rest) -> pure st { cStack = CInt : rest }
    _ -> Left ("l2i needs a word on the stack at " ++ ctx)
  OI2L -> case cStack st of
    (CInt : rest) -> pure st { cStack = CLong : rest }
    _ -> Left ("i2l needs an int on the stack at " ++ ctx)
  OReserve _ _ -> case cStack st of
    (CInt : CInt : CRef : rest) -> pure st { cStack = CInt : rest }
    _ -> Left ("reserve needs two ints and the fiber on the stack at " ++ ctx)
  OReserveFailed -> case cStack st of
    (CRef : rest) -> pure st { cStack = CInt : rest }
    _ -> Left ("reserve_failed needs the fiber on the stack at " ++ ctx)
  OPushW -> case cStack st of
    (CLong : CRef : rest) -> pure st { cStack = rest }
    _ -> Left ("push_w needs a word and the fiber on the stack at " ++ ctx)
  OPushInfo -> case cStack st of
    (CRef : CRef : rest) -> pure st { cStack = rest }
    _ -> Left ("push_info needs an info and the fiber on the stack at " ++ ctx)
  OPopInfo -> case cStack st of
    (CRef : rest) -> pure st { cStack = rest }
    _ -> Left ("pop_info needs the fiber on the stack at " ++ ctx)
  OPopW -> case cStack st of
    (CRef : rest) -> pure st { cStack = CLong : rest }
    _ -> Left ("pop_w needs the fiber on the stack at " ++ ctx)
  OGetCalleeInfo _ -> case cStack st of
    (CRef : rest) -> pure st { cStack = CRef : rest }
    _ -> Left ("get_callee_info needs the fiber on the stack at " ++ ctx)
  OResumeInfo _ -> case cStack st of
    (CRef : rest) -> pure st { cStack = CRef : rest }
    _ -> Left ("resume_info needs the receiver on the stack at " ++ ctx)
  OPutNext -> case cStack st of
    (CRef : CRef : rest) -> pure st { cStack = rest }
    _ -> Left ("put_next needs the fiber and info on the stack at " ++ ctx)
  _ -> Left ("unexpected op in a straight-line continuation region at " ++ ctx)
  where
    requireSlot n want message = case lookup n table of
      Just found
        | found == want ->
            if n `elem` cInit st
              then pure found
              else Left ("load of uninitialized local at " ++ ctx)
        | otherwise -> Left (message ++ " at " ++ ctx)
      Nothing -> Left (message ++ " at " ++ ctx)
    -- Stores INITIALIZE fresh declared locals: validate the slot
    -- declaration and its type plus the incoming stack value, then
    -- add the destination to the init set. Only LOADS demand prior
    -- initialization, so the first store to a fresh local (the
    -- genuine entry's first @long@ store) admits while any load of a
    -- never-stored local still refuses above.
    declareSlot n want message = case lookup n table of
      Just found
        | found == want -> pure found
        | otherwise -> Left (message ++ " at " ++ ctx)
      Nothing -> Left (message ++ " at " ++ ctx)
    arith = case cStack st of
      (CLong : CLong : rest) -> pure st { cStack = CLong : rest }
      _ -> Left ("word arithmetic needs two words on the stack at " ++ ctx)
    shift = case cStack st of
      (CInt : CLong : rest) -> pure st { cStack = CLong : rest }
      _ -> Left ("word shift needs an int and a word on the stack at " ++ ctx)

-- | The resolved continuation: everything the join needs to emit
-- the entry and resume methods without re-reading the document.
data ContinueSpec = ContinueSpec
  { csEntryLabel :: Integer
  , csResumeName :: String
  , csResumeIndex :: Integer
  , csSavedW :: Int
  , csCalleeLabel :: Integer
  , csEntryOps :: [Op]
  , csResumeOps :: [Op]
  , csStrings :: [(String, Int)]
  } deriving (Eq, Show)

-- | The v1.11 pure subset admitted in straight-line continuation
-- regions: the base scalar ops with the word extensions. Anything
-- else (tail ops, float and double carriers, comparisons beyond
-- @lcmp@, division, shifts of other widths, sqrt, reverse, quotrem)
-- refuses here with the v1.11 gate named.
contPureOp :: Op -> Bool
contPureOp (OALoad _) = True
contPureOp (OLLoad _) = True
contPureOp (OILoad _) = True
contPureOp (OLStore _) = True
contPureOp (OIStore _) = True
contPureOp (OLdcLong _) = True
contPureOp (OLdcInt _) = True
contPureOp OGetField = True
contPureOp OLALoad = True
contPureOp OLAdd = True
contPureOp OLSub = True
contPureOp OLMul = True
contPureOp OLCmp = True
contPureOp OLAnd = True
contPureOp OLOr = True
contPureOp OLXor = True
contPureOp OLShl = True
contPureOp OLShr = True
contPureOp OLUShr = True
contPureOp OL2I = True
contPureOp OI2L = True
contPureOp _ = False

-- | Straight-line prefix ops: the pure subset without bank writes.
-- The prefix runs before @reserve@, so any bank mutation there
-- would precede the reserve accounting and refuses.
isPrefixOp :: Op -> Bool
isPrefixOp = contPureOp

-- | Post-reserve straight-line ops: the pure subset plus bank
-- writes. Setup and resume suffixes run after @reserve@, so their
-- bank writes are covered by the accounting the diamond pins.
isSetupOp :: Op -> Bool
isSetupOp OLAStore = True
isSetupOp op = contPureOp op

-- | Whether one placed body is a pure callee candidate: no tail or
-- frame vocabulary and exactly one info record.
isPurePlacedBody :: Plan -> [MethodInfo] -> Bool
isPurePlacedBody calleePlan calleeInfos =
  not (any isTailOp (pCode calleePlan))
  && not (any isFrameOp (pCode calleePlan))
  && length calleeInfos == 1

-- | Pin one recorded callee target to exactly one placed method: the
-- target names a placed identity, and its recorded method ref is the
-- placed (owner, @b\<label\>@) pair, so the join never invents a
-- target.
resolvePlacedCallee :: CollectionGeometry -> [(LM.Identity, Integer, Maybe Plan, [MethodInfo])] -> String -> TargetBinding -> Either String (LM.Identity, Integer)
resolvePlacedCallee geo placed c tb = do
  -- One 'Map' serves both the membership probe and the label lookup:
  -- no per-call list rebuild or linear scan
  -- (See Note [B3 Collection Set Probes]).
  case Map.lookup (LM.identityKey (targetIdent tb)) placedMap of
    Just calleeLabel -> do
      unless (mOwner (tbMethod tb) == cgOwner geo)
        (Left (c ++ ": recorded method owner disagrees with the collection owner"))
      unless (mName (tbMethod tb) == "b" ++ show calleeLabel)
        (Left (c ++ ": recorded method ref is not pinned to the placed (owner, b<label>) pair"))
      pure (targetIdent tb, calleeLabel)
    Nothing -> Left (c ++ ": continuation callee is not a placed method: " ++ LM.prettyIdentity (targetIdent tb))
  where
    placedMap = Map.fromList [(LM.identityKey i, l) | (i, l, _, _) <- placed]

-- | The generic continuation entry: one combined plan per placed
-- binding, with the resume label allocated above every placed label,
-- exactly as before. Behaviour is unchanged; the pair bridge uses
-- 'matchPairContinuation' with the authoritative resume label
-- instead.
matchContinuation :: AstDoc -> CollectionGeometry -> [(LM.Identity, Integer, Maybe Plan, [MethodInfo])] -> (LM.Identity, Integer, Plan, [MethodInfo]) -> Either String ContinueSpec
matchContinuation doc geo placed entry@(_, label, _, _) =
  matchCoreContinuation doc geo placed (resumeIndexFor geo label) Nothing entry

-- | The pair continuation entry: the admitted entry and resume halves
-- compose transiently into the combined body the guard proves, with
-- the authoritative resume label — never an extra derived index —
-- carried into the spec. The halves themselves stay untouched; the
-- combined plan never escapes this seam. The emission budget binds
-- each actually-emitted half-method separately (its own ops plus its
-- own table-load expansion), never the combined pair shape no single
-- method carries.
matchPairContinuation :: AstDoc -> CollectionGeometry -> [(LM.Identity, Integer, Maybe Plan, [MethodInfo])] -> (LM.Identity, Integer, Integer, Plan, Plan) -> [MethodInfo] -> Either String ContinueSpec
matchPairContinuation doc geo placed (ident, entryLabel, resumeIdx, entryHalf, resumeHalf) infos = do
  let ctx = "collection." ++ LM.prettyIdentity ident ++ ".continuation"
  combined <- combinePairHalves ctx entryHalf resumeHalf entryLabel
  matchCoreContinuation doc geo placed resumeIdx (Just (entryHalf, resumeHalf)) (ident, entryLabel, combined, infos)

-- | Transient combined plan for one admitted pair: the entry code
-- plus the resume code under the entry half's method with the union
-- of the frozen half slots. The halves must agree on worker, hashes,
-- reserved slots and admission; the combined plan is never stored,
-- requested or validated as a plan — only guarded and emitted
-- through.
combinePairHalves :: String -> Plan -> Plan -> Integer -> Either String Plan
combinePairHalves ctx entryHalf resumeHalf entryLabel = do
  unless (pWorker entryHalf == pWorker resumeHalf)
    (Left (ctx ++ ": pair halves disagree on worker"))
  unless (pDocHash entryHalf == pDocHash resumeHalf && pSrcHash entryHalf == pSrcHash resumeHalf)
    (Left (ctx ++ ": pair halves disagree on hashes"))
  unless (pReserved entryHalf == pReserved resumeHalf)
    (Left (ctx ++ ": pair halves disagree on reserved slots"))
  unless (pAdmission entryHalf == pAdmission resumeHalf)
    (Left (ctx ++ ": pair halves disagree on admission"))
  unless (mName (pMethod entryHalf) == "b" ++ show entryLabel)
    (Left (ctx ++ ": pair entry half is not the allocated entry label"))
  unless (pSlots entryHalf == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong])
    (Left (ctx ++ ": pair entry half slots differ from the frozen physical locals"))
  unless (pSlots resumeHalf == [SlotDecl 2 2 TyLong, SlotDecl 6 2 TyLong])
    (Left (ctx ++ ": pair resume half slots differ from the frozen physical locals"))
  Right (entryHalf
    { pCode = pCode entryHalf ++ pCode resumeHalf
    , pSlots = [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
    })

-- | The full continuation guard: boundary, gate, info, carrier
-- counts, callee agreement, pinned entry/resume shapes, linear
-- dataflow, document case and string slots, and the emission
-- budget. Either the plan satisfies the whole seam, or it refuses
-- loudly with the seam named. The frozen request validator cannot
-- admit this shape (the v1.11 check is the whole frozen template),
-- so this profile carries the same strength explicitly: slot
-- layout, stack and initialization discipline, label and terminal
-- shape, callee and string resolution, and budget. The resume index
-- arrives explicitly: the generic entry passes the allocated index,
-- the pair entry its authoritative resume label. The halves arrive
-- alongside: 'Nothing' on the generic path (the combined emission
-- budget binds the one combined method, exactly as before), or the
-- admitted halves on the pair path (each half-method is budgeted on
-- its own ops plus its own table-load expansion).
matchCoreContinuation :: AstDoc -> CollectionGeometry -> [(LM.Identity, Integer, Maybe Plan, [MethodInfo])] -> Integer -> Maybe (Plan, Plan) -> (LM.Identity, Integer, Plan, [MethodInfo]) -> Either String ContinueSpec
matchCoreContinuation doc geo placed resumeIdx halves (ident, label, plan, infos) = do
  let ctx = "collection." ++ LM.prettyIdentity ident ++ ".continuation"
  checkTailIdentity (cgOwner geo) ident label plan
  unless (aGate (pAdmission plan) == planGateV111)
    (Left (ctx ++ ": continuation plans are v1.11 frame plans"))
  case infos of
    [info] -> unless (miKind info == Function)
      (Left (ctx ++ ": continuation entry carries exactly one FUNCTION info"))
    _ -> Left (ctx ++ ": continuation entry carries exactly one FUNCTION info")
  unless (null [() | OGetOwnInfo _ <- pCode plan])
    (Left (ctx ++ ": continuation carries a tail transfer; it joins on the v1.5 tail seam"))
  unless (length [() | OPutNext <- pCode plan] == 1)
    (Left (ctx ++ ": continuation carries exactly one put_next marker"))
  let reserves = [(w, r) | OReserve w r <- pCode plan]
      faileds = length [() | OReserveFailed <- pCode plan]
      pushWs = length [() | OPushW <- pCode plan]
      pushInfos = length [() | OPushInfo <- pCode plan]
      popInfos = length [() | OPopInfo <- pCode plan]
      popWs = length [() | OPopW <- pCode plan]
      callees = [tb | OGetCalleeInfo tb <- pCode plan]
      resumeNames = [name | OResumeInfo name <- pCode plan]
  unless (length reserves == 1 && faileds == 1 && pushInfos == 1 && popInfos == 1)
    (Left (ctx ++ ": continuation carries exactly one reserve, reserve_failed, push_info and pop_info"))
  unless (length callees == 1 && length resumeNames == 1)
    (Left (ctx ++ ": continuation carries exactly one callee and one resume"))
  unless (popWs == pushWs)
    (Left (ctx ++ ": continuation restores exactly the saved words"))
  (reserveW, reserveR) <- case reserves of
    [(w, r)] -> Right (w, r)
    _ -> Left (ctx ++ ": continuation carries exactly one reserve request")
  unless (toInteger reserveW == toInteger pushWs && toInteger reserveR == 1)
    (Left (ctx ++ ": reserve request is the saved words plus the return info"))
  (calleeIdent, calleeLabel) <- case callees of
    [tb] -> resolvePlacedCallee geo placed ctx tb
    _ -> Left (ctx ++ ": continuation carries exactly one callee")
  resumeName <- case resumeNames of
    [name] -> Right name
    _ -> Left (ctx ++ ": continuation carries exactly one resume")
  unless (not (null resumeName))
    (Left (ctx ++ ": continuation resume name is empty"))
  unless (calleeIdent /= ident)
    (Left (ctx ++ ": continuation callee is the caller itself"))
  -- Callee proof, not just callee membership: the resolved callee
  -- must be exactly one placed pure method AND that method's body
  -- must pass the frozen validator -- the same gate the pure adapter
  -- runs before mapping. Supplied embedded plans and
  -- caller\/callee membership checks cannot prove emitted bodies on
  -- their own; the production chain is AstDoc-matched content
  -- (here), frozen-validated bodies (here for the callee, the
  -- adapter for pure regions), lowering (the join re-adapts every
  -- placed entry), and byte equality between the re-adaptation and
  -- the supplied methods. Route classification
  -- ('PlanRoute.classifyWorkerDoc') runs on this seam through
  -- 'classifyAndMatchContinuation', which classifies the entry body
  -- from the bound document and runs this guard on the classified
  -- body; the pinned exact-closure builds widen their '-i' closures
  -- to the lane set for that import.
  -- Only scalar placements resolve as continuation callees: a
  -- plan-less REF entry is never a placed pure method, so it cannot
  -- satisfy the callee proof and refuses with the existing message.
  calleePlan <- case [candidate | (i, _, Just candidate, candidateInfos) <- placed, calleeIdent == i, isPurePlacedBody candidate candidateInfos] of
    [found] -> Right found
    _ -> Left (ctx ++ ": continuation callee is not exactly one placed pure method: " ++ LM.prettyIdentity calleeIdent)
  case validatePlan calleePlan of
    Right () -> Right ()
    Left why -> Left (ctx ++ ": continuation callee body is not a validated pure body: " ++ why)
  (entryOps, resumeOps) <- splitRegions ctx resumeName (pCode plan)
  table <- checkSlotTable (pSlots plan)
  spec <- matchRegions ctx table resumeName calleeIdent pushWs calleeLabel entryOps resumeOps
  matchDocCase doc ident calleeIdent
  strings <- resolvePrintStrings geo doc
  case halves of
    Nothing ->
      unless (length (pCode plan) + 7 <= limitMaxInstructions)
        (Left (ctx ++ ": continuation exceeds the instruction bound of " ++ show limitMaxInstructions))
    Just (entryHalf, resumeHalf) -> do
      checkHalfBudget ctx "entry" entryHalf
      checkHalfBudget ctx "resume" resumeHalf
  Right spec
    { csEntryLabel = label
    , csCalleeLabel = calleeLabel
    , csResumeName = resumeName
    , csResumeIndex = resumeIdx
    , csSavedW = pushWs
    , csStrings = strings
    }
  where
    -- One actually-emitted half-method is bounded by its own ops plus
    -- its own table-load expansion (the frozen emitted-instruction
    -- expansion: @get_callee_info@\/@resume_info@ emit three
    -- instructions each, @pop_info@ two), mirroring the frozen flow
    -- budget per body instead of the combined shape no single method
    -- carries. The frozen entry (40 ops) expands to 44 and the frozen
    -- resume (20 ops) to 21, both under the unchanged cap.
    checkHalfBudget c which half =
      unless (expandedEmissions (pCode half) <= limitMaxInstructions)
        (Left (c ++ ": pair " ++ which ++ " half exceeds the instruction bound of " ++ show limitMaxInstructions))
    -- The entry/callee context below is threaded EXPLICITLY: a
    -- @where@ helper cannot see variables bound in the outer @do@
    -- block, so the callee identity, the saved-word count and the
    -- resolved callee label arrive as parameters, never as out-of-
    -- scope references.
    matchRegions c slotTable resumeName calleeIdent pushWs calleeLabel entryPart resumePart = do
      (entryLead, entryDecl, afterLead) <- case entryPart of
        (OLabel name decl : rest) -> Right (name, decl, rest)
        _ -> Left (c ++ ": continuation entry does not start with a label")
      unless (entryDecl == [0, 1])
        (Left (c ++ ": continuation entry lead declares exactly the receiver and fiber"))
      (prefix, quadOps, _w, _r, afterQuad) <- findQuad c afterLead
      (failName, failDecl, okName, okDecl, afterDiamond) <- parseDiamond c afterQuad
      unless (allDistinct4 entryLead failName okName resumeName)
        (Left (c ++ ": continuation labels are not four distinct names"))
      preEnd <- simStraight slotTable c (ContSt [0, 1] []) (prefix ++ quadOps)
      unless (cStack preEnd == [CInt])
        (Left (c ++ ": reserve diamond without a reserve status on the stack"))
      unless (failDecl == cInit preEnd && okDecl == cInit preEnd)
        (Left (c ++ ": reserve diamond labels declare the initialized set"))
      failEnd <- simStraight slotTable c (ContSt (cInit preEnd) []) [OALoad 1, OReserveFailed]
      unless (cStack failEnd == [CInt])
        (Left (c ++ ": reserve failure does not return the failure status"))
      (pushRegion, afterPushRegion) <- splitPushRegion c resumeName _w afterDiamond
      (setup, transferTb, contStatus) <- parseEntryTail c calleeIdent afterPushRegion
      postEnd <- simStraight slotTable c (ContSt (cInit preEnd) []) (pushRegion ++ setup ++ [OALoad 1, OALoad 0, OGetCalleeInfo transferTb, OPutNext, OLdcInt contStatus])
      unless (cStack postEnd == [CInt])
        (Left (c ++ ": entry does not end with an int status return"))
      (resumeDecl, popRegion, suffix, resStatus) <- parseResumeBody c resumeName _w resumePart
      unless (resumeDecl == [0, 1])
        (Left (c ++ ": continuation resume declares exactly the receiver and fiber"))
      resumeEnd <- simStraight slotTable c (ContSt [0, 1] []) ([OALoad 1, OPopInfo] ++ popRegion ++ suffix ++ [OLdcInt resStatus])
      unless (cStack resumeEnd == [CInt])
        (Left (c ++ ": resume does not end with an int status return"))
      pure (ContinueSpec label resumeName 0 pushWs calleeLabel entryPart resumePart [])

-- | Checked relocation of one admitted frozen pair onto physical
-- module-global labels: the entry half takes the authoritative entry
-- label, the resume half the authoritative resume label. Worker,
-- hashes, reserved slots, slots per half, code per half, admission,
-- callee and descriptors are preserved exactly — only the method
-- refs name the allocated physical labels, never a guessed or
-- defaulted name. The retained pair is validated again here
-- ('validateNonTailCallPlan' pins both halves, both frozen
-- descriptors and the entry\/resume linkage), and the relocated
-- halves must compose back into entry plus resume regions in order,
-- so a missing resume (no region to split), a swapped pair (regions
-- in the wrong order) or a mutated descriptor (anything but the
-- frozen pair) refuses with this seam named. The frozen resume arity
-- rides explicitly: the return Info factory must carry exactly one
-- incoming word, never a defaulted zero. Labels come from the one
-- authoritative placement — entry and resume must be distinct, the
-- entry label must be placed, the resume label must collide with no
-- placed label — and the callee must be exactly one selected method
-- whose recorded ref is the placed (owner, @b\<label\>@) pair, like
-- the guard pins it. No extra allocator runs here and the frozen
-- pair is never mutated; only relocated copies leave this function.
relocatePairPlans :: NonTailCallPlan -> [(LM.Identity, Integer)] -> String -> String -> String -> Integer -> Integer -> Either String (Plan, Plan)
relocatePairPlans pair selections owner docHash srcHash entryGlobal resumeGlobal = do
  let worker = fWorker pair
      ctx = "pair relocation (" ++ wUnit worker ++ "." ++ wModule worker ++ "." ++ wName worker ++ ")"
  case validateNonTailCallPlan pair of
    Right () -> Right ()
    Left why -> Left (ctx ++ ": admitted pair fails its own linkage: " ++ why)
  unless (fDocHash pair == docHash && fSrcHash pair == srcHash)
    (Left (ctx ++ ": admitted pair hashes differ from the carried document"))
  unless (mOwner (fMethod pair) == owner)
    (Left (ctx ++ ": admitted pair method owner differs from the owning document owner"))
  unless (fEntryInfo pair == entryInfoDescriptor)
    (Left (ctx ++ ": admitted entry descriptor differs from frozen FUNCTION arity2/W2/R0"))
  unless (fResumeInfo pair == resumeInfoDescriptor)
    (Left (ctx ++ ": admitted resume descriptor differs from frozen RETURN_POINT arity1/W1/R0/savedW1/R0"))
  unless (idArity (fResumeInfo pair) == 1)
    (Left (ctx ++ ": admitted resume descriptor arity is not exactly one"))
  unless (pSlots (fEntry pair) == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong])
    (Left (ctx ++ ": admitted entry slots differ from the frozen physical locals"))
  unless (pSlots (fResume pair) == [SlotDecl 2 2 TyLong, SlotDecl 6 2 TyLong])
    (Left (ctx ++ ": admitted resume slots differ from the frozen physical locals"))
  unless (pReserved (fEntry pair) == pReserved (fResume pair))
    (Left (ctx ++ ": admitted pair halves disagree on reserved slots"))
  unless (entryGlobal /= resumeGlobal)
    (Left (ctx ++ ": allocated entry and resume labels collide"))
  callerIdent <- case [i | (i, l) <- selections, l == entryGlobal] of
    [found] -> Right found
    _ -> Left (ctx ++ ": allocated entry label is not exactly one selected method")
  unless (not (resumeGlobal `elem` map snd selections))
    (Left (ctx ++ ": allocated resume label collides with a selected method label"))
  calleeTb <- case [tb | OGetCalleeInfo tb <- pCode (fEntry pair)] of
    [tb] -> Right tb
    _ -> Left (ctx ++ ": admitted entry carries exactly one callee")
  let calleeIdent = targetIdent calleeTb
  calleeLabel <- case lookup calleeIdent selections of
    Just found -> Right found
    _ -> Left (ctx ++ ": admitted callee is not exactly one selected method: " ++ LM.prettyIdentity calleeIdent)
  unless (mOwner (tbMethod calleeTb) == owner && mName (tbMethod calleeTb) == "b" ++ show calleeLabel)
    (Left (ctx ++ ": admitted callee ref is not pinned to the selected (owner, b<label>) pair"))
  unless (calleeIdent /= callerIdent)
    (Left (ctx ++ ": admitted callee is the caller itself"))
  unless (wUnit worker == LM.identUnit callerIdent && wModule worker == LM.identModule callerIdent && wName worker == LM.identName callerIdent && wNs worker == LM.identNs callerIdent)
    (Left (ctx ++ ": admitted pair worker disagrees with the selected identity"))
  resumeLead <- case pCode (fResume pair) of
    (OLabel name _ : _) | not (null name) -> Right name
    _ -> Left (ctx ++ ": admitted resume does not lead with a named label")
  (entryPart, resumePart) <- splitRegions ctx resumeLead (pCode (fEntry pair) ++ pCode (fResume pair))
  unless (entryPart == pCode (fEntry pair) && resumePart == pCode (fResume pair))
    (Left (ctx ++ ": admitted halves do not compose into entry plus resume regions"))
  let entryHalf = Plan worker (MethodRef owner ("b" ++ show entryGlobal))
        (fDocHash pair) (fSrcHash pair) (pReserved (fEntry pair)) (pSlots (fEntry pair))
        (pCode (fEntry pair)) (fAdmission pair)
      resumeHalf = Plan worker (MethodRef owner ("b" ++ show resumeGlobal))
        (fDocHash pair) (fSrcHash pair) (pReserved (fResume pair)) (pSlots (fResume pair))
        (pCode (fResume pair)) (fAdmission pair)
  pure (entryHalf, resumeHalf)

-- | The routed frame-entry step for the pair bridge: the request
-- carries the relocated ENTRY HALF (the combined pair shape never
-- reaches the frozen gate, and the request has no resume half in
-- scope), so the frozen validator proves the half itself while the
-- half-local entry pins hold the entry side — one FUNCTION info,
-- exactly one callee resolving to a placed pure sibling with its own
-- validated body, exactly one resume reference, no self-call, and
-- the caller case on its callee. Full pair linkage — split regions,
-- dataflow, case, strings — runs once at the pair assembly over the
-- retained halves, never here and never twice.
checkRoutedContinuation :: AstDoc -> CollectionGeometry -> [(LM.Identity, Integer, Maybe Plan, [MethodInfo])] -> LM.Identity -> Plan -> [MethodInfo] -> Either String ()
checkRoutedContinuation doc geo placed ident plan infos = do
  let ctx = "collection." ++ LM.prettyIdentity ident ++ ".continuation"
  case infos of
    [info] -> unless (miKind info == Function)
      (Left (ctx ++ ": continuation entry carries exactly one FUNCTION info"))
    _ -> Left (ctx ++ ": continuation entry carries exactly one FUNCTION info")
  case validatePlan plan of
    Right () -> Right ()
    Left why -> Left (ctx ++ ": continuation entry half is not a validated body: " ++ why)
  calleeTb <- case [tb | OGetCalleeInfo tb <- pCode plan] of
    [tb] -> Right tb
    _ -> Left (ctx ++ ": continuation carries exactly one callee")
  (calleeIdent, _) <- resolvePlacedCallee geo placed ctx calleeTb
  -- As above: only scalar placements resolve as callees here; a
  -- plan-less REF entry cannot satisfy the pure-method proof.
  calleeBody <- case [candidate | (i, _, Just candidate, candidateInfos) <- placed, calleeIdent == i, isPurePlacedBody candidate candidateInfos] of
    [found] -> Right found
    _ -> Left (ctx ++ ": continuation callee is not exactly one placed pure method: " ++ LM.prettyIdentity calleeIdent)
  case validatePlan calleeBody of
    Right () -> Right ()
    Left why -> Left (ctx ++ ": continuation callee body is not a validated pure body: " ++ why)
  case [name | OResumeInfo name <- pCode plan] of
    [resumeName] -> unless (not (null resumeName))
      (Left (ctx ++ ": continuation resume name is empty"))
    _ -> Left (ctx ++ ": continuation carries exactly one resume reference")
  unless (calleeIdent /= ident)
    (Left (ctx ++ ": continuation callee is the caller itself"))
  matchDocCase doc ident calleeIdent

-- | Actual production on this seam: classify one entry body from the
-- bound document through 'PlanRoute.classifyWorkerDoc', then run the
-- existing continuation production ('matchContinuation') on the
-- classified body in its placed context. The caller owns worker and
-- method selection (the emission parameters the driver supplies,
-- never invented here); this seam owns the classification call and
-- the guard, reusing the existing chain with no second pipeline and
-- no new framework. A non-unique or refusing classification is a
-- refusal with this seam named, never a guessed body.
classifyAndMatchContinuation :: AstDoc -> JVal -> String -> String -> WantedWorker -> MethodSpec -> CollectionGeometry -> [(LM.Identity, Integer, Maybe Plan, [MethodInfo])] -> LM.Identity -> Integer -> [MethodInfo] -> Either String ContinueSpec
classifyAndMatchContinuation doc raw docHash srcHash want method geo placed ident label infos = do
  plan <- case classifyWorkerDoc want method docHash srcHash doc raw of
    UniqueAdmitted admitted -> Right admitted
    OutsideNativeIR -> Left ("collection production outside the native IR: " ++ LM.prettyIdentity ident)
    AmbiguousLanes -> Left ("collection production ambiguous across lanes: " ++ LM.prettyIdentity ident)
    LaneLowerRefused -> Left ("collection production lowering refused: " ++ LM.prettyIdentity ident)
  matchContinuation doc geo placed (ident, label, plan, infos)

-- | Actual selection on this seam: classify one caller-supplied
-- (worker, method) selection from the bound document through
-- 'PlanRoute.classifyWorkerDoc', returning the admitted plan. The
-- caller owns worker and method selection (the emission parameters
-- the driver supplies, never invented here); this seam owns the
-- classification call, reusing the existing chain with no second
-- pipeline and no new framework. A non-unique or refusing
-- classification is a refusal with this seam named, never a guessed
-- body.
classifySelection :: AstDoc -> JVal -> String -> String -> WantedWorker -> MethodSpec -> Either String Plan
classifySelection doc raw docHash srcHash want method =
  case classifySelectionVerdict doc raw docHash srcHash want method of
    Right plan -> Right plan
    Left OutsideNativeIR -> Left "collection selection outside the native IR"
    Left AmbiguousLanes -> Left "collection selection ambiguous across lanes"
    Left LaneLowerRefused -> Left "collection selection lowering refused"
    Left (UniqueAdmitted _) -> Left "collection selection admits against its own verdict"

-- | Verdict-preserving selection: the same 'classifyWorkerDoc' call as
-- 'classifySelection', but the lane verdict itself is returned so the
-- caller keeps a genuine scope decline ('OutsideNativeIR') apart from
-- an ambiguous admission ('AmbiguousLanes') or a contradictory
-- admission ('LaneLowerRefused'). String diagnostics alone cannot
-- carry that distinction without re-parsing, which would let an
-- integrity failure fall through into a scope fallback.
classifySelectionVerdict :: AstDoc -> JVal -> String -> String -> WantedWorker -> MethodSpec -> Either LaneVerdict Plan
classifySelectionVerdict doc raw docHash srcHash want method =
  case classifyWorkerDoc want method docHash srcHash doc raw of
    UniqueAdmitted admitted -> Right admitted
    verdict -> Left verdict

-- | Split a continuation plan at its unique resume label: the entry
-- region before it, the resume region starting with it.
splitRegions :: String -> String -> [Op] -> Either String ([Op], [Op])
splitRegions ctx resumeName code = case break isResume code of
  (before, found@(OLabel _ _) : after)
    | null before -> Left (ctx ++ ": continuation has no entry region")
    | any isResume after -> Left (ctx ++ ": continuation resume label is not unique")
    | otherwise -> Right (before, found : after)
  _ -> Left (ctx ++ ": continuation has no resume region")
  where
    isResume (OLabel name _) = name == resumeName
    isResume _ = False

-- | Find the reserve quad ending the entry prefix: the first
-- reserve, whose three preceding stack ops must be the fiber load
-- and the two request counts. Everything before it must be a
-- straight-line prefix op (no bank writes before reserve).
findQuad :: String -> [Op] -> Either String ([Op], [Op], Int, Int, [Op])
findQuad _ctx (OALoad 1 : OLdcInt w : OLdcInt r : OReserve w' r' : rest)
  | toInteger w' == w && toInteger r' == r =
      Right ([], [OALoad 1, OLdcInt w, OLdcInt r, OReserve w' r'], w', r', rest)
findQuad ctx (op : rest)
  | isPrefixOp op = do
      (prefix, quad, w, r, after) <- findQuad ctx rest
      pure (op : prefix, quad, w, r, after)
  | otherwise = Left (ctx ++ ": entry prefix leaves the straight-line shape before reserve")
findQuad ctx [] = Left (ctx ++ ": entry reserves nothing before mutation")

-- | The pinned reserve diamond: status test, failure arm returning
-- the failure status untouched, and the join label. Positions are
-- exact; only the label names and the initialized sets vary (the
-- simulation checks the sets against the diamond entry state).
parseDiamond :: String -> [Op] -> Either String (String, [Int], String, [Int], [Op])
parseDiamond _ctx (OIfeq f : OGoto ok : OLabel f' df : OALoad 1 : OReserveFailed : OIReturn : OLabel ok' dok : rest)
  | f == f' && ok == ok' = Right (f, df, ok, dok, rest)
parseDiamond ctx _ = Left (ctx ++ ": reserve diamond is not the pinned failure shape")

-- | Take exactly the saved-word pushes plus the single return-info
-- push: word groups first (the fiber stack is LIFO, so the return
-- info pushed last is popped first), then the return info triple.
-- | Split the push region: @w@ word pushes in LIFO order against
-- their own slots, then the resume-info push. The resume-info push
-- is the four-op triple @aload 1, aload _, resume_info name,
-- push_info@: the marker names the resume the region returns to,
-- so the marker name must equal the resume label the regions split
-- on. The second load is shape-only (the plan vocabulary has no
-- table-load op): the join resolves the pushed value natively to
-- the allocated resume index.
splitPushRegion :: String -> String -> Int -> [Op] -> Either String ([Op], [Op])
splitPushRegion ctx resumeName w ops = do
  let (pushRegion, afterPushRegion) = splitAt (3 * w + 4) ops
  verifyPushes w pushRegion
  pure (pushRegion, afterPushRegion)
  where
    verifyPushes 0 [OALoad 1, OALoad _, OResumeInfo name, OPushInfo]
      | name == resumeName = Right ()
    verifyPushes n (OALoad 1 : OLLoad _ : OPushW : rest) | n > 0 = verifyPushes (n - 1) rest
    verifyPushes _ _ = Left (ctx ++ ": saved words do not push in word order")

-- | Parse the entry tail: setup, the pinned callee transfer and the
-- int status return. The transfer target must be the resolved
-- callee; anything else refuses with this seam named.
parseEntryTail :: String -> LM.Identity -> [Op] -> Either String ([Op], TargetBinding, Integer)
parseEntryTail ctx calleeIdent ops = do
  (middle, contStatus) <- stripTerminal ops
  (setup, transferTb) <- stripTransfer middle
  unless (targetIdent transferTb == calleeIdent)
    (Left (ctx ++ ": entry transfer disagrees with the resolved callee"))
  unless (all isSetupOp setup)
    (Left (ctx ++ ": entry setup leaves the straight-line shape"))
  pure (setup, transferTb, contStatus)
  where
    stripTerminal rest
      | length rest >= 2 = case splitAt (length rest - 2) rest of
          (middle, [OLdcInt status, OIReturn]) -> Right (middle, status)
          _ -> Left (ctx ++ ": entry does not end with an int status return")
      | otherwise = Left (ctx ++ ": entry does not end with an int status return")
    stripTransfer rest
      | length rest >= 4 = case splitAt (length rest - 4) rest of
          (setup, [OALoad 1, OALoad 0, OGetCalleeInfo tb, OPutNext]) -> Right (setup, tb)
          _ -> Left (ctx ++ ": entry transfer is not the pinned callee window")
      | otherwise = Left (ctx ++ ": entry transfer is not the pinned callee window")

-- | Parse the resume region: its lead label, the return-info pop,
-- exactly the saved-word pops, a straight-line suffix and the int
-- status return. Locals do not cross methods, so the suffix may
-- only load restored slots, its own stores, banks and constants --
-- the simulation enforces this by seeding init with exactly the
-- receiver and fiber.
parseResumeBody :: String -> String -> Int -> [Op] -> Either String ([Int], [Op], [Op], Integer)
parseResumeBody ctx resumeName w (OLabel name decl : OALoad 1 : OPopInfo : rest)
  | name == resumeName = do
      (middle, resStatus) <- stripTerminal rest
      unless (length middle >= 3 * w)
        (Left (ctx ++ ": resume does not pop the saved words in order"))
      let (popRegion, suffixOps) = splitAt (3 * w) middle
      verifyPops popRegion
      unless (all isSetupOp suffixOps)
        (Left (ctx ++ ": resume suffix leaves the straight-line shape"))
      pure (decl, popRegion, suffixOps, resStatus)
  where
    stripTerminal ops
      | length ops >= 2 = case splitAt (length ops - 2) ops of
          (middle, [OLdcInt status, OIReturn]) -> Right (middle, status)
          _ -> Left (ctx ++ ": resume does not end with an int status return")
      | otherwise = Left (ctx ++ ": resume does not end with an int status return")
    verifyPops [] | w == 0 = Right ()
    verifyPops (OALoad 1 : OPopW : OLStore _ : pops) = verifyPopsTail (w - 1) pops
    verifyPops _ = Left (ctx ++ ": resume does not pop the saved words in order")
    verifyPopsTail 0 [] = Right ()
    verifyPopsTail n (OALoad 1 : OPopW : OLStore _ : pops) | n > 0 = verifyPopsTail (n - 1) pops
    verifyPopsTail _ _ = Left (ctx ++ ": resume does not pop the saved words in order")
parseResumeBody ctx _ _ _ = Left (ctx ++ ": resume is not the pinned pop shape")

-- | Straight-line simulation: every op must be a data op the seam
-- models. Labels, branches and terminals are positional (the
-- matcher pins each one), so reaching one here is a shape refusal,
-- not a simulation gap.
simStraight :: [(Int, SlotType)] -> String -> ContSt -> [Op] -> Either String ContSt
simStraight table ctx = foldM step
  where
    step _ OIReturn = Left ("ireturn is positional in a continuation region at " ++ ctx)
    step st op = simStep table ctx st op

-- | The caller of a continuation is a case on its own callee: the
-- document body applies the resolved sibling and the module carries
-- printable string candidates. Arm details (which alternative
-- prints what) stay with the future emission step; this seam only
-- demands the case shape and the string pool.
matchDocCase :: AstDoc -> LM.Identity -> LM.Identity -> Either String ()
matchDocCase doc callerIdent calleeIdent =
  case [() | item <- astItems doc, isCallerCase item] of
    [_] -> Right ()
    _ -> Left ("frame continuation refused: the caller body of " ++ LM.prettyIdentity callerIdent ++ " is not a case on its callee " ++ LM.prettyIdentity calleeIdent)
  where
    isCallerCase (AstBindGroup _ binds) = any isCallerBind binds
    isCallerCase _ = False
    isCallerBind (AstBind binder rhs) = case rhs of
      AstClosure {} -> case (admitCaller binder, closureBody rhs) of
        (Just caller, AstCase (AstApp calleeId _) _ _ _) ->
          caller == callerIdent && astIdentToLM calleeId == calleeIdent
        _ -> False
      _ -> False
    admitCaller binder = case admitTopIdentity "collection.continuation.caller" binder of
      Right (ident, _) -> Just ident
      Left _ -> Nothing
    astIdentToLM ident = LM.Identity
      (entitySpelling (identEntity ident))
      (maybe "" id (identUnit ident))
      (maybe "" id (identModule ident))
      (identName ident)
      (identNamespace ident)
      (fmap fromInteger (identOrdinal ident))
      (identParent ident)

-- | Print strings resolve to kind=addr statics slots. @cgData@
-- indexes are metadata identities only (never runtime storage), so
-- every module string must name a statics-table position through
-- the existing statics window; a string without a slot refuses
-- here instead of faulting at load time.
resolvePrintStrings :: CollectionGeometry -> AstDoc -> Either String [(String, Int)]
resolvePrintStrings geo doc = do
  pairs <- mapM admitOne
    [(binder, bytes) | AstString binder bytes <- astItems doc]
  unless (not (null pairs))
    (Left "frame continuation needs printable string candidates in its data bindings")
  mapM resolveOne pairs
  where
    admitOne (binder, bytes) = do
      (ident, _) <- admitTopIdentity "collection.strings" binder
      pure (ident, bytes)
    resolveOne (ident, bytes) = case elemIndex ident (cgStatics geo) of
      Just idx -> Right (bytes, idx)
      Nothing -> Left ("print string without a kind=addr statics slot: " ++ LM.prettyIdentity ident)

-- | The exact import-wrapper profile: boundary agreement, the v1.5
-- tail gate, the single import transfer with top-level discipline,
-- the canonical w0 bank write plus transfer plus status return, a
-- full structural validation of the prefix through the frozen
-- validator on a derived plan (same slots, same worker and hashes,
-- cumulative v1.4 gate), an explicit v1.5 pure-subset vocabulary
-- pin, and the emission budget. This is not weaker than the frozen
-- path: every structural check the frozen validator would run on a
-- sibling wrapper runs here on the import wrapper, with only the
-- target ownership rule replaced by imports-table resolution. A
-- bare target+put_next without bank writes, an uninitialized bank
-- slot, or a backward branch all refuse.
checkImportWrapper :: [LM.Identity] -> [LM.Identity] -> String -> LM.Identity -> Integer -> Plan -> Either String ()
checkImportWrapper sibPool importPool owner ident label plan = do
  let ctx = "collection." ++ LM.prettyIdentity ident ++ ".import-wrapper"
  checkTailIdentity owner ident label plan
  unless (aGate (pAdmission plan) == planGateV15)
    (Left (ctx ++ ": import wrappers are v1.5 tail plans"))
  unless (not (any isFrameOp (pCode plan)))
    (Left (ctx ++ ": import wrapper carries a frame op; it joins on the v1.11 frame seam"))
  transferTb <- case [tb | OGetOwnInfo tb <- pCode plan] of
    [tb] -> Right tb
    _ -> Left (ctx ++ ": import wrapper carries exactly one transfer")
  unless (length [() | OPutNext <- pCode plan] == 1)
    (Left (ctx ++ ": import wrapper carries exactly one put_next marker"))
  -- One pooled 'Set' per pool serves this transfer probe instead of
  -- two per-call linear scans (See Note [B3 Collection Set Probes]).
  let transferKey = LM.identityKey (targetIdent transferTb)
      sibSet = Set.fromList (map LM.identityKey sibPool)
      importSet = Set.fromList (map LM.identityKey importPool)
  unless (Set.notMember transferKey sibSet && Set.member transferKey importSet)
    (Left (ctx ++ ": wrapper transfer is not a declared import: " ++ LM.prettyIdentity (targetIdent transferTb)))
  checkImportTarget transferTb
  (prefix, bankSlot) <- stripWrapperTerminal ctx transferTb (pCode plan)
  mapM_ (checkWrapperPrefixOp ctx) prefix
  let derived = Plan (pWorker plan) (pMethod plan) (pDocHash plan) (pSrcHash plan) (pReserved plan) (pSlots plan) (prefix ++ [OALoad 1, OGetField, OLdcInt 0, OLLoad bankSlot, OLAStore, OLdcInt 2, OIReturn]) (Admission (pWorker plan) (pDocHash plan) (pSrcHash plan) planGateV14)
  validatePlan derived
  unless (length (pCode plan) + 3 <= limitMaxInstructions)
    (Left (ctx ++ ": wrapper exceeds the instruction bound of " ++ show limitMaxInstructions))
  where
    stripWrapperTerminal c tb code
      | length code >= 11 =
          case splitAt (length code - 11) code of
            (prefix, [OALoad 1, OGetField, OLdcInt 0, OLLoad slot, OLAStore, OALoad 1, OALoad 0, OGetOwnInfo tb', OPutNext, OLdcInt 0, OIReturn])
              | targetIdent tb' == targetIdent tb -> Right (prefix, slot)
            _ -> Left (c ++ ": import wrapper does not end with the canonical w0 bank write, transfer and status return")
      | otherwise = Left (c ++ ": import wrapper does not end with the canonical w0 bank write, transfer and status return")

-- | The v1.5 pure subset admitted in wrapper prefixes: the base
-- scalar ops with the word extensions plus fixed float addition and
-- the bitcasts. Comparisons, float and double division and
-- multiplication, float conversion, sqrt, tail and frame carriers
-- refuse here with the v1.5 gate named. Fail-closed: any future op
-- refuses until this list admits it.
checkWrapperPrefixOp :: String -> Op -> Either String ()
checkWrapperPrefixOp ctx op = case op of
  OALoad _ -> Right ()
  OLLoad _ -> Right ()
  OILoad _ -> Right ()
  OLStore _ -> Right ()
  OIStore _ -> Right ()
  OLdcLong _ -> Right ()
  OLdcInt _ -> Right ()
  OGetField -> Right ()
  OLALoad -> Right ()
  OLAStore -> Right ()
  OLAdd -> Right ()
  OLSub -> Right ()
  OLMul -> Right ()
  OLCmp -> Right ()
  OLAnd -> Right ()
  OLOr -> Right ()
  OLXor -> Right ()
  OLShl -> Right ()
  OLShr -> Right ()
  OLUShr -> Right ()
  OL2I -> Right ()
  OI2L -> Right ()
  OFAdd -> Right ()
  ODAdd -> Right ()
  OIntBitsToFloat -> Right ()
  OFloatToRawIntBits -> Right ()
  OLongBitsToDouble -> Right ()
  ODoubleToRawLongBits -> Right ()
  OIfeq _ -> Right ()
  OIflt _ -> Right ()
  OGoto _ -> Right ()
  OLabel _ _ -> Right ()
  OIReturn -> Right ()
  _ -> Left (ctx ++ ": wrapper prefix carries a non-v1.5 op")

-- | Request-lane reconciliation: the typed boundary the frozen
-- request validator cannot cross. Modules without special entries
-- validate exactly as before (same function, same messages).
-- Modules with import-wrapper or frame-continuation entries validate
-- through a full-strength mirror that routes each embedded body by
-- entry kind: ordinary bodies through the frozen validator, import
-- wrappers through the exact wrapper profile, continuations through
-- the continuation guard (same strength as the frozen validator in
-- generalized form; the frozen gate admits only the exact template
-- instance, never the combined shape). Frozen @validatePlan@ itself
-- stays untouched; only the routing is new.
validateSpecialModule :: AstDoc -> ModuleRequest -> Either String ()
validateSpecialModule doc request
  | null specialBindings = validateSourceModuleRequest doc request
  | otherwise = do
      geo <- collectionGeometry request
      placed <- collectEntryMethods doc request
      validateRoutedRequest doc geo placed request
  where
    bindings = mrBindings request
    sibPool = map mbId bindings
    importPool = map LM.importId (mrImports request)
    specialBindings =
      [ binding
      | binding <- bindings
      , Just plan <- [mbBody binding]
      , classifyEntry sibPool importPool plan /= OrdinaryEntry
      ]

-- | Small mirrors of the frozen request helpers (same checks, same
-- messages); the body validation step is the only routed part.
routedRequirePresent :: String -> String -> Maybe a -> Either String ()
routedRequirePresent ctx key value = case value of
  Nothing -> Left (ctx ++ ": planned binding needs \"" ++ key ++ "\"")
  Just _ -> Right ()

routedForbidPresent :: String -> String -> Maybe a -> Either String ()
routedForbidPresent ctx key value = case value of
  Nothing -> Right ()
  Just _ -> Left (ctx ++ ": binding must not carry \"" ++ key ++ "\"")

-- | Planned kinds ship an embedded scalar plan except for closed
-- REF\/VOID tail bodies, which ride exactly one validated body
-- alternative (the same rule as the frozen 'requirePlanned', via the
-- same function, never a rephrased mirror): a plan-less binding must
-- name its alternative, and the alternative must agree with the
-- binding row, so neither a silent gap nor a double carrier can pass
-- the routed mirror.
routedRequirePlannedOrAlt :: String -> ModuleRequest -> [LM.Identity] -> [LM.Identity] -> ModuleBinding -> Either String ()
routedRequirePlannedOrAlt ctx r providedIds importIds binding = do
  routedForbidPresent ctx "bytes" (mbBytes binding)
  routedForbidPresent ctx "refusal" (mbRefusal binding)
  case mbBody binding of
    Just _ -> Right ()
    -- The routed mirror receives the exact frozen pools (bindings plus
    -- statics plus constructors, imports separately) from its caller,
    -- so the same 'validateBodyAlt' function agrees the alternative
    -- here, never a rephrased pool or a second rule.
    Nothing -> case [alt | alt <- mrBodyAlts r, rbaIdent alt == mbId binding] of
      [alt] -> validateBodyAlt r providedIds importIds alt
      _ -> Left (ctx ++ ": planned binding needs a body plan or exactly one body alternative")
  case mbInfo binding of
    Nothing -> Left (ctx ++ ": planned binding needs body metadata")
    Just _ -> Right ()

routedRequireMember :: String -> [LM.Identity] -> LM.Identity -> Either String ()
routedRequireMember ctx pool ident =
  unless (ident `elem` pool)
    (Left ("unresolved reference at " ++ ctx ++ ": " ++ LM.prettyIdentity ident))

routedForbidRefused :: String -> ModuleBinding -> Either String ()
routedForbidRefused ctx binding = case mbKind binding of
  LM.KindRefused -> Left (ctx ++ ": refused kind prohibited under full coverage")
  LM.KindBottomCaf -> Left (ctx ++ ": bottom CAF kind is not a plan binding kind")
  LM.KindForwardFunction -> Left (ctx ++ ": forwarded function kind is not a plan binding kind")
  _ -> Right ()

routedValidateImport :: ModuleRequest -> LM.Import -> Either String ()
routedValidateImport r imp =
  unless (LM.identUnit (LM.importId imp) /= mrUnit r
    || LM.identModule (LM.importId imp) /= mrModule r)
    (Left "request.imports[] references the request module itself")

-- | The request mirror: every check of the frozen request validator
-- in the same order with the same messages, except the embedded
-- body step, which routes by entry kind.
validateRoutedRequest :: AstDoc -> CollectionGeometry -> [(LM.Identity, Integer, Maybe Plan, [MethodInfo])] -> ModuleRequest -> Either String ()
validateRoutedRequest doc geo placed request = do
  let bindings = mrBindings request
      bindingIds = map mbId bindings
      staticIds = map LM.staticEntryId (mrStatics request)
      ctorIds = map LM.ctorId (mrConstructors request)
      importIds = map LM.importId (mrImports request)
      providedIds = bindingIds ++ staticIds ++ ctorIds
      literalLabels = map litLabel (mrLiterals request)
      plannedBindings =
        [ binding | binding <- bindings, case mbBody binding of Just _ -> True; Nothing -> False ]
  unless (not (null (mrUnit request))) (Left "request.unit is empty")
  unless (not (null (mrModule request))) (Left "request.module is empty")
  unless (not (null (mrDocHash request))) (Left "request.doc_sha256 is empty")
  unless (not (null (mrSrcHash request))) (Left "request.source_sha256 is empty")
  unless (not (null (mrBlockEntries request))) (Left "request.block_entries is empty")
  unless (null (mrRefusedBindings request) && null (mrRefusedRefs request))
    (Left "request coverage \"full\" requires empty refused bindings and references")
  routedUniqueKeys "request bindings" (map LM.identityKey bindingIds)
  routedUniqueKeys "request statics" (map LM.identityKey staticIds)
  routedUniqueKeys "request constructors" (map LM.identityKey ctorIds)
  routedUniqueKeys "request imports" (map LM.identityKey importIds)
  routedUniqueKeys "request literals" literalLabels
  routedUniqueKeys "request static definitions" (map (LM.identityKey . LM.staticDefId) (mrStaticDefs request))
  mapM_ (routedForbidRefused "request.bindings[]") bindings
  mapM_ (routedValidateImport request) (mrImports request)
  validateSourceStaticDefinitions doc request
  mapM_ (validateRoutedBinding doc geo placed providedIds importIds request) bindings
  routedUniqueKeys "request methods"
    [ mOwner (pMethod (routedExpectPlan binding)) ++ "." ++ mName (pMethod (routedExpectPlan binding))
    | binding <- plannedBindings
    ]
  routedUniqueKeys "request labels"
    [show label | binding <- bindings, Just label <- [mbLabel binding]]
  mapM_ (routedRequireMember "request.block_entries" bindingIds) (mrBlockEntries request)
  case mrProgramEntry request of
    Nothing -> pure ()
    Just entry -> do
      unless (not (null (peDeclaringModule entry)))
        (Left "request.program_entry.declaring_module is empty")
      unless (LM.identName (peWorker entry) == "main")
        (Left "request.program_entry.worker is not main")
      -- The recorded declaring module is the owning request module,
      -- recorded at produce time from the owning document ('astModule'
      -- at 'programEntry', carried as 'mrModule' here) — never the
      -- colon-stripped worker module. The worker identity itself stays
      -- the exact compiler-exported root (name, membership and the
      -- produce-time exactness gate); no binder-exported criterion is
      -- added here.
      unless (peDeclaringModule entry == mrModule request)
        (Left "request.program_entry.declaring_module disagrees with the owning request module")
      routedRequireMember "request.program_entry.worker" bindingIds (peWorker entry)
  unless (null (mrBindings request) || not (null (mrInventory request)))
    (Left "request.inventory is empty while bindings are present")
  mapM_ (routedRequireMember "request.inventory" (bindingIds ++ staticIds)) (mrInventory request)
  mapM_ (routedRequireMember "request.bindings-in-inventory" (mrInventory request)) bindingIds
  mapM_ (routedRequireMember "request.statics-in-inventory" (mrInventory request)) staticIds

-- | The binding mirror of the frozen request validator: kind and
-- field agreement, identity and hash agreement, metadata agreement
-- and reference resolution match the frozen step; only the embedded
-- plan body routes by entry kind. Refused kinds are impossible here
-- (the caller already forbade them), so the refused arm reuses the
-- frozen presence template.
validateRoutedBinding :: AstDoc -> CollectionGeometry -> [(LM.Identity, Integer, Maybe Plan, [MethodInfo])] -> [LM.Identity] -> [LM.Identity] -> ModuleRequest -> ModuleBinding -> Either String ()
validateRoutedBinding doc geo placed providedIds importIds r binding = do
  let ident = mbId binding
      ctx = "request.bindings[] (" ++ LM.prettyIdentity ident ++ ")"
  case mbKind binding of
    LM.KindFunction -> do
      routedRequirePresent ctx "label" (mbLabel binding)
      routedRequirePresent ctx "arity" (mbArity binding)
      routedRequirePresent ctx "arg_reps" (mbArgReps binding)
      routedForbidPresent ctx "bytes" (mbBytes binding)
      routedForbidPresent ctx "refusal" (mbRefusal binding)
      routedRequirePlannedOrAlt ctx r providedIds importIds binding
    LM.KindCaf -> do
      routedRequirePresent ctx "label" (mbLabel binding)
      routedForbidPresent ctx "arity" (mbArity binding)
      routedForbidPresent ctx "arg_reps" (mbArgReps binding)
      routedForbidPresent ctx "result_reps" (mbResultReps binding)
      routedForbidPresent ctx "bytes" (mbBytes binding)
      routedForbidPresent ctx "refusal" (mbRefusal binding)
      routedRequirePlannedOrAlt ctx r providedIds importIds binding
    LM.KindStatic -> do
      routedForbidPresent ctx "label" (mbLabel binding)
      routedForbidPresent ctx "arity" (mbArity binding)
      routedForbidPresent ctx "arg_reps" (mbArgReps binding)
      routedForbidPresent ctx "result_reps" (mbResultReps binding)
      routedForbidPresent ctx "bytes" (mbBytes binding)
      routedForbidPresent ctx "refusal" (mbRefusal binding)
      routedForbidPresent ctx "body" (mbBody binding)
      routedForbidPresent ctx "info" (mbInfo binding)
      unless (ident `elem` map LM.staticDefId (mrStaticDefs r))
        (Left (ctx ++ ": static binding without a matching static definition"))
    LM.KindAddr -> do
      routedForbidPresent ctx "label" (mbLabel binding)
      routedForbidPresent ctx "arity" (mbArity binding)
      routedForbidPresent ctx "arg_reps" (mbArgReps binding)
      routedForbidPresent ctx "result_reps" (mbResultReps binding)
      routedForbidPresent ctx "body" (mbBody binding)
      routedForbidPresent ctx "info" (mbInfo binding)
      routedForbidPresent ctx "refusal" (mbRefusal binding)
      case mbBytes binding of
        Nothing -> Left (ctx ++ ": address binding needs \"bytes\"")
        Just bytes -> unless (all isHexDigit bytes && even (length bytes))
          (Left (ctx ++ ": \"bytes\" must be even-length hexadecimal"))
    LM.KindRefused -> do
      routedForbidPresent ctx "label" (mbLabel binding)
      routedForbidPresent ctx "arity" (mbArity binding)
      routedForbidPresent ctx "arg_reps" (mbArgReps binding)
      routedForbidPresent ctx "result_reps" (mbResultReps binding)
      routedForbidPresent ctx "bytes" (mbBytes binding)
      routedForbidPresent ctx "body" (mbBody binding)
      routedForbidPresent ctx "info" (mbInfo binding)
      case mbRefusal binding of
        Nothing -> Left (ctx ++ ": refused binding needs a reason")
        Just reason -> unless (not (null reason)) (Left (ctx ++ ": empty refusal reason"))
    -- 'LM.KindBottomCaf' is a manifest link kind, not a plan input:
    -- refuse explicitly instead of aliasing to the ordinary CAF arm.
    LM.KindBottomCaf ->
      Left (ctx ++ ": bottom CAF kind is not a plan binding kind")
    -- 'LM.KindForwardFunction' is likewise a link-only kind:
    -- refuse explicitly instead of aliasing to the ordinary
    -- function arm (which would drop the @forwarded@ marker).
    LM.KindForwardFunction ->
      Left (ctx ++ ": forwarded function kind is not a plan binding kind")
  case (mbKind binding, mbBody binding) of
    -- A plan-less REF binding still pins its module-global label
    -- against the actual placement: exactly one placed entry, and the
    -- request-recorded label agrees with it. The body itself is agreed
    -- through the validated alternative above, so no plan hashes or
    -- worker identity apply here. Static and address bindings carry
    -- no body, label or placement by construction, so this guard
    -- covers genuine executable alternative bindings only.
    (kind, Nothing)
      | kind == LM.KindFunction || kind == LM.KindCaf -> do
      placedLabel <- case [l | (i, l, _, _) <- placed, i == ident] of
        [found] -> Right found
        _ -> Left (ctx ++ ": routed binding without exactly one placed method")
      case mbLabel binding of
        Just recorded -> unless (recorded == placedLabel)
          (Left (ctx ++ ": routed binding label disagrees with the placed method"))
        Nothing -> Left (ctx ++ ": routed binding without a module-global label")
    (_, Nothing) -> pure ()
    (_, Just plan) -> do
      let worker = pWorker plan
      unless (wUnit worker == LM.identUnit ident
        && wModule worker == LM.identModule ident
        && wName worker == LM.identName ident
        && wNs worker == LM.identNs ident)
        (Left (ctx ++ ": identity disagrees with the embedded plan worker"))
      unless (pDocHash plan == mrDocHash r && pSrcHash plan == mrSrcHash r)
        (Left (ctx ++ ": embedded plan hashes differ from the request"))
      -- The routed label comes from the actual placement context, not
      -- from thin air: the binding must be exactly one placed entry,
      -- and the request-recorded label must agree with that
      -- placement, so a hand-built label can never route a foreign
      -- body into the join.
      placedLabel <- case [l | (i, l, _, _) <- placed, i == ident] of
        [found] -> Right found
        _ -> Left (ctx ++ ": routed binding without exactly one placed method")
      case mbLabel binding of
        Just recorded -> unless (recorded == placedLabel)
          (Left (ctx ++ ": routed binding label disagrees with the placed method"))
        Nothing -> Left (ctx ++ ": routed binding without a module-global label")
      checkRoutedBody doc geo placed providedIds importIds ident placedLabel plan
  case mbInfo binding of
    Nothing -> pure ()
    Just info -> do
      unless (not (null (biDescriptor info))) (Left (ctx ++ ": empty info descriptor"))
      mapM_ (routedRequireMember (ctx ++ ".captures") (providedIds ++ importIds)) (biCaptures info)
      case biResume info of
        Nothing -> pure ()
        Just resume -> routedRequireMember (ctx ++ ".resume")
          ([mbId planned | planned <- mrBindings r] ++ importIds) resume
  mapM_ (routedRequireMember (ctx ++ ".refs") (providedIds ++ importIds)) (mbRefs binding)

-- | Local replicas of the frozen binding helpers the request mirror
-- needs but the frozen request module does not export: the planned
-- body projector (same partiality contract) and the within-table
-- uniqueness check (same refusal message).
routedExpectPlan :: ModuleBinding -> Plan
routedExpectPlan binding = case mbBody binding of
  Just plan -> plan
  Nothing -> error "ModuleCollection.routed body: missing plan on validated binding"

routedUniqueKeys :: String -> [String] -> Either String ()
routedUniqueKeys ctx keys =
  unless (hasNoDupsOnSet id keys) (Left ("duplicated entry at " ++ ctx))

-- | Whether one routed frame body carries its own resume region: the
-- single @resume_info@ reference names a label the body itself
-- leads. Legacy combined generic0 shapes do (entry plus resume
-- regions in one plan); relocated pair entry halves do not (the
-- resume half carries the lead label, never the entry half).
hasResumeRegion :: Plan -> Bool
hasResumeRegion plan = case [name | OResumeInfo name <- pCode plan] of
  [resumeName] -> any (isLead resumeName) (pCode plan)
  _ -> False
  where
    isLead want (OLabel name _) = name == want
    isLead _ _ = False

-- | The routed body step: ordinary bodies validate through the frozen
-- plan gate (same function, same strength); import wrappers validate
-- through the exact wrapper profile; frame bodies route by shape. A
-- body carrying its own resume region is a legacy combined generic0
-- shape: it validates through the pre-existing continuation guard
-- ('matchContinuation'), exactly as before the pair bridge — the
-- combined shape (three ireturns where the frozen v1.11 gate admits
-- one or two) never reaches the frozen gate. A frame body without
-- its own resume region is a relocated pair entry half: it validates
-- through the frozen gate ('validatePlan' admits single bodies) plus
-- the half-local entry pins ('checkRoutedContinuation'), which carry
-- the same strength for the entry side. Pair halves are validated on
-- their own per-half bounds, never the combined pair shape through
-- the frozen gate, and the full pair guard runs once at the pair
-- assembly over the retained halves — never here, never twice, never
-- a weaker path.
checkRoutedBody :: AstDoc -> CollectionGeometry -> [(LM.Identity, Integer, Maybe Plan, [MethodInfo])] -> [LM.Identity] -> [LM.Identity] -> LM.Identity -> Integer -> Plan -> Either String ()
checkRoutedBody doc geo placed _providedIds importIds ident label plan =
  case classifyEntry sibPool importPool plan of
    OrdinaryEntry -> validatePlan plan
    ImportWrapperEntry -> checkImportWrapper sibPool importPool (cgOwner geo) ident label plan
    FrameContinuationEntry -> case [infos | (i, _, _, infos) <- placed, i == ident] of
      [infos]
        | hasResumeRegion plan -> case matchContinuation doc geo placed (ident, label, plan, infos) of
            Left err -> Left err
            Right _ -> Right ()
        | otherwise -> checkRoutedContinuation doc geo placed ident plan infos
      _ -> Left ("collection." ++ LM.prettyIdentity ident ++ ": continuation entry without exactly one placed method")
  where
    sibPool = [entryIdent | (entryIdent, _, _, _) <- placed]
    importPool = importIds
