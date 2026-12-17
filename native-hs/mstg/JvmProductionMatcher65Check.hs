-- SPDX-License-Identifier: Apache-2.0
-- | Triad for omitted-result matcher closures whose tail applies an
-- archive-stamped forwarder (the captured $mApp shape: a reentrant
-- scrut/cont/fail matcher, omitted closure reps, let-bound success
-- and failure satellites forwarding to cont/fail, tail-applying the
-- stamped callee to scrut/success/failure). (R) with no stamp the
-- tail callee is unknown to the planner and the matcher refuses
-- "uninferrable result reps" even though emission would admit the
-- exact archive-stamped import. (+) a KindForwardFunction stamp
-- (validated in 'buildBootArchiveIndex': label>=0, arity>0, absent
-- result reps) seeds the planner map, for any stamped identity,
-- and the matcher emits; emission still re-validates saturated
-- arity, physical arg reps, shadowing, sibling and slot absence.
-- A concrete-result caller tail-applying the same-run matcher
-- (and a direct concrete caller of the stamped import) emits
-- only when the linked proof re-seeds the stamped evidence under
-- the same sibling/shadow/slot gates; the unstamped and
-- absent-result-unstamped variants refuse at planning. The
-- cross-module form splits the matcher into its own module and
-- the concrete caller into "Caller" (no local constructors,
-- externals wrapping only @w@): the caller's emission proof of
-- @w@ seeds from Matcher's defining-module imports/stamps and
-- slot exclusion, even though Caller imports only @w@ and never
-- $mApp; a missing stamp on the defining import, or a stamped
-- caller-side provider for a different tail callee, refuses.
-- (-) unstamped, partial-arity, wrong-arg-rep, forged-stamp,
-- nonbinding-entity stamp, duplicate-stamp (cross- and
-- same-manifest), let/formal/scrutinee/alt-field-shadowed,
-- self-cycle, mutual-cycle and same-run-sibling-clash shapes
-- all refuse. A void-formal stamped callee (logical arity above
-- its physical reps) with a token actual in the tail emits.
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionMatcher65Check.hs
module Main (main) where

import Control.Monad (unless)
import qualified Data.ByteString as BS
import Data.List (isInfixOf)
import MstgAst
import JvmProductionLower (lowerProductionArchiveWith)
import qualified LinkMetadata as LM
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, modName :: String
unitName = "main"; modName = "Matcher65Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just modName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
scrutId, contId, failId, wildId :: MstgIdent
scrutId = loc "scrut" 2; contId = loc "cont" 3; failId = loc "fail" 4
wildId = loc "wild" 5
satFId, satCId, satDId, satDsId, satNId, voidId, tokId :: MstgIdent
satFId = loc "satF" 7; satCId = loc "satC" 9
satDId = loc "d" 10; satDsId = loc "ds" 11; satNId = loc "n" 12
voidId = loc "void" 8; tokId = loc "tok" 6
tyId, tlCon :: MstgIdent
tyId = MstgIdent (Just unitName) (Just modName) "t" "T" Nothing Nothing
tlCon = MstgIdent (Just unitName) (Just modName) "d" "TL" Nothing Nothing
mAppId :: MstgIdent
mAppId = MstgIdent (Just "ghc-internal")
  (Just "GHC.Internal.Data.Typeable.Internal") "v" "$mApp" Nothing Nothing
mmXId :: MstgIdent
mmXId = MstgIdent (Just "ghc-internal")
  (Just "GHC.Internal.Data.Typeable.Internal") "v" "mmX" Nothing Nothing
zzId :: MstgIdent
zzId = MstgIdent (Just "ghc-internal")
  (Just "GHC.Internal.Data.Typeable.Internal") "v" "zzOther" Nothing Nothing
topIn :: String -> String -> MstgIdent
topIn m n = MstgIdent (Just unitName) (Just m) "v" n Nothing Nothing
bnd :: MstgIdent -> String -> MstgBinder
bnd i r = MstgBinder i [MstgRep r] Nothing
var :: MstgIdent -> MstgArg
var = MVarArg
formals :: [MstgBinder]
formals = [bnd scrutId "lifted", bnd contId "lifted", bnd failId "lifted"]
satFBind :: MstgBind
satFBind = MstgBind (bnd satFId "lifted")
  (MClosure "reentrant" "current" []
    [MstgBinder voidId [] Nothing]
    (MApp failId [var scrutId]) Nothing Nothing)
satCBind :: MstgBind
satCBind = MstgBind (bnd satCId "lifted")
  (MClosure "reentrant" "current" []
    [bnd satDId "lifted", bnd satDsId "lifted", bnd satNId "lifted"]
    (MCase (MVar satDsId) (bnd wildId "lifted") (MAlgAlt tyId)
      [MstgAlt (MDataAlt tlCon) [] (MApp contId [var satDsId, var satNId])])
    Nothing Nothing)
matcherBind :: MstgExpr -> MstgBind
matcherBind body = MstgBind (MstgBinder (top "w") [MstgRep "lifted"] (Just True))
  (MClosure "reentrant" "dont-care" [] formals body Nothing Nothing)
tailTo :: MstgIdent -> [MstgArg] -> MstgBind
tailTo callee args = matcherBind (MLet False [satFBind]
  (MLet False [satCBind] (MApp callee args)))
goodTail :: MstgIdent -> MstgBind
goodTail callee = tailTo callee [var scrutId, var satCId, var satFId]
-- Concrete-result caller of the same-run matcher @w@: its tail
-- application is admitted at emission only by re-proving @w@ as a
-- forwarder under the stamped evidence for its own tail callee.
concreteCallerBind :: MstgBind
concreteCallerBind = MstgBind (MstgBinder (top "cw") [MstgRep "lifted"] (Just True))
  (MClosure "reentrant" "dont-care" [] formals
    (MApp (top "w") [var scrutId, var contId, var failId])
    (Just [MstgRep "lifted"]) Nothing)
-- Direct concrete-result caller of the stamped import itself.
directConcreteBind :: MstgBind
directConcreteBind = MstgBind (MstgBinder (top "cd") [MstgRep "lifted"] (Just True))
  (MClosure "reentrant" "dont-care" [] formals
    (MApp mAppId [var scrutId, var contId, var failId])
    (Just [MstgRep "lifted"]) Nothing)
-- Cross-module shape: the matcher @w@ lives in its own module
-- ("Matcher", with its local constructor) and tail-applies the
-- stamped $mApp it imports there; the concrete caller @cw@ lives
-- in module "Caller" (no local constructors), imports only @w@,
-- and references $mApp nowhere. Its emission proof of @w@ must
-- therefore seed from Matcher's imports/stamps, never Caller's.
matcherModName, callerModName :: String
matcherModName = "Matcher"; callerModName = "Caller"
wXId, cwXId, cdXId, tyXId, tlConX :: MstgIdent
wXId = topIn matcherModName "w"
cwXId = topIn callerModName "cw"
cdXId = topIn callerModName "cd"
tyXId = MstgIdent (Just unitName) (Just matcherModName) "t" "T" Nothing Nothing
tlConX = MstgIdent (Just unitName) (Just matcherModName) "d" "TL" Nothing Nothing
satCXBind :: MstgBind
satCXBind = MstgBind (bnd satCId "lifted")
  (MClosure "reentrant" "current" []
    [bnd satDId "lifted", bnd satDsId "lifted", bnd satNId "lifted"]
    (MCase (MVar satDsId) (bnd wildId "lifted") (MAlgAlt tyXId)
      [MstgAlt (MDataAlt tlConX) [] (MApp contId [var satDsId, var satNId])])
    Nothing Nothing)
xMatcherBind :: MstgExpr -> MstgBind
xMatcherBind body = MstgBind (MstgBinder wXId [MstgRep "lifted"] (Just True))
  (MClosure "reentrant" "dont-care" [] formals body Nothing Nothing)
xGoodTail :: MstgBind
xGoodTail = xMatcherBind (MLet False [satFBind]
  (MLet False [satCXBind] (MApp mAppId [var scrutId, var satCId, var satFId])))
xWrongTail :: MstgBind
xWrongTail = xMatcherBind (MLet False [satFBind]
  (MLet False [satCXBind] (MApp zzId [var scrutId, var satCId, var satFId])))
xConcreteCallerBind :: MstgBind
xConcreteCallerBind = MstgBind (MstgBinder cwXId [MstgRep "lifted"] (Just True))
  (MClosure "reentrant" "dont-care" [] formals
    (MApp wXId [var scrutId, var contId, var failId])
    (Just [MstgRep "lifted"]) Nothing)
xDirectBind :: MstgBind
xDirectBind = MstgBind (MstgBinder cdXId [MstgRep "lifted"] (Just True))
  (MClosure "reentrant" "dont-care" [] formals
    (MApp mAppId [var scrutId, var contId, var failId])
    (Just [MstgRep "lifted"]) Nothing)
extForW :: MstgExternal
extForW = MstgExternal wXId 3 "absent" "other" (Just [MstgRep "lifted"]) Nothing
-- Void-formal matcher: logical arity 4 (the token counts), tail
-- supplying the token actual to a stamped callee whose archive
-- row carries logical arity 4 over three physical lifted reps.
voidFormals :: [MstgBinder]
voidFormals = [bnd scrutId "lifted", MstgBinder tokId [] Nothing
              , bnd contId "lifted", bnd failId "lifted"]
voidMatcherBind :: MstgBind
voidMatcherBind = MstgBind (MstgBinder (top "wv") [MstgRep "lifted"] (Just True))
  (MClosure "reentrant" "dont-care" [] voidFormals
    (MLet False [satFBind] (MLet False [satCBind]
      (MApp mAppId [var scrutId, var tokId, var satCId, var satFId])))
    Nothing Nothing)
shadowLetBind :: MstgBind
shadowLetBind = matcherBind (MLet False [satFBind]
  (MLet False [satCBind]
    (MLet False [MstgBind (bnd mAppId "lifted")
      (MThunk (MLit (NumberLit "int" "1")))]
      (MApp mAppId [var scrutId, var satCId, var satFId]))))
shadowFormalBind :: MstgBind
shadowFormalBind = MstgBind (MstgBinder (top "w") [MstgRep "lifted"] (Just True))
  (MClosure "reentrant" "dont-care" []
    [bnd scrutId "lifted", bnd contId "lifted", bnd failId "lifted"
    , bnd mAppId "int"]
    (MApp mAppId [var scrutId, var satCId, var satFId]) Nothing Nothing)
shadowScrutBind :: MstgBind
shadowScrutBind = matcherBind
  (MCase (MVar scrutId) (bnd mAppId "lifted") (MAlgAlt tyId)
    [MstgAlt (MDataAlt tlCon) []
      (MApp mAppId [var scrutId, var satCId, var satFId])])
shadowAltBind :: MstgBind
shadowAltBind = matcherBind
  (MCase (MVar scrutId) (bnd wildId "lifted") (MAlgAlt tyId)
    [MstgAlt (MDataAlt tlCon) [bnd mAppId "lifted"]
      (MApp mAppId [var scrutId, var satCId, var satFId])
    , MstgAlt MDefaultAlt [] (MApp contId [var scrutId])])
selfCycleBind :: MstgBind
selfCycleBind = MstgBind (MstgBinder (top "w") [MstgRep "lifted"] (Just True))
  (MClosure "reentrant" "dont-care" [] formals
    (MApp (top "w") [var scrutId, var contId, var failId]) Nothing Nothing)
mutualA, mutualB :: MstgBind
mutualA = MstgBind (MstgBinder (top "a") [MstgRep "lifted"] (Just True))
  (MClosure "reentrant" "dont-care" [] formals
    (MApp (top "b") [var scrutId, var contId, var failId]) Nothing Nothing)
mutualB = MstgBind (MstgBinder (top "b") [MstgRep "lifted"] (Just True))
  (MClosure "reentrant" "dont-care" [] formals
    (MApp (top "a") [var scrutId, var contId, var failId]) Nothing Nothing)
siblingClashBind :: MstgBind
siblingClashBind = MstgBind (MstgBinder mAppId [MstgRep "lifted"] (Just True))
  (MClosure "reentrant" "dont-care" []
    [bnd scrutId "lifted", bnd contId "lifted", bnd failId "lifted"]
    (MCon tlCon []) (Just [MstgRep "lifted"]) Nothing)
manifestWith :: MstgIdent -> LM.BindingKind -> Int -> [String]
             -> Maybe [String] -> LM.Manifest
manifestWith i kind arity argReps resReps = LM.Manifest
  { LM.manifestUnit = "ghc-internal"
  , LM.manifestModule = "GHC.Internal.Data.Typeable.Internal"
  , LM.manifestClass = "hs/ghc-internal/GHC/Internal/Data/Typeable/Internal"
  , LM.manifestBindings = [LM.Binding
      { LM.bindingId = LM.Identity
          { LM.identEntity = "binding", LM.identUnit = "ghc-internal"
          , LM.identModule = "GHC.Internal.Data.Typeable.Internal"
          , LM.identName = miName i, LM.identNs = "v"
          , LM.identOrd = Nothing, LM.identParent = Nothing }
      , LM.bindingRefs = [], LM.bindingKind = kind
      , LM.bindingLabel = Just 0, LM.bindingArity = Just arity
      , LM.bindingArgReps = Just argReps
      , LM.bindingResultReps = resReps, LM.bindingBytes = Nothing
      , LM.bindingRefusal = Nothing }]
  , LM.manifestImports = [], LM.manifestStatics = []
  , LM.manifestConstructors = [], LM.manifestStaticDefs = [] }
stamped :: MstgIdent -> LM.Manifest
stamped i = manifestWith i LM.KindForwardFunction 3
  ["lifted", "lifted", "lifted"] Nothing
unstamped :: MstgIdent -> LM.Manifest
unstamped i = manifestWith i LM.KindFunction 3
  ["lifted", "lifted", "lifted"] (Just ["lifted"])
-- Stamped shape but a nonbinding entity: 'manifestIdentity' drops
-- the entity, so the archive gate itself must refuse the row.
nonbindingStamped :: LM.Manifest
nonbindingStamped = (stamped mAppId)
  { LM.manifestBindings = map (\b -> b
      { LM.bindingId = (LM.bindingId b) { LM.identEntity = "constructor" } })
      (LM.manifestBindings (stamped mAppId)) }
-- The same stamped binding twice inside one manifest.
dupStamped :: LM.Manifest
dupStamped = case LM.manifestBindings (stamped mAppId) of
  (b : _) -> (stamped mAppId) { LM.manifestBindings = [b, b] }
  [] -> stamped mAppId
stampedVoid :: LM.Manifest
stampedVoid = manifestWith mAppId LM.KindForwardFunction 4
  ["lifted", "lifted", "lifted"] Nothing
extFor :: MstgIdent -> MstgExternal
extFor i = MstgExternal i 3 "absent" "other" (Just [MstgRep "lifted"]) Nothing
extForVoid :: MstgIdent -> MstgExternal
extForVoid i = MstgExternal i 4 "absent" "other" (Just [MstgRep "lifted"]) Nothing
moduleFor :: [MstgExternal] -> [MstgBind] -> MstgModule
moduleFor exts binds = MstgModule
  { mstgUnit = unitName, mstgName = modName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon tlCon tyId 1 0 (FieldReps [])]
  , mstgTyCons = [MstgTyCon tyId [(tlCon, 1)]]
  , mstgExternals = exts
  , mstgItems = [MBindGroup False binds] }
runM :: [LM.Manifest] -> [MstgExternal] -> [MstgBind]
     -> Either String ([(String, BS.ByteString)], BS.ByteString)
runM mans exts binds = lowerProductionArchiveWith mans [moduleFor exts binds]
matcherModuleFor :: [MstgExternal] -> [MstgBind] -> MstgModule
matcherModuleFor exts binds = MstgModule
  { mstgUnit = unitName, mstgName = matcherModName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon tlConX tyXId 1 0 (FieldReps [])]
  , mstgTyCons = [MstgTyCon tyXId [(tlConX, 1)]]
  , mstgExternals = exts
  , mstgItems = [MBindGroup False binds] }
callerModuleFor :: [MstgExternal] -> [MstgBind] -> MstgModule
callerModuleFor exts binds = MstgModule
  { mstgUnit = unitName, mstgName = callerModName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = []
  , mstgExternals = exts
  , mstgItems = [MBindGroup False binds] }
runCross :: [LM.Manifest] -> [MstgExternal] -> [MstgBind]
         -> [MstgExternal] -> [MstgBind]
         -> Either String ([(String, BS.ByteString)], BS.ByteString)
runCross mans mExts mBinds cExts cBinds = lowerProductionArchiveWith mans
  [matcherModuleFor mExts mBinds, callerModuleFor cExts cBinds]
-- Unstamped zzOther row on its own archive class (the stamped
-- $mApp row carries the shared Typeable.Internal class).
unstampedZz :: LM.Manifest
unstampedZz = (unstamped zzId)
  { LM.manifestClass = "hs/ghc-internal/GHC/Internal/Data/Typeable/InternalZZ" }
-- | T15186A shape (fwd272): module "Bar" top @$mPointerExpr@ binds
-- @_sat0@\/@_sat1@ in a case alternative; @_sat1@ (free fail\/cont\/ds2,
-- formals @$d~\/ds3\/ds4@) binds @_sat2@\/@_sat3@ and tail-applies the
-- sibling module "T15186A" top @$mEmptyAssn@, a same-run @ResForward@
-- top proved only under the joint group. (R) nested planning seeded
-- from Bar's own tops alone drops that proof and refuses
-- "uninferrable result reps" at @_sat1@. (+) the linked seed
-- re-proves; the same-module variant emits as before. (-)
-- arity-mismatched, non-forwarder-sibling and archive-only
-- (stamped but not same-run) tail callees, and the sibling callee
-- hidden by an enclosing let thunk or int formal under its exact
-- top identity, all refuse "uninferrable result reps".
aModName, barModName :: String
aModName = "T15186A"; barModName = "Bar"
emptyAssnId, colonGtId, otherTopId, ptrExprId, archFwdId :: MstgIdent
emptyAssnId = topIn aModName "$mEmptyAssn"
colonGtId = topIn aModName "$m:>"
otherTopId = topIn aModName "$mOther"
ptrExprId = topIn barModName "$mPointerExpr"
archFwdId = MstgIdent (Just "ghc-internal")
  (Just "GHC.Internal.Data.Typeable.Internal") "v" "$mArch" Nothing Nothing
aTyId, aConId, bTyId, bConId :: MstgIdent
aTyId = MstgIdent (Just unitName) (Just aModName) "t" "DropResult" Nothing Nothing
aConId = MstgIdent (Just unitName) (Just aModName) "d" "DropEmpty" Nothing Nothing
bTyId = MstgIdent (Just unitName) (Just barModName) "t" "Expr" Nothing Nothing
bConId = MstgIdent (Just unitName) (Just barModName) "d" "App" Nothing Nothing
scrut0Id, cont0Id, fail0Id, wild0Id :: MstgIdent
scrut0Id = loc "scrut" 0; cont0Id = loc "cont" 0; fail0Id = loc "fail" 0
wild0Id = loc "wild" 0
ds1Id, ds2Id, ds3Id, ds4Id, wild2Id :: MstgIdent
ds1Id = loc "ds1" 0; ds2Id = loc "ds2" 0; ds3Id = loc "ds3" 0; ds4Id = loc "ds4" 0
wild2Id = loc "wild2" 0
sat0Id, sat1Id, sat2Id, sat3Id :: MstgIdent
sat0Id = loc "$mPointerExpr_sat" 0; sat1Id = loc "$mPointerExpr_sat" 1
sat2Id = loc "$mPointerExpr_sat" 2; sat3Id = loc "$mPointerExpr_sat" 3
d0Id, d1Id, poundId :: MstgIdent
d0Id = loc "$d~" 0; d1Id = loc "$d~1" 0
poundId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types")
  "v" "(##)" Nothing Nothing
fwdFormals272 :: [MstgBinder]
fwdFormals272 = [bnd scrut0Id "lifted", bnd cont0Id "lifted", bnd fail0Id "lifted"]
fwdTopBind272 :: MstgIdent -> MstgBind
fwdTopBind272 i = MstgBind (MstgBinder i [MstgRep "lifted"] (Just True))
  (MClosure "reentrant" "dont-care" [] fwdFormals272
    (MCase (MVar scrut0Id) (bnd wild0Id "lifted") (MAlgAlt aTyId)
      [MstgAlt (MDataAlt aConId) [] (MApp cont0Id [var scrut0Id])])
    Nothing Nothing)
otherTopBind272 :: MstgBind
otherTopBind272 = MstgBind (MstgBinder otherTopId [MstgRep "lifted"] (Just True))
  (MClosure "reentrant" "dont-care" [] fwdFormals272 (MCon aConId [])
    (Just [MstgRep "lifted"]) Nothing)
satFailBind272 :: MstgIdent -> Integer -> MstgBind
satFailBind272 i o = MstgBind (bnd i "lifted")
  (MClosure "reentrant" "current" [fail0Id]
    [MstgBinder (loc "void" o) [] Nothing]
    (MApp fail0Id [var poundId]) Nothing Nothing)
sat3Bind272 :: MstgBind
sat3Bind272 = MstgBind (bnd sat3Id "lifted")
  (MClosure "reentrant" "current" [fail0Id, cont0Id, ds2Id, ds4Id]
    [bnd d1Id "lifted"]
    (MCase (MVar ds4Id) (bnd wild2Id "lifted") (MAlgAlt bTyId)
      [MstgAlt (MDataAlt bConId) [bnd (loc "field" 20) "lifted"] (MApp cont0Id [var poundId])])
    Nothing Nothing)
sat1Bind272 :: MstgIdent -> [MstgArg] -> MstgBind
sat1Bind272 callee args = MstgBind (bnd sat1Id "lifted")
  (MClosure "reentrant" "current" [fail0Id, cont0Id, ds2Id]
    [bnd d0Id "lifted", bnd ds3Id "lifted", bnd ds4Id "lifted"]
    (MLet False [satFailBind272 sat2Id 1]
      (MLet False [sat3Bind272] (MApp callee args)))
    Nothing Nothing)
sat1Args272 :: [MstgArg]
sat1Args272 = [var ds3Id, var sat3Id, var sat2Id]
ptrBody272 :: MstgBind -> MstgExpr
ptrBody272 sat1 = MCase (MVar scrut0Id) (bnd ds1Id "lifted") (MAlgAlt bTyId)
  [MstgAlt (MDataAlt bConId) [bnd ds2Id "lifted"]
    (MLet False [satFailBind272 sat0Id 0]
      (MLet False [sat1] (MApp colonGtId [var ds1Id, var sat1Id, var sat0Id])))]
ptrTopBind272 :: MstgBind -> MstgBind
ptrTopBind272 = ptrTopBindIn272 barModName
ptrTopBindIn272 :: String -> MstgBind -> MstgBind
ptrTopBindIn272 owner sat1 = MstgBind (MstgBinder (topIn owner "$mPointerExpr") [MstgRep "lifted"] (Just True))
  (MClosure "reentrant" "dont-care" [] fwdFormals272 (ptrBody272 sat1)
    Nothing Nothing)
shadowSatBind272 :: MstgBind
shadowSatBind272 = MstgBind (MstgBinder emptyAssnId [MstgRep "lifted"] Nothing)
  (MThunk (MLit (NumberLit "int" "1")))
ptrShadowLet272 :: MstgBind
ptrShadowLet272 = MstgBind (MstgBinder ptrExprId [MstgRep "lifted"] (Just True))
  (MClosure "reentrant" "dont-care" [] fwdFormals272
    (MCase (MVar scrut0Id) (bnd ds1Id "lifted") (MAlgAlt bTyId)
      [MstgAlt (MDataAlt bConId) [bnd ds2Id "lifted"]
        (MLet False [shadowSatBind272]
          (MLet False [sat1Bind272 emptyAssnId sat1Args272]
            (MApp colonGtId [var ds1Id, var sat1Id, var fail0Id])))])
    Nothing Nothing)
ptrShadowFormal272 :: MstgBind
ptrShadowFormal272 = MstgBind (MstgBinder ptrExprId [MstgRep "lifted"] (Just True))
  (MClosure "reentrant" "dont-care" []
    (fwdFormals272 ++ [bnd emptyAssnId "int"])
    (MLet False [satFailBind272 sat0Id 0]
      (MLet False [sat1Bind272 emptyAssnId sat1Args272]
        (MApp colonGtId [var scrut0Id, var sat1Id, var sat0Id])))
    Nothing Nothing)
moduleA272 :: [MstgBind] -> MstgModule
moduleA272 binds = MstgModule
  { mstgUnit = unitName, mstgName = aModName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon aConId aTyId 1 0 (FieldReps [])]
  , mstgTyCons = [MstgTyCon aTyId [(aConId, 1)]]
  , mstgExternals = [], mstgItems = [MBindGroup False binds] }
moduleBar272 :: [MstgExternal] -> [MstgBind] -> MstgModule
moduleBar272 exts binds = MstgModule
  { mstgUnit = unitName, mstgName = barModName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon bConId bTyId 1 1 (FieldReps [MstgRep "lifted"])
                   , MstgDataCon aConId aTyId 1 0 (FieldReps [])]
  , mstgTyCons = [MstgTyCon bTyId [(bConId, 1)], MstgTyCon aTyId [(aConId, 1)]]
  , mstgExternals = exts, mstgItems = [MBindGroup False binds] }
aFwdBinds272 :: [MstgBind]
aFwdBinds272 = [fwdTopBind272 emptyAssnId, fwdTopBind272 colonGtId]
runJoint272 :: [LM.Manifest] -> [MstgExternal] -> [MstgBind] -> [MstgBind]
            -> Either String ([(String, BS.ByteString)], BS.ByteString)
runJoint272 mans exts aBinds barBinds = lowerProductionArchiveWith mans
  [moduleA272 aBinds
  , moduleBar272 (exts ++ [extFor emptyAssnId, extFor colonGtId]) barBinds]
emits :: Either String ([(String, BS.ByteString)], BS.ByteString) -> Bool
emits (Right (classes, jar)) =
  not (null classes) && BS.take 4 jar == BS.pack [80, 75, 3, 4]
emits (Left _) = False
uninferrable :: Either String ([(String, BS.ByteString)], BS.ByteString) -> Bool
uninferrable (Left why) = "uninferrable result reps" `isInfixOf` why
uninferrable (Right _) = False
refuses :: Either String ([(String, BS.ByteString)], BS.ByteString) -> Bool
refuses (Left _) = True
refuses (Right _) = False
refusesWith :: String -> Either String ([(String, BS.ByteString)], BS.ByteString) -> Bool
refusesWith sub (Left why) = sub `isInfixOf` why
refusesWith _ (Right _) = False
checks :: [(String, Bool)]
checks =
  [ ("R+matcher65-stamped-tail"
    , emits (runM [stamped mAppId] [extFor mAppId] [goodTail mAppId]))
  , ("+matcher65-stamped-other-name"
    , emits (runM [stamped mmXId] [extFor mmXId] [goodTail mmXId]))
  , ("R+matcher65-concrete-caller-of-matcher"
    , emits (runM [stamped mAppId] [extFor mAppId]
        [goodTail mAppId, concreteCallerBind]))
  , ("+matcher65-direct-concrete-caller"
    , emits (runM [stamped mAppId] [extFor mAppId] [directConcreteBind]))
  , ("R+matcher65-cross-module-concrete-caller"
    , emits (runCross [stamped mAppId] [extFor mAppId] [xGoodTail]
        [extForW] [xConcreteCallerBind]))
  , ("+matcher65-cross-module-caller-also-direct"
    , emits (runCross [stamped mAppId] [extFor mAppId] [xGoodTail]
        [extForW, extFor mAppId] [xConcreteCallerBind, xDirectBind]))
  , ("-matcher65-cross-module-missing-stamp"
    , uninferrable (runCross
        [manifestWith mAppId LM.KindFunction 3
          ["lifted", "lifted", "lifted"] Nothing]
        [extFor mAppId] [xGoodTail] [extForW] [xConcreteCallerBind]))
  , ("-matcher65-cross-module-wrong-provider"
    , uninferrable (runCross [stamped mAppId, unstampedZz]
        [extFor zzId] [xWrongTail]
        [extForW, extFor mAppId] [xConcreteCallerBind, xDirectBind]))
  , ("+matcher65-void-formal-callee"
    , emits (runM [stampedVoid] [extForVoid mAppId] [voidMatcherBind]))
  , ("-matcher65-unstamped-tail"
    , uninferrable (runM [unstamped mAppId] [extFor mAppId] [goodTail mAppId]))
  , ("-matcher65-concrete-caller-unstamped"
    , uninferrable (runM [unstamped mAppId] [extFor mAppId]
        [goodTail mAppId, concreteCallerBind]))
  , ("-matcher65-concrete-caller-absent-unstamped"
    , uninferrable (runM [manifestWith mAppId LM.KindFunction 3
        ["lifted", "lifted", "lifted"] Nothing] [extFor mAppId]
        [goodTail mAppId, concreteCallerBind]))
  , ("-matcher65-partial-arity"
    , refuses (runM [stamped mAppId] [extFor mAppId]
        [tailTo mAppId [var scrutId, var satCId]]))
  , ("-matcher65-wrong-arg-reps"
    , refuses (runM [manifestWith mAppId LM.KindForwardFunction 3
        ["int", "lifted", "lifted"] Nothing] [extFor mAppId] [goodTail mAppId]))
  , ("-matcher65-forged-stamp-results"
    , refuses (runM [manifestWith mAppId LM.KindForwardFunction 3
        ["lifted", "lifted", "lifted"] (Just ["lifted"])]
        [extFor mAppId] [goodTail mAppId]))
  , ("-matcher65-duplicate-stamp"
    , refuses (runM [stamped mAppId, stamped mAppId] [extFor mAppId]
        [goodTail mAppId]))
  , ("-matcher65-same-manifest-duplicate-stamp"
    , refusesWith "duplicate binding definition"
        (runM [dupStamped] [extFor mAppId] [goodTail mAppId]))
  , ("-matcher65-nonbinding-forwarder-row"
    , refusesWith "malformed forward function binding"
        (runM [nonbindingStamped] [extFor mAppId] [goodTail mAppId]))
  , ("-matcher65-shadowed-let"
    , uninferrable (runM [stamped mAppId] [extFor mAppId] [shadowLetBind]))
  , ("-matcher65-shadowed-formal"
    , uninferrable (runM [stamped mAppId] [extFor mAppId] [shadowFormalBind]))
  , ("-matcher65-shadowed-alt-field"
    , uninferrable (runM [stamped mAppId] [extFor mAppId] [shadowAltBind]))
  , ("-matcher65-shadowed-scrutinee-binder"
    , uninferrable (runM [stamped mAppId] [extFor mAppId] [shadowScrutBind]))
  , ("-matcher65-self-cycle"
    , uninferrable (runM [stamped mAppId] [extFor mAppId] [selfCycleBind]))
  , ("-matcher65-mutual-cycle"
    , uninferrable (runM [] [] [mutualA, mutualB]))
  , ("-matcher65-sibling-clash"
    , refuses (runM [stamped mAppId] [extFor mAppId]
        [siblingClashBind, goodTail mAppId]))
  , ("R+fwd272-cross-module-nested-sat1"
    , emits (runJoint272 [] [] aFwdBinds272
        [ptrTopBind272 (sat1Bind272 emptyAssnId sat1Args272)]))
  , ("+fwd272-same-module-nested-sat1"
    , emits (lowerProductionArchiveWith []
        [(moduleBar272 [] (aFwdBinds272
          ++ [ptrTopBindIn272 aModName (sat1Bind272 emptyAssnId sat1Args272)]))
          {mstgName = aModName}]))
  , ("-fwd272-nested-sat1-arity-mismatch"
    , uninferrable (runJoint272 [] [] aFwdBinds272
        [ptrTopBind272 (sat1Bind272 emptyAssnId [var ds3Id, var sat3Id])]))
  , ("-fwd272-nested-sat1-nonforwarder-sibling"
    , uninferrable (runJoint272 [] []
        (aFwdBinds272 ++ [otherTopBind272])
        [ptrTopBind272 (sat1Bind272 otherTopId sat1Args272)]))
  , ("-fwd272-nested-sat1-archived-absent"
    , uninferrable (runJoint272 [stamped archFwdId] [extFor archFwdId]
        aFwdBinds272
        [ptrTopBind272 (sat1Bind272 archFwdId sat1Args272)]))
  , ("-fwd272-nested-sat1-shadowed-let"
    , uninferrable (runJoint272 [] [] aFwdBinds272 [ptrShadowLet272]))
  , ("-fwd272-nested-sat1-shadowed-formal"
    , uninferrable (runJoint272 [] [] aFwdBinds272 [ptrShadowFormal272]))
  ]
main :: IO ()
main = do
  let failures = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) failures
  unless (null failures) exitFailure
  putStrLn ("JvmProductionMatcher65Check ok=" ++ show (length checks))
