-- SPDX-License-Identifier: Apache-2.0
-- Triad for the CalImport branch of the dead-end tail-call guard in
-- JvmProductionLower.exactCall: a saturated archive-only polymorphic
-- error import (dead_end external, archive row omits result reps)
-- may be tail-called from word/multi/void callers under the
-- deadEndReturn fault guard; every fabricated, duplicated,
-- misdeclared, shadowed or arity-mismatched hint refuses. The same
-- triad covers Err undefined/error, whose importing external is
-- @0 absent other [lifted] Nothing@ while the manifest row (arity
-- 1/2, lifted args/result) fixes saturation.
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import MstgAst
import qualified LinkMetadata as LM
import JvmProductionLower (lowerProductionArchive, lowerProductionArchiveWith, lowerProductionProgram)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

top :: String -> String -> String -> String -> MstgIdent
top u m ns n = MstgIdent (Just u) (Just m) ns n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
binder :: String -> String -> String -> String -> [String] -> MstgBinder
binder u m ns n reps = MstgBinder (top u m ns n) (map MstgRep reps) Nothing
errId, undefId, otherErrId, dId, sId, xId :: MstgIdent
errId = top "ghc-internal" "GHC.Internal.Err" "v" "error"
undefId = top "ghc-internal" "GHC.Internal.Err" "v" "undefined"
otherErrId = top "ghc-internal" "GHC.Internal.Err" "v" "errorWithoutStackTrace"
dId = loc "d" 1; sId = loc "s" 2; xId = loc "x" 3
dB, sB :: MstgBinder
dB = MstgBinder dId [MstgRep "lifted"] Nothing
sB = MstgBinder sId [MstgRep "lifted"] Nothing
var :: MstgIdent -> MstgArg
var = MVarArg
app2, app1, app3 :: MstgExpr
app2 = MApp errId [var dId, var sId]
app1 = MApp errId [var dId]
app3 = MApp errId [var dId, var sId, var dId]
undefApp1, undefApp2, otherApp1 :: MstgExpr
undefApp1 = MApp undefId [var dId]
undefApp2 = MApp undefId [var dId, var sId]
otherApp1 = MApp otherErrId [var dId]
callerBind :: String -> [String] -> MstgExpr -> MstgBind
callerBind n reps body = MstgBind (binder "main" "Main" "v" n [])
  (MClosure "reentrant" "" [] [dB, sB] body (Just (map MstgRep reps)) Nothing)
modWith :: [MstgExternal] -> [MstgBind] -> MstgModule
modWith exts binds = MstgModule
  { mstgUnit = "main", mstgName = "Main", mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = exts
  , mstgItems = [MBindGroup False binds] }
callMod :: [MstgExternal] -> [String] -> MstgExpr -> MstgModule
callMod exts reps body = modWith exts [callerBind "f" reps body]
manifestBinding :: String -> Int -> [String] -> Maybe [String] -> LM.Manifest
manifestBinding name arity argReps res = LM.Manifest
  { LM.manifestUnit = "ghc-internal"
  , LM.manifestModule = "GHC.Internal.Err"
  , LM.manifestClass = "hs/ghc-internal/GHC/Internal/Err"
  , LM.manifestBindings = [LM.Binding
      { LM.bindingId = LM.Identity
          { LM.identEntity = "binding", LM.identUnit = "ghc-internal"
          , LM.identModule = "GHC.Internal.Err", LM.identName = name
          , LM.identNs = "v", LM.identOrd = Nothing, LM.identParent = Nothing }
      , LM.bindingRefs = []
      , LM.bindingKind = LM.KindFunction, LM.bindingLabel = Just 0
      , LM.bindingArity = Just arity
      , LM.bindingArgReps = Just argReps
      , LM.bindingResultReps = res, LM.bindingBytes = Nothing
      , LM.bindingRefusal = Nothing }]
  , LM.manifestImports = [], LM.manifestStatics = []
  , LM.manifestConstructors = [], LM.manifestStaticDefs = [] }
manifestFor :: Maybe [String] -> LM.Manifest
manifestFor res = manifestBinding "error" 2 ["lifted", "lifted"] res
extFor :: Integer -> String -> Maybe [String] -> Maybe Bool -> MstgExternal
extFor arity lf reps dead =
  MstgExternal errId arity lf "other" (fmap (map MstgRep) reps) dead
goodExt :: MstgExternal
goodExt = extFor 2 "function" (Just ["lifted"]) (Just True)
-- | Exact importing-module shape for Err undefined/error: arity 0,
-- absent LF, lifted result, no dead-end key (the case53 regression).
absent0For :: MstgIdent -> MstgExternal
absent0For i = MstgExternal i 0 "absent" "other" (Just [MstgRep "lifted"]) Nothing
absent0Err, absent0Undef, absent0Other :: MstgExternal
absent0Err = absent0For errId
absent0Undef = absent0For undefId
absent0Other = absent0For otherErrId
type Out = Either String ([(String, BS.ByteString)], BS.ByteString)
runWith :: LM.Manifest -> MstgModule -> Out
runWith man m = lowerProductionArchiveWith [man] [m]
run :: Maybe [String] -> MstgModule -> Out
run res m = runWith (manifestFor res) m
runUndef :: LM.Manifest -> MstgModule -> Out
runUndef = runWith
ok :: Out -> Bool
ok (Right (classes, jar)) = not (null classes) && BS.take 4 jar == BS.pack [80, 75, 3, 4]
ok (Left _) = False
errHas :: String -> Out -> Bool
errHas needle (Left why) = needle `isInfixOf` why
errHas _ (Right _) = False
-- See Note [Oversaturated known calls]. With a known lifted result,
-- surplus arguments must go through an explicit Haskell apply frame.
-- A word result cannot be applied. Keep that refusal separate from
-- the legacy unknown-result case.
hasSurplusFrame :: Out -> Bool
hasSurplusFrame (Left _) = False
hasSurplusFrame out@(Right (classes, _)) =
  ok out && any (BS.isInfixOf (BC.pack "ghcjvm/rts/ApplyFrame") . snd) classes

shapeMsg :: String
shapeMsg = "result shape mismatch in tail call"
shadowBody :: MstgExpr
shadowBody = MLet False
  [MstgBind (MstgBinder errId [] Nothing)
     (MClosure "reentrant" "" [] [dB, sB] (MVar dId)
        (Just [MstgRep "lifted"]) Nothing)]
  app2
-- Oversaturated known calls (arity98 triad): a dictionary-only local
-- function (arity 1, lifted result) applied to its dictionary plus
-- the returned function's arguments; a same-module proven forwarder
-- top (omitted result reps) over-applied; and a word-result local
-- function over-applied (must refuse: a word cannot be applied).
localFwId :: MstgIdent
localFwId = loc "w" 9
localFwBody :: MstgExpr
localFwBody = MLet False
  [MstgBind (MstgBinder localFwId [MstgRep "lifted"] Nothing)
     (MClosure "reentrant" "current" [] [dB] (MVar dId)
        (Just [MstgRep "lifted"]) Nothing)]
  (MApp localFwId [var dId, var sId, var dId])
localFwMod :: MstgModule
localFwMod = modWith [] [callerBind "f" ["lifted"] localFwBody]
localFwWordBody :: MstgExpr
localFwWordBody = MLet False
  [MstgBind (MstgBinder localFwId [MstgRep "lifted"] Nothing)
     (MClosure "reentrant" "current" [] [xB] (MVar xId)
        (Just [MstgRep "int"]) Nothing)]
  (MApp localFwId [var dId, var sId, var dId])
localFwWordMod :: MstgModule
localFwWordMod = modWith [] [callerBind "f" ["lifted"] localFwWordBody]
-- Parameterized lexical-forwarder shape: binder reps and closure
-- result reps vary independently. Only both exactly @["lifted"]@
-- is oversaturation evidence; a single-reference-lane result
-- (@addr@/@unlifted@/@boxed@, all @ResR@), a missing binder rep, or
-- omitted closure reps must refuse.
localFwBodyFor :: [String] -> Maybe [String] -> MstgExpr
localFwBodyFor binderReps resReps = MLet False
  [MstgBind (MstgBinder localFwId (map MstgRep binderReps) Nothing)
     (MClosure "reentrant" "current" [] [dB] (MVar dId)
        (map MstgRep <$> resReps) Nothing)]
  (MApp localFwId [var dId, var sId, var dId])
localFwModFor :: [String] -> Maybe [String] -> MstgModule
localFwModFor binderReps resReps =
  modWith [] [callerBind "f" ["lifted"] (localFwBodyFor binderReps resReps)]
fwTopWordBind :: MstgBind
fwTopWordBind = MstgBind (binder "main" "Main" "v" "fw" [])
  (MClosure "reentrant" "current" [] [xB, sB] (MVar xId)
     Nothing Nothing)
topFwWordMod :: MstgModule
topFwWordMod = modWith [] [fwTopWordBind,
  callerBind "f" ["lifted"]
    (MApp (top "main" "Main" "v" "fw") [var dId, var sId, var dId])]
-- Omitted reps whose planner inference reconstructs @["lifted"]@
-- (tail returns the lifted formal @d@): inference is not declared
-- metadata, so lexical and top forms must refuse. A declared
-- @["lifted"]@ whose body provably returns an @addr@ formal is a
-- contradictory return lane and must also refuse.
fwTopOmittedBind :: MstgBind
fwTopOmittedBind = MstgBind (binder "main" "Main" "v" "fw" [])
  (MClosure "reentrant" "current" [] [dB, sB] (MVar dId)
     Nothing Nothing)
topFwOmittedMod :: MstgModule
topFwOmittedMod = modWith [] [fwTopOmittedBind,
  callerBind "f" ["lifted"]
    (MApp (top "main" "Main" "v" "fw") [var dId, var sId, var dId])]
aId :: MstgIdent
aId = loc "a" 4
aB :: MstgBinder
aB = MstgBinder aId [MstgRep "addr"] Nothing
localFwContradictBody :: MstgExpr
localFwContradictBody = MLet False
  [MstgBind (MstgBinder localFwId [MstgRep "lifted"] Nothing)
     (MClosure "reentrant" "current" [] [aB] (MVar aId)
        (Just [MstgRep "lifted"]) Nothing)]
  (MApp localFwId [var dId, var sId, var dId])
localFwContradictMod :: MstgModule
localFwContradictMod =
  modWith [] [callerBind "f" ["lifted"] localFwContradictBody]
-- Outer proved lexical evidence shadowed by an inner same-key
-- @unlifted@ declaration: the inner declaration must delete the
-- outer entry, never inherit it.
shadowFwInner :: MstgExpr
shadowFwInner = MLet False
  [MstgBind (MstgBinder localFwId [MstgRep "lifted"] Nothing)
     (MClosure "reentrant" "current" [] [dB] (MVar dId)
        (Just [MstgRep "unlifted"]) Nothing)]
  (MApp localFwId [var dId, var sId, var dId])
shadowFwOuterBody :: MstgExpr
shadowFwOuterBody = MLet False
  [MstgBind (MstgBinder localFwId [MstgRep "lifted"] Nothing)
     (MClosure "reentrant" "current" [] [dB] (MVar dId)
        (Just [MstgRep "lifted"]) Nothing)]
  shadowFwInner
shadowFwMod :: MstgModule
shadowFwMod = modWith [] [callerBind "f" ["lifted"] shadowFwOuterBody]
-- Divergent omitted-rep tops: a dead-end self-loop (its only proof
-- is seeding itself) and a direct exact-@Err@ tail (vacuous in the
-- saturated-call proof). Neither delivers a lifted result, so both
-- must refuse at the oversaturation gate.
fwTopSelfBind :: MstgBind
fwTopSelfBind = MstgBind (binder "main" "Main" "v" "fw" [])
  (MClosure "reentrant" "current" [] [dB, sB]
     (MApp (top "main" "Main" "v" "fw") [var dId, var sId])
     Nothing (Just True))
topFwSelfMod :: MstgModule
topFwSelfMod = modWith [] [fwTopSelfBind,
  callerBind "f" ["lifted"]
    (MApp (top "main" "Main" "v" "fw") [var dId, var sId, var dId])]
fwTopErrBind :: MstgBind
fwTopErrBind = MstgBind (binder "main" "Main" "v" "fw" [])
  (MClosure "reentrant" "current" [] [dB, sB] (MApp errId [var dId, var sId])
     Nothing Nothing)
topFwErrMod :: MstgModule
topFwErrMod = modWith [goodExt] [fwTopErrBind,
  callerBind "f" ["lifted"]
    (MApp (top "main" "Main" "v" "fw") [var dId, var sId, var dId])]
-- Wave139 follow-up shapes: a two-hop delivered chain (the least
-- fixed point must iterate past one hop), a mutual-cycle pair that
-- must never seed itself, a chain grounded only in a stamped
-- divergent (@Err@) seed -- the regression: on the base the seed
-- grounds the delivered set and the gate admits; a divergent seed
-- must not -- and declared-@lifted@ tops whose bodies provably
-- return a word lane (primop and literal inference contradict the
-- declaration).
delivHopA :: MstgBind
delivHopA = MstgBind (binder "main" "Main" "v" "hopA" [])
  (MClosure "reentrant" "current" [] [dB, sB] (MApp dId [var sId])
     Nothing Nothing)
delivHopB :: MstgBind
delivHopB = MstgBind (binder "main" "Main" "v" "hopB" [])
  (MClosure "reentrant" "current" [] [dB, sB]
     (MApp (top "main" "Main" "v" "hopA") [var dId, var sId])
     Nothing Nothing)
topHopMod :: MstgModule
topHopMod = modWith [] [delivHopA, delivHopB,
  callerBind "f" ["lifted"]
    (MApp (top "main" "Main" "v" "hopB") [var dId, var sId, var dId])]
cycTopA, cycTopB :: MstgBind
cycTopA = MstgBind (binder "main" "Main" "v" "cycA" [])
  (MClosure "reentrant" "current" [] [dB, sB]
     (MApp (top "main" "Main" "v" "cycB") [var dId, var sId])
     Nothing (Just True))
cycTopB = MstgBind (binder "main" "Main" "v" "cycB" [])
  (MClosure "reentrant" "current" [] [dB, sB]
     (MApp (top "main" "Main" "v" "cycA") [var dId, var sId])
     Nothing (Just True))
topCycMod :: MstgModule
topCycMod = modWith [] [cycTopA, cycTopB,
  callerBind "f" ["lifted"]
    (MApp (top "main" "Main" "v" "cycA") [var dId, var sId, var dId])]
fwSeedErrBind :: MstgBind
fwSeedErrBind = MstgBind (binder "main" "Main" "v" "fw" [])
  (MClosure "reentrant" "current" [] [dB, sB] (MApp errId [var dId, var sId])
     Nothing Nothing)
seedErrMod :: MstgModule
seedErrMod = modWith [extFor 2 "function" Nothing Nothing]
  [fwSeedErrBind,
   callerBind "f" ["lifted"]
     (MApp (top "main" "Main" "v" "fw") [var dId, var sId, var dId])]
-- See Note [Operation result annotations on oversaturated calls].
-- Handle.Text.lvl14_sat passes void# after the three lifted arguments
-- of Exception.throw. No result annotation on the closure itself.
operationTailMod :: String -> Bool -> MstgModule
operationTailMod rep viaCase = modWith [] [caller, callee]
  where
    arg = MstgBinder (loc "payload" 33) [MstgRep "lifted"] Nothing
    state = top "ghc-internal" "GHC.Internal.Prim" "v" "void#"
    target = top "main" "Main" "v" "send"
    caller = callerBind "use" ["lifted"]
      (MApp target [var dId, var sId, var dId, var state])
    callee = MstgBind (MstgBinder target [MstgRep "lifted"] Nothing)
      (MClosure "reentrant" "current" [] [dB, sB, arg] body Nothing (Just True))
    raise = MOp (MPrimOp "raise#") [var sId] [MstgRep rep] Nothing
    body
      | viaCase = MCase (MVar dId) (MstgBinder (loc "forced" 34)
                    [MstgRep "lifted"] Nothing) MPolyAlt [MstgAlt MDefaultAlt [] raise]
      | otherwise = raise

fwWordPrimBind :: MstgBind
fwWordPrimBind = MstgBind (binder "main" "Main" "v" "fw" [])
  (MClosure "reentrant" "current" [] [xB]
     (MOp (MPrimOp "+#") [var xId, var xId] [MstgRep "int"] Nothing)
     (Just [MstgRep "lifted"]) Nothing)
-- The caller precedes @fw@ so emission reaches the oversaturation
-- gate in the caller before @fw@'s own definition lowering refuses
-- its contradictory primop body; the test asserts the exact gate
-- message, never the definition-lowering refusal.
topWordPrimMod :: MstgModule
topWordPrimMod = modWith []
  [callerBind "f" ["lifted"]
     (MApp (top "main" "Main" "v" "fw") [var xId, var xId]),
   fwWordPrimBind]
fwIntLitBind :: MstgBind
fwIntLitBind = MstgBind (binder "main" "Main" "v" "fw" [])
  (MClosure "reentrant" "current" [] [xB]
     (MLit (NumberLit "int" "3"))
     (Just [MstgRep "lifted"]) Nothing)
-- Caller-first ordering, as for 'topWordPrimMod': the gate in the
-- caller must surface before @fw@'s literal definition lowering.
topIntLitMod :: MstgModule
topIntLitMod = modWith []
  [callerBind "f" ["lifted"]
     (MApp (top "main" "Main" "v" "fw") [var xId, var xId]),
   fwIntLitBind]
-- A recursive-group inner declaration shadowing a proved outer
-- lexical entry must not inherit its oversaturation evidence.
recShadowInner :: MstgExpr
recShadowInner = MLet True
  [MstgBind (MstgBinder localFwId [MstgRep "lifted"] Nothing)
     (MClosure "reentrant" "current" [] [dB] (MVar dId)
        (Just [MstgRep "unlifted"]) Nothing)]
  (MApp localFwId [var dId, var sId, var dId])
recShadowOuterBody :: MstgExpr
recShadowOuterBody = MLet False
  [MstgBind (MstgBinder localFwId [MstgRep "lifted"] Nothing)
     (MClosure "reentrant" "current" [] [dB] (MVar dId)
        (Just [MstgRep "lifted"]) Nothing)]
  recShadowInner
recShadowMod :: MstgModule
recShadowMod = modWith [] [callerBind "f" ["lifted"] recShadowOuterBody]
-- Capturing PAP shapes: a slot-bound local (arity 1) capturing
-- the caller's lifted formal @d@ and forwarding through it.
-- Declared-@lifted@ records proved evidence; omitted closure
-- reps plan @ResForward@ and record proved evidence only on
-- the strict re-proof (regression: on the pre-fix base both
-- omitted-rep forms refused at the local gate even though the
-- generic higher-order apply admitted them before the gate).
papCapBodyFor :: [String] -> Maybe [String] -> MstgExpr
papCapBodyFor binderReps resReps = MLet False
  [MstgBind (MstgBinder localFwId (map MstgRep binderReps) Nothing)
     (MClosure "reentrant" "current" [dId] [sB] (MApp dId [var sId])
        (map MstgRep <$> resReps) Nothing)]
  (MApp localFwId [var dId, var sId, var dId])
papCapModFor :: [String] -> Maybe [String] -> MstgModule
papCapModFor br rr = modWith [] [callerBind "f" ["lifted"] (papCapBodyFor br rr)]
-- Recursive-worker @ResForward@ shape: the same capture and
-- forward body in a recursive group, omitted reps, empty
-- binder reps.
recPapFwdBody :: MstgExpr
recPapFwdBody = MLet True
  [MstgBind (MstgBinder localFwId [] Nothing)
     (MClosure "reentrant" "current" [dId] [sB] (MApp dId [var sId])
        Nothing Nothing)]
  (MApp localFwId [var dId, var sId, var dId])
recPapFwdMod :: MstgModule
recPapFwdMod = modWith [] [callerBind "f" ["lifted"] recPapFwdBody]
-- Divergent chain: the PAP forwards through a same-run top
-- whose own tail is the exact-@Err@ dead end. The top plans
-- @ResForward@ (non-strict proof) but is never delivered, so
-- the strict local re-proof must not resurrect it.
papErrChainBody :: MstgExpr
papErrChainBody = MLet False
  [MstgBind (MstgBinder localFwId [MstgRep "lifted"] Nothing)
     (MClosure "reentrant" "current" [dId] [sB]
        (MApp (top "main" "Main" "v" "fw") [var sId, var dId])
        Nothing Nothing)]
  (MApp localFwId [var dId, var sId, var dId])
papErrChainMod :: MstgModule
papErrChainMod = modWith [goodExt] [fwTopErrBind,
  callerBind "f" ["lifted"] papErrChainBody]
-- Mutual recursive PAP cycle: neither member forwards through
-- any pre-bind evidence, so no proof may seed itself.
cycPapAId, cycPapBId :: MstgIdent
cycPapAId = loc "ca" 12
cycPapBId = loc "cb" 13
cycPapBody :: MstgExpr
cycPapBody = MLet True
  [ MstgBind (MstgBinder cycPapAId [MstgRep "lifted"] Nothing)
      (MClosure "reentrant" "current" [dId, cycPapBId] [sB]
         (MApp cycPapBId [var sId]) Nothing Nothing)
  , MstgBind (MstgBinder cycPapBId [MstgRep "lifted"] Nothing)
      (MClosure "reentrant" "current" [dId, cycPapAId] [sB]
         (MApp cycPapAId [var sId]) Nothing Nothing) ]
  (MApp cycPapAId [var dId, var sId, var dId])
cycPapMod :: MstgModule
cycPapMod = modWith [] [callerBind "f" ["lifted"] cycPapBody]
-- Outer proved capturing PAP shadowed by an inner same-key
-- capturing PAP: an inner @unlifted@ declaration must refuse
-- on its own (deleted) evidence; an inner strictly-forwarding
-- omitted-rep declaration must admit on its own proof.
papOuterBind :: MstgBind
papOuterBind = MstgBind (MstgBinder localFwId [MstgRep "lifted"] Nothing)
  (MClosure "reentrant" "current" [dId] [sB] (MApp dId [var sId])
     (Just [MstgRep "lifted"]) Nothing)
papShadowInnerFor :: [String] -> Maybe [String] -> MstgExpr
papShadowInnerFor br rr = MLet False
  [MstgBind (MstgBinder localFwId (map MstgRep br) Nothing)
     (MClosure "reentrant" "current" [dId] [sB] (MApp dId [var sId])
        (map MstgRep <$> rr) Nothing)]
  (MApp localFwId [var dId, var sId, var dId])
papShadowMod :: MstgModule
papShadowMod = modWith [] [callerBind "f" ["lifted"]
  (MLet False [papOuterBind] (papShadowInnerFor ["lifted"] (Just ["unlifted"])))]
papReshadowFwdMod :: MstgModule
papReshadowFwdMod = modWith [] [callerBind "f" ["lifted"]
  (MLet False [papOuterBind] (papShadowInnerFor ["lifted"] Nothing))]
-- A capturing forwarder (with omitted reps so the proof is required)
-- @outerForwarder@ shares its exact key with an inner recursive-group
-- binder. Inside the group that key denotes the group slot, so the
-- outer proof must not seed the inner member's planner forward or
-- its strict re-proof: a member forwarding to itself, or to a
-- sibling binder carrying the outer key, delivers nothing proven.
-- Regression: on the pre-fix base both shapes planned @ResForward@
-- and recorded proved evidence from the outer bind, admitting the
-- oversaturated call below past the gate.
outerForwarder :: MstgBind
outerForwarder = MstgBind (MstgBinder localFwId [] Nothing)
  (MClosure "reentrant" "current" [dId] [sB] (MApp dId [var sId])
     Nothing Nothing)
recLeakSelfBind :: MstgBind
recLeakSelfBind = MstgBind (MstgBinder localFwId [] Nothing)
  (MClosure "reentrant" "current" [dId, localFwId] [sB]
     (MApp localFwId [var sId]) Nothing Nothing)
recLeakSelfMod :: MstgModule
recLeakSelfMod = modWith [] [callerBind "f" ["lifted"]
  (MLet False [outerForwarder]
     (MLet True [recLeakSelfBind]
        (MApp localFwId [var dId, var sId, var dId])))]
recLeakSibBId :: MstgIdent
recLeakSibBId = loc "lb" 14
recLeakSibBind :: MstgBind
recLeakSibBind = MstgBind (MstgBinder recLeakSibBId [] Nothing)
  (MClosure "reentrant" "current" [dId, localFwId] [sB]
     (MApp localFwId [var sId]) Nothing Nothing)
recLeakSibAMod :: MstgModule
recLeakSibAMod = modWith [] [callerBind "f" ["lifted"]
  (MLet False [outerForwarder]
     (MLet True
        [recLeakSelfBind, recLeakSibBind]
        (MApp recLeakSibBId [var dId, var sId, var dId])))]
-- Positive control: an inner recursive binder shadowing the outer
-- key still admits when its own body forwards to the genuine
-- captured formal @d@, on its own strict proof.
recReshadowFwdMod :: MstgModule
recReshadowFwdMod = modWith [] [callerBind "f" ["lifted"]
  (MLet False [outerForwarder]
     (MLet True
        [MstgBind (MstgBinder localFwId [] Nothing)
           (MClosure "reentrant" "current" [dId] [sB] (MApp dId [var sId])
              Nothing Nothing)]
        (MApp localFwId [var dId, var sId, var dId])))]
-- Worker-body gate: @p@ is a capturing PAP (arity 1, captures
-- @d@); @w@ captures @p@ and its body oversaturates @p@.
-- Inside @w@'s generated worker @p@ is a captured formal, so
-- only carried known-bind evidence can gate that call
-- (regression: on the pre-fix base the worker environment
-- started empty and the @unlifted@ form escaped the gate).
workerPapPId, workerPapWId :: MstgIdent
workerPapPId = loc "p" 11
workerPapWId = loc "u" 10
workerPapPBindFor :: [String] -> MstgBind
workerPapPBindFor res = MstgBind (MstgBinder workerPapPId [MstgRep "lifted"] Nothing)
  (MClosure "reentrant" "current" [dId] [sB] (MApp dId [var sId])
     (Just (map MstgRep res)) Nothing)
workerPapWBind :: MstgBind
workerPapWBind = MstgBind (MstgBinder workerPapWId [MstgRep "lifted"] Nothing)
  (MClosure "reentrant" "current" [workerPapPId, dId] [sB]
     (MApp workerPapPId [var dId, var sId, var dId])
     (Just [MstgRep "lifted"]) Nothing)
workerPapModFor :: [String] -> MstgModule
workerPapModFor res = modWith [] [callerBind "f" ["lifted"]
  (MLet False [workerPapPBindFor res, workerPapWBind] (MVar dId))]
recWorkerPapModFor :: [String] -> MstgModule
recWorkerPapModFor res = modWith [] [callerBind "f" ["lifted"]
  (MLet False [workerPapPBindFor res]
     (MLet True [workerPapWBind] (MVar dId)))]
joinWorkerPapModFor :: [String] -> MstgModule
joinWorkerPapModFor res = modWith [] [callerBind "f" ["lifted"]
  (MLet False [workerPapPBindFor res]
     (MLetNoEscape False
        [MstgBind (MstgBinder workerPapWId [MstgRep "lifted"] Nothing)
           (MClosure "jumped-to" "current" [workerPapPId, dId] [sB]
              (MApp workerPapPId [var dId, var sId, var dId])
              (Just [MstgRep "lifted"]) Nothing)]
        (MVar dId)))]
fwTopBind :: MstgBind
fwTopBind = MstgBind (binder "main" "Main" "v" "fw" [])
  (MClosure "reentrant" "current" [] [dB, sB] (MApp dId [var sId])
     Nothing Nothing)
topFwMod :: MstgModule
topFwMod = modWith [] [fwTopBind,
  callerBind "f" ["lifted"]
    (MApp (top "main" "Main" "v" "fw") [var dId, var sId, var dId])]
-- Strict-mode recursion through a nested let group (wave186): the
-- parent top @fw@ (omitted reps) forwards only through an inner
-- @g@. In strict mode the inner recursive fixed point must carry
-- the mode: a merely divergent @g@ (exact-@Err@ tail here; the
-- same group proof also laundered dead-end self-seeds, wired
-- errors and divergent CAF tails) must not deliver @fw@, a
-- genuine delivered @g@ must, an inner @g@ shadowing an outer
-- proved @g@ must not inherit it, and the non-recursive alias
-- path keeps its own strict check. Regression: on the pre-fix
-- base @forwardingGroupS@ governed the recursive branch in both
-- modes, so the @Err@ shapes below admitted the oversaturated
-- parent call. Non-strict planning is unaffected: the saturated
-- parent call still lowers.
nestGId :: MstgIdent
nestGId = loc "g" 21
nestGBind :: MstgExpr -> MstgBind
nestGBind body = MstgBind (MstgBinder nestGId [MstgRep "lifted"] Nothing)
  (MClosure "reentrant" "current" [] [dB, sB] body Nothing Nothing)
nestFwBind :: MstgExpr -> MstgBind
nestFwBind body = MstgBind (binder "main" "Main" "v" "fw" [])
  (MClosure "reentrant" "current" [] [dB, sB] body Nothing Nothing)
nestFwMod :: [MstgExternal] -> MstgExpr -> MstgModule
nestFwMod exts body = modWith exts [nestFwBind body,
  callerBind "f" ["lifted"]
    (MApp (top "main" "Main" "v" "fw") [var dId, var sId, var dId])]
nestTail :: MstgExpr
nestTail = MApp nestGId [var dId, var sId]
nestGenuineBody, nestErrBody, nestNoEscapeBody, nestShadowBody,
  nestNonRecBody, nestNonRecErrBody :: MstgExpr
nestGenuineBody = MLet True [nestGBind (MApp dId [var sId])] nestTail
nestErrBody = MLet True [nestGBind app2] nestTail
nestNoEscapeBody = MLetNoEscape True [nestGBind app2] nestTail
nestShadowBody = MLet False [nestGBind (MApp dId [var sId])]
  (MLet True [nestGBind app2] nestTail)
nestNonRecBody = MLet False [nestGBind (MApp dId [var sId])] nestTail
nestNonRecErrBody = MLet False [nestGBind app2] nestTail
nestSatMod :: MstgModule
nestSatMod = modWith [goodExt] [nestFwBind nestErrBody,
  callerBind "f" ["lifted"]
    (MApp (top "main" "Main" "v" "fw") [var dId, var sId])]
-- Archive-stamped forward variant of 'manifestBinding': forward
-- kind, omitted result reps (the @$!@ boot-archive shape).
manifestForwardFor :: String -> Int -> [String] -> LM.Manifest
manifestForwardFor name arity argReps =
  let m = manifestBinding name arity argReps Nothing
  in m { LM.manifestBindings =
           map (\b -> b { LM.bindingKind = LM.KindForwardFunction })
             (LM.manifestBindings m) }
-- A same-run sibling carrying the stamped identity must defeat the
-- stamp (no sibling by key), fail-closed.
errSiblingBind :: MstgBind
errSiblingBind = MstgBind (binder "ghc-internal" "GHC.Internal.Err" "v" "error" [])
  (MClosure "reentrant" "current" [] [dB, sB] (MVar dId)
     (Just [MstgRep "lifted"]) Nothing)
stampedSiblingMod :: MstgModule
stampedSiblingMod = modWith [extFor 2 "function" Nothing Nothing]
  [errSiblingBind, callerBind "f" ["lifted"] app3]
-- Linked-sibling regression (existing linkedDeadEnd path, cf.
-- JvmProductionDeadendproofCheck): cross-module dead-end callee
-- tail-called from a word caller with no archive.
libId, mainId :: String
libId = "ImportproofLib"; mainId = "ImportproofMain"
topFor :: String -> String -> MstgIdent
topFor m n = MstgIdent (Just "main") (Just m) "v" n Nothing Nothing
xB :: MstgBinder
xB = MstgBinder xId [MstgRep "int"] Nothing
boomX :: MstgBind
boomX = MstgBind (MstgBinder (topFor libId "boomx") [] Nothing)
  (MClosure "reentrant" "current" [] [dB, sB]
     (MApp (topFor libId "boomx") [var dId, var sId])
     (Just [MstgRep "lifted"]) (Just True))
copyX :: MstgBind
copyX = MstgBind (MstgBinder (topFor mainId "copyx") [] Nothing)
  (MClosure "reentrant" "current" [] [dB, sB]
     (MApp (topFor libId "boomx") [var dId, var sId])
     (Just [MstgRep "int"]) Nothing)
entryBind :: MstgBind
entryBind = MstgBind (MstgBinder (topFor mainId "entry") [] Nothing)
  (MClosure "reentrant" "current" [] [xB]
     (MOp (MPrimOp "+#") [var xId, MLitArg (NumberLit "int" "1")]
        [MstgRep "int"] Nothing)
     (Just [MstgRep "int"]) Nothing)
libMod, mainMod :: MstgModule
libMod = (modWith [] [boomX]) { mstgName = libId }
mainMod = (modWith [] [copyX, entryBind]) { mstgName = mainId }
-- Cross-owner delivered chain: the defining (@ImportproofLib@)
-- owner's two-hop forwarder oversaturated from the other module.
-- Admission must key on the defining owner's precomputed delivered
-- set, never the caller's.
libHopA, libHopB :: MstgBind
libHopA = MstgBind (MstgBinder (topFor libId "hopA") [] Nothing)
  (MClosure "reentrant" "current" [] [dB, sB] (MApp dId [var sId])
     Nothing Nothing)
libHopB = MstgBind (MstgBinder (topFor libId "hopB") [] Nothing)
  (MClosure "reentrant" "current" [] [dB, sB]
     (MApp (topFor libId "hopA") [var dId, var sId])
     Nothing Nothing)
libHopMod :: MstgModule
libHopMod = (modWith [] [libHopA, libHopB]) { mstgName = libId }
mainHopEntry :: MstgBind
mainHopEntry = MstgBind (MstgBinder (topFor mainId "entry") [] Nothing)
  (MClosure "reentrant" "current" [] [dB, sB]
     (MApp (topFor libId "hopB") [var dId, var sId, var dId])
     (Just [MstgRep "lifted"]) Nothing)
mainHopMod :: MstgModule
mainHopMod = (modWith [] [mainHopEntry]) { mstgName = mainId }
linkedProg :: Either String a -> Bool
linkedProg = either (const False) (const True)
checks :: [(String, Bool)]
checks =
  [ ("R+word-import-deadend", ok (run Nothing (callMod [goodExt] ["int"] app2)))
  , ("+void-import-deadend", ok (run Nothing (callMod [goodExt] [] app2)))
  , ("+multi-import-deadend", ok (run Nothing (callMod [goodExt] ["int", "int"] app2)))
  , ("+agree-reps-import", ok (run (Just ["lifted"]) (callMod [goodExt] ["int"] app2)))
  , ("+exact-shape-control", ok (run (Just ["lifted"]) (callMod [goodExt] ["lifted"] app2)))
  , ("+linked-sibling-regression",
      linkedProg (lowerProductionProgram [libMod, mainMod] (mainId ++ ".entry")))
  , ("-missing-external-reps", errHas shapeMsg (run Nothing
      (callMod [extFor 2 "function" Nothing (Just True)] ["int"] app2)))
  , ("-malformed-external-details", errHas shapeMsg (run Nothing
      (callMod [MstgExternal errId 2 "function" "constructor"
        (Just [MstgRep "lifted"]) (Just True)] ["int"] app2)))
  , ("-unknown-archive-unboxed-external", errHas shapeMsg (run Nothing
      (callMod [extFor 2 "function" (Just ["word"]) (Just True)] ["int"] app2)))
  , ("-absent-marker", errHas shapeMsg (run Nothing (callMod [extFor 2 "function" (Just ["lifted"]) Nothing] ["int"] app2)))
  , ("-false-marker", errHas shapeMsg (run Nothing (callMod [extFor 2 "function" (Just ["lifted"]) (Just False)] ["int"] app2)))
  , ("-duplicate-external", errHas shapeMsg (run Nothing (callMod [goodExt, goodExt] ["int"] app2)))
  , ("-thunk-lf", errHas shapeMsg (run Nothing (callMod [extFor 2 "thunk" (Just ["lifted"]) (Just True)] ["int"] app2)))
  , ("-external-arity-mismatch", errHas shapeMsg (run Nothing (callMod [extFor 3 "function" (Just ["lifted"]) (Just True)] ["int"] app2)))
  , ("-reps-conflict", errHas shapeMsg (run (Just ["int"]) (callMod [goodExt] ["int", "int"] app2)))
  , ("-unknown-external", errHas shapeMsg (run Nothing (callMod [] ["int"] app2)))
  , ("-partial-application", errHas "underapplied call" (run Nothing (callMod [goodExt] ["int"] app1)))
  , ("-oversaturated", errHas "arity mismatch calling" (run Nothing (callMod [goodExt] ["int"] app3)))
  , ("-shadowed-local", not (ok (run Nothing (callMod [goodExt] ["int"] shadowBody))))
  -- Err undefined/error absent0 triad (case53): manifest row fixes
  -- saturation (error arity 2, undefined arity 1, all lifted).
  , ("R+err-absent0-word", ok (run (Just ["lifted"]) (callMod [absent0Err] ["int"] app2)))
  , ("+err-absent0-void", ok (run (Just ["lifted"]) (callMod [absent0Err] [] app2)))
  , ("+err-absent0-multi", ok (run (Just ["lifted"]) (callMod [absent0Err] ["int", "int"] app2)))
  , ("+undef-absent0-word", ok (runUndef (manifestBinding "undefined" 1 ["lifted"] (Just ["lifted"])) (callMod [absent0Undef] ["int"] undefApp1)))
  , ("+undef-absent0-void", ok (runUndef (manifestBinding "undefined" 1 ["lifted"] (Just ["lifted"])) (callMod [absent0Undef] [] undefApp1)))
  , ("-err-absent1-spoofed-arity", errHas shapeMsg (run (Just ["lifted"]) (callMod [extFor 1 "absent" (Just ["lifted"]) Nothing] ["int"] app2)))
  , ("-err-absent0-word-reps", errHas shapeMsg (run (Just ["lifted"]) (callMod [extFor 0 "absent" (Just ["word"]) Nothing] ["int"] app2)))
  , ("-err-absent0-function-lf", errHas shapeMsg (run (Just ["lifted"]) (callMod [extFor 0 "function" (Just ["lifted"]) Nothing] ["int"] app2)))
  , ("-err-absent0-duplicate", errHas shapeMsg (run (Just ["lifted"]) (callMod [absent0Err, absent0Err] ["int"] app2)))
  , ("-err-absent0-res-conflict", errHas shapeMsg (run (Just ["int"]) (callMod [absent0Err] ["int", "int"] app2)))
  , ("-err-absent0-row-arity3", errHas "underapplied call" (runWith (manifestBinding "error" 3 ["lifted", "lifted", "lifted"] (Just ["lifted"])) (callMod [absent0Err] ["int"] app2)))
  , ("-err-absent0-partial", errHas "underapplied call" (run (Just ["lifted"]) (callMod [absent0Err] ["int"] app1)))
  , ("+err-absent0-surplus-frame", hasSurplusFrame
      (run (Just ["lifted"]) (callMod [absent0Err] ["int"] app3)))
  , ("-err-absent0-oversaturated-word", errHas "arity mismatch calling"
      (run (Just ["int"]) (callMod [absent0Err] ["int"] app3)))
  , ("-undef-absent0-row-arity2", errHas shapeMsg (runUndef (manifestBinding "undefined" 2 ["lifted", "lifted"] (Just ["lifted"])) (callMod [absent0Undef] ["int"] undefApp2)))
  , ("-other-err-absent0-name", errHas shapeMsg (runWith (manifestBinding "errorWithoutStackTrace" 1 ["lifted"] (Just ["lifted"])) (callMod [absent0Other] ["int"] otherApp1)))
  , ("-err-absent0-shadowed", not (ok (run (Just ["lifted"]) (callMod [absent0Err] ["int"] shadowBody))))
  -- Arity98 triad: oversaturated known calls whose callee result is
  -- a proven forwarder or a lexical lifted-result function (the
  -- T20584b dictionary-only local, the T16646 dictionary forwarder
  -- top and the T9646 @$!@ stamped import shapes). Surplus arguments
  -- ride explicit apply frames; word results and sibling-defeated
  -- stamps still refuse.
  , ("R+local-lfun-oversaturated", hasSurplusFrame (run Nothing localFwMod))
  , ("+top-forwarder-oversaturated", hasSurplusFrame (run Nothing topFwMod))
  , ("+stamped-forward-import-oversaturated", hasSurplusFrame
      (runWith (manifestForwardFor "error" 2 ["lifted", "lifted"])
        (callMod [extFor 2 "function" Nothing Nothing] ["lifted"] app3)))
  , ("-local-lfun-word-oversaturated", errHas "arity mismatch calling"
      (run Nothing localFwWordMod))
  , ("-stamped-forward-sibling", errHas "conflicts with precompiled archive"
      (runWith (manifestForwardFor "error" 2 ["lifted", "lifted"]) stampedSiblingMod))
  -- Lexical @ResR@ is a lane shape, not lifted evidence: the other
  -- reference-lane result reps, a missing binder rep, and omitted
  -- closure reps all refuse at the same gate.
  , ("-local-lfun-unlifted-oversaturated", errHas "arity mismatch calling"
      (run Nothing (localFwModFor ["lifted"] (Just ["unlifted"]))))
  , ("-local-lfun-addr-oversaturated", errHas "arity mismatch calling"
      (run Nothing (localFwModFor ["lifted"] (Just ["addr"]))))
  , ("-local-lfun-boxed-oversaturated", errHas "arity mismatch calling"
      (run Nothing (localFwModFor ["lifted"] (Just ["boxed"]))))
  , ("-local-lfun-missing-binder-rep-oversaturated", errHas "arity mismatch calling"
      (run Nothing (localFwModFor [] (Just ["lifted"]))))
  , ("-local-lfun-omitted-rep-oversaturated", errHas "arity mismatch calling"
      (run Nothing (localFwModFor ["lifted"] Nothing)))
  -- Omitted-rep non-forwarders: a top whose inferred result is a
  -- word, and an unstamped import row with absent result reps.
  , ("-top-omitted-word-oversaturated", errHas "arity mismatch calling"
      (run Nothing topFwWordMod))
  , ("-unstamped-import-omitted-rep-oversaturated", errHas "arity mismatch calling"
      (runWith (manifestBinding "error" 2 ["lifted", "lifted"] Nothing)
        (callMod [extFor 2 "function" Nothing Nothing] ["lifted"] app3)))
  -- Omitted reps are not declared metadata: planner inference from
  -- a lifted formal tail ('localFwModFor ["lifted"] Nothing', the
  -- 587bb15d6 regression, and 'topFwOmittedMod') must not admit, in
  -- lexical or top form. Declared @lifted@ with a provably @addr@
  -- return lane contradicts itself, and an outer proved lexical
  -- entry shadowed by an inner @unlifted@ declaration must not be
  -- inherited through the shadow.
  , ("-top-omitted-inferred-lifted-oversaturated", errHas "arity mismatch calling"
      (run Nothing topFwOmittedMod))
  , ("-local-lfun-contradictory-addr-return-oversaturated", errHas "arity mismatch calling"
      (run Nothing localFwContradictMod))
  , ("-local-lfun-shadowed-proved-oversaturated", errHas "arity mismatch calling"
      (run Nothing shadowFwMod))
  -- Divergent omitted-rep tops deliver no lifted result: the
  -- dead-end self-loop's only proof is seeding itself, and the
  -- exact-@Err@ tail is divergence-vacuous. Both refuse here even
  -- though the saturated-call proof admits them downstream.
  , ("-top-deadend-selfloop-oversaturated", errHas "arity mismatch calling"
      (run Nothing topFwSelfMod))
  , ("-top-err-divergent-oversaturated", errHas "arity mismatch calling"
      (run Nothing topFwErrMod))
  -- Wave139: the delivered fixed point is computed once per owner
  -- in 'mkCtx' and consulted only by genuinely oversaturated calls;
  -- it must still iterate past one hop, key on the defining owner,
  -- refuse self-seeding cycles, and refuse chains grounded only in
  -- a stamped divergent seed (regression: admitted on the base).
  , ("R+top-two-hop-delivered-oversaturated", hasSurplusFrame (run Nothing topHopMod))
  -- Multi-module archive API: 'lowerProductionProgram' would
  -- demand a real @Int# -> Int#@ harness entry, but the cross-owner
  -- call site under test is 'mainHopEntry' itself (lifted result),
  -- so the archive path (no entry contract) is the honest harness.
  , ("+cross-owner-two-hop-oversaturated",
      linkedProg (lowerProductionArchive [libHopMod, mainHopMod]))
  , ("-seeded-divergent-chain-oversaturated", errHas "arity mismatch calling"
      (runWith (manifestForwardFor "error" 2 ["lifted", "lifted"]) seedErrMod))
  , ("-top-mutual-cycle-oversaturated", not (ok (run Nothing topCycMod)))
  , ("R-handle-text-throw-state-token", hasSurplusFrame
      (run Nothing (operationTailMod "lifted" True)))
  , ("+explicit-operation-without-closure-result", hasSurplusFrame
      (run Nothing (operationTailMod "lifted" False)))
  , ("-word-operation-without-closure-result", errHas "arity mismatch calling"
      (run Nothing (operationTailMod "int" True)))
  , ("-top-word-primop-contradiction-oversaturated", errHas "arity mismatch calling"
      (run Nothing topWordPrimMod))
  -- A literal requires the boot Int constructor before code emission.
  -- Exercise both that refusal with the Err-only archive and the
  -- surplus-call gate with the complete built-in constructor table.
  , ("-top-int-literal-incomplete-archive", errHas "boot constructor not in precompiled archive"
      (run Nothing topIntLitMod))
  , ("-top-int-literal-contradiction-oversaturated", errHas "arity mismatch calling"
      (lowerProductionArchive [topIntLitMod]))
  , ("-local-lfun-rec-shadowed-proved-oversaturated", errHas "arity mismatch calling"
      (run Nothing recShadowMod))
  -- Wave159 findings 1-3: capturing PAPs and recursive workers
  -- planned @ResForward@ with omitted reps admit oversaturated
  -- calls only on the strict re-proof; declared-@lifted@ PAPs
  -- admit on declared evidence; divergent-top chains, mutual
  -- cycles and shadowed-outer evidence still refuse. Inside a
  -- generated worker body the gate applies through carried
  -- capture evidence in PAP, recursive-worker and join-worker
  -- shapes alike.
  , ("+capturing-pap-declared-lifted-oversaturated",
      hasSurplusFrame (run Nothing (papCapModFor ["lifted"] (Just ["lifted"]))))
  , ("R+capturing-pap-forwarder-oversaturated",
      hasSurplusFrame (run Nothing (papCapModFor ["lifted"] Nothing)))
  , ("+recursive-pap-forwarder-oversaturated",
      hasSurplusFrame (run Nothing recPapFwdMod))
  , ("-capturing-pap-divergent-top-chain-oversaturated",
      errHas "arity mismatch calling" (run Nothing papErrChainMod))
  , ("-capturing-pap-mutual-cycle-oversaturated", not (ok (run Nothing cycPapMod)))
  , ("-capturing-pap-shadowed-proved-oversaturated",
      errHas "arity mismatch calling" (run Nothing papShadowMod))
  , ("+capturing-pap-reshadow-forwarder-oversaturated",
      hasSurplusFrame (run Nothing papReshadowFwdMod))
  -- Wave165: an outer proved local sharing the exact key of a
  -- recursive-group binder (self, or a sibling) must not leak its
  -- forward/strict evidence into the group; a genuine recursive
  -- forwarder through a captured formal still admits.
  , ("-rec-self-shadow-outer-proved-oversaturated",
      not (ok (run Nothing recLeakSelfMod)))
  , ("-rec-sibling-shadow-outer-proved-oversaturated",
      not (ok (run Nothing recLeakSibAMod)))
  , ("+rec-reshadow-genuine-forwarder-oversaturated",
      hasSurplusFrame (run Nothing recReshadowFwdMod))
  , ("+worker-captured-pap-proved-oversaturated",
      hasSurplusFrame (run Nothing (workerPapModFor ["lifted"])))
  , ("-worker-captured-pap-unproved-oversaturated",
      errHas "arity mismatch calling" (run Nothing (workerPapModFor ["unlifted"])))
  , ("-recursive-worker-captured-pap-unproved-oversaturated",
      errHas "arity mismatch calling" (run Nothing (recWorkerPapModFor ["unlifted"])))
  , ("-join-worker-captured-pap-unproved-oversaturated",
      errHas "arity mismatch calling" (run Nothing (joinWorkerPapModFor ["unlifted"])))
  -- Wave186 strict recursion: a nested recursive group inside the
  -- parent body must carry strict mode through its fixed point.
  -- Divergent inner @g@ (letrec, let-no-escape rec, and inner
  -- shadowing an outer proved @g@) delivers nothing, so the
  -- oversaturated parent call refuses; a genuine delivered inner
  -- @g@ and the non-recursive genuine alias admit; non-strict
  -- planning keeps the saturated parent call.
  , ("R-nested-letrec-err-parent-oversaturated",
      errHas "arity mismatch calling" (run Nothing (nestFwMod [goodExt] nestErrBody)))
  , ("R-nested-letnoescape-err-parent-oversaturated",
      errHas "arity mismatch calling" (run Nothing (nestFwMod [goodExt] nestNoEscapeBody)))
  , ("-nested-rec-shadow-err-parent-oversaturated",
      errHas "arity mismatch calling" (run Nothing (nestFwMod [goodExt] nestShadowBody)))
  , ("+nested-letrec-delivered-parent-oversaturated",
      hasSurplusFrame (run Nothing (nestFwMod [] nestGenuineBody)))
  , ("-nonrec-err-alias-parent-oversaturated",
      errHas "arity mismatch calling" (run Nothing (nestFwMod [goodExt] nestNonRecErrBody)))
  , ("+nonrec-delivered-alias-parent-oversaturated",
      hasSurplusFrame (run Nothing (nestFwMod [] nestNonRecBody)))
  , ("+nested-letrec-err-parent-saturated",
      ok (run Nothing nestSatMod))
  ]
main :: IO ()
main = do
  let failures = [n | (n, okv) <- checks, not okv]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) failures
  unless (null failures) exitFailure
  putStrLn ("JvmProductionImportproof51Check ok=" ++ show (length checks))
