-- SPDX-License-Identifier: Apache-2.0
-- | @MstgFloatOutCheck@: structural triad for 'floatOutInvariant'
-- ('MstgOptGeneral') on the recursive join-worker shape captured in
-- the STM contended-bank corpus: a @let-no-escape t@ worker whose
-- body cases on its counter and binds a two-capture action closure
-- in the default alternative. The captures are bound outside the
-- worker, so the action bind must float above the worker group.
--
-- * regression: the invariant action bind floats (site count 1, bind
--   outside the worker body afterwards, lint green before and after).
-- * positive (+): the peel also reaches the action bind through an
--   intervening single-bind let body.
-- * negative (-): an action capturing the worker counter never
--   floats (module unchanged), and a binder-shadowing module is
--   refused unchanged by the malformed-binder gate.
-- * negative (-): only genuine reentrant functions float. A nullary
--   reentrant closure, a nullary @"updatable"@ thunk, a nullary
--   @"single-entry"@ thunk and a @"jumped-to"@ closure (even with a
--   void parameter) are each refused unchanged: hoisting them would
--   change sharing and the execution count of potentially stateful
--   work. The canonical action (reentrant, one void parameter) and
--   an ordinary strict (int-rep) parameter still float.
-- * pipeline: the shared production archive composition
--   'prepareJvmArchiveModule' from 'MstgOptGeneral' (the one
--   @GhcdMain@ production archive paths use) floats the action
--   before lifting; strict (int-rep) argument binders, tick\\/charge
--   effect wrappers on the peel path, and non-codegen declarations
--   (externals, string items) survive the composition, while the
--   loop-capture refusal still holds inside it. Pipeline assertions
--   are non-vacuous: the float alone must move the action bind out
--   of the worker before the composition is credited. Direct
--   positive checks also pin the exact effect-wrapper shapes: the
--   pre-image wraps the single-bind @MLet@ of @act@, the post-image
--   wraps the bare @MVar act@ continuation, and neither shape is
--   present on the other side. A lint-clean proper string item
--   (global @addr@ binder, even-length hex bytes) is pinned too.
module Main (main) where

import Data.Monoid (Any (..))
import MstgAst
import MstgLint (lintModule, malformedBinderInput)
import MstgOptGeneral (countFloatOutSites, floatOutInvariant,
                       prepareJvmArchiveModule)
import System.Exit (exitFailure, exitSuccess)

type Check = IO Bool

runCheck :: String -> Bool -> Check
runCheck name ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  return ok

intR, liftedR :: MstgRep
intR = MstgRep "int"
liftedR = MstgRep "lifted"

liftedB :: String -> Integer -> MstgBinder
liftedB name ord = MstgBinder (localIdent name ord) [liftedR] Nothing

intB :: String -> Integer -> MstgBinder
intB name ord = MstgBinder (localIdent name ord) [intR] Nothing

voidB :: String -> Integer -> MstgBinder
voidB name ord = MstgBinder (localIdent name ord) [] Nothing

lit0 :: MstgExpr
lit0 = MLit (NumberLit "int" "0")

toId, fromId, wgoId, actId :: MstgIdent
toId = localIdent "to" 1
fromId = localIdent "from" 2
wgoId = localIdent "$wgo" 10
actId = localIdent "act" 14

-- | Action body freeing exactly @to@ and @from@.
actBody :: MstgExpr
actBody =
  MCase (MVar fromId) (liftedB "wild5" 16) MPolyAlt
    [MstgAlt MDefaultAlt [] (MVar toId)]

-- | Action body additionally freeing the worker counter @ww3@.
actBodyVar :: MstgExpr
actBodyVar =
  MCase (MVar (localIdent "ww3" 11)) (liftedB "wild5" 16) MPolyAlt
    [MstgAlt MDefaultAlt [] (MVar toId)]

mkModule :: String -> MstgExpr -> MstgModule
mkModule name altRhs =
  MstgModule "test" name "jvm25" "3.0" [] [] [] [] []
    [MBindGroup False
       [MstgBind (MstgBinder (MstgIdent (Just "test") (Just "FloatOut") "v" "entry" Nothing Nothing) [liftedR] (Just False))
          (MClosure "reentrant" "current" []
             [liftedB "to" 1, liftedB "from" 2]
             workerLet Nothing Nothing)]]
  where
    workerLet =
      MLetNoEscape True
        [MstgBind (liftedB "$wgo" 10)
           (MClosure "jumped-to" "current" [toId, fromId, wgoId]
              [intB "ww3" 11, voidB "void" 12]
              workerBody Nothing Nothing)]
        lit0
    workerBody =
      MCase (MVar (localIdent "ww3" 11)) (intB "wild4" 13) (MPrimAlt intR)
        [MstgAlt MDefaultAlt [] altRhs]

actBind :: MstgExpr -> [MstgIdent] -> MstgBind
actBind body free =
  MstgBind (liftedB "act" 14)
    (MClosure "reentrant" "current" free [voidB "void" 15] body Nothing Nothing)

-- | Action bind with an explicit update flag and parameter list:
-- the same invariant captures as 'actBind', differing only in the
-- closure form under test.
actBindUpd :: String -> [MstgBinder] -> MstgBind
actBindUpd upd args =
  MstgBind (liftedB "act" 14)
    (MClosure upd "current" [toId, fromId] args actBody Nothing Nothing)

regMod, posMod, negMod, shMod :: MstgModule
regMod = mkModule "floatout-reg"
  (MLet False [actBind actBody [toId, fromId]] (MVar actId))
posMod = mkModule "floatout-pos"
  (MLet False [MstgBind (liftedB "dum" 17) (MThunk lit0)]
     (MLet False [actBind actBody [toId, fromId]] (MVar actId)))
negMod = mkModule "floatout-neg"
  (MLet False [actBind actBodyVar [toId, fromId, localIdent "ww3" 11]] (MVar actId))
shMod = mkModule "floatout-sh"
  (MLet False [actBind actBody [toId, fromId], MstgBind (liftedB "to" 1) (MThunk lit0)] (MVar actId))

-- Non-function closure forms with the same invariant captures and
-- otherwise floatable placement as the canonical action: each must
-- be refused unchanged (see the negative triad in 'main').
negNullMod, negUpdMod, negSingleMod, negJumpMod :: MstgModule
negNullMod = mkModule "floatout-neg-nullary"
  (MLet False [actBindUpd "reentrant" []] (MVar actId))
negUpdMod = mkModule "floatout-neg-updatable"
  (MLet False [actBindUpd "updatable" []] (MVar actId))
negSingleMod = mkModule "floatout-neg-single-entry"
  (MLet False [actBindUpd "single-entry" []] (MVar actId))
negJumpMod = mkModule "floatout-neg-jumped-to"
  (MLet False [actBindUpd "jumped-to" [voidB "void" 15]] (MVar actId))

-- | Action bind whose sole parameter carries the int representation
-- lane instead of the void lane.
actBindStrict :: MstgBind
actBindStrict =
  MstgBind (liftedB "act" 14)
    (MClosure "reentrant" "current" [toId, fromId] [intB "n" 15] actBody Nothing Nothing)

strictMod, effMod, declMod :: MstgModule
strictMod = mkModule "floatout-strict"
  (MLet False [actBindStrict] (MVar actId))
-- Peeling must cross tick and charge wrappers without dropping them
-- from the rebuilt body.
effMod = mkModule "floatout-eff"
  (MTick "source" (MChargeBytes 8
     (MLet False [actBind actBody [toId, fromId]] (MVar actId))))
declMod = declModBase
            { mstgExternals = [extDecl]
            , mstgItems = mstgItems declModBase ++ [strItem] }
  where
    declModBase = mkModule "floatout-decl"
      (MLet False [actBind actBody [toId, fromId]] (MVar actId))
    extDecl = MstgExternal (localIdent "ext" 21) 2 "function" "other"
                (Just [liftedR]) Nothing
    strItem = MStringItem
      (MstgBinder (MstgIdent (Just "test") (Just "FloatOut") "v" "str" Nothing Nothing)
                  [MstgRep "addr"] (Just False))
      "7061796c6f6164"

-- | A module the float must refuse exactly: lint-clean, the
-- action bind present inside the worker beforehand, no floatable
-- site, and the module unchanged afterwards.
refusedUnchanged :: MstgModule -> Bool
refusedUnchanged mm =
  lintModule mm == Right ()
    && actInside mm == [True]
    && countFloatOutSites mm == 0
    && floatOutInvariant mm == mm

-- | The shared production archive composition must credit a float
-- only when the float alone demonstrably moved the action bind out
-- of the worker (non-vacuously: the bind is still present
-- afterwards, outside the worker), no site remains after the full
-- composition, and the composed module is lint-clean.
pipelineFloated :: MstgModule -> Bool
pipelineFloated mm =
  countFloatOutSites mm == 1
    && not (null (actInside (floatOutInvariant mm)))
    && all not (actInside (floatOutInvariant mm))
    && countFloatOutSites (prepareJvmArchiveModule mm) == 0
    && lintModule (prepareJvmArchiveModule mm) == Right ()

-- Track the worker boundary and visit both branch arms and local RHSs.
walk :: Monoid a => (Bool -> MstgIdent -> a) -> (MstgExpr -> a) -> MstgModule -> a
walk onBind onExpr mm = foldMap item (mstgItems mm)
  where
    item (MBindGroup _ binds) = foldMap (binding False) binds
    item (MStringItem _ _) = mempty
    binding inside (MstgBind binder rhs) =
      let bid = binderIdent binder
       in onBind inside bid <> case rhs of
            MClosure _ _ _ _ body _ _ -> visit (inside || bid == wgoId) body
            MThunk body -> visit inside body
            MSingleEntry body -> visit inside body
            MConRhs {} -> mempty
            MSelector {} -> mempty
    visit inside expr = onExpr expr <> case expr of
      MCase scrut _ _ alts ->
        descend scrut <> foldMap (\(MstgAlt _ _ rhs) -> descend rhs) alts
      MLet _ binds body -> foldMap (binding inside) binds <> descend body
      MLetNoEscape _ binds body -> foldMap (binding inside) binds <> descend body
      MTick _ body -> descend body
      MChargeBytes _ body -> descend body
      MSpeculativeEval _ fast fallback -> descend fast <> descend fallback
      MSimdCountedLoop _ _ _ body -> descend body
      MTmcLoop _ _ nil _ _ _ -> descend nil
      MApp {} -> mempty
      MVar {} -> mempty
      MLit {} -> mempty
      MCon {} -> mempty
      MOp {} -> mempty
      MDirectCall {} -> mempty
      MPureRecCall {} -> mempty
      MUnboxedReturn {} -> mempty
      MAllocCon {} -> mempty
      MAllocSelector {} -> mempty
      MRegionVirtualCon {} -> mempty
      MManagedSlice {} -> mempty
      MMakeHaskellWeak {} -> mempty
      where
        descend = visit inside

bindsInWorker :: MstgModule -> [(Bool, MstgIdent)]
bindsInWorker = walk (\inside bid -> [(inside, bid)]) (const [])

isStrItem :: MstgItem -> Bool
isStrItem (MStringItem _ _) = True
isStrItem (MBindGroup _ _) = False

-- | The tick\\/charge effect wrappers around the original @act@
-- continuation, exactly as the peel must rebuild them.
isEffWrapper :: MstgExpr -> Bool
isEffWrapper (MTick tick (MChargeBytes n (MVar ident))) =
  tick == "source" && n == 8 && ident == actId
isEffWrapper _ = False

-- | The pre-image shape in 'effMod': the same wrappers around the
-- single non-recursive @MLet@ binding exactly @act@, whose body is
-- the bare @MVar act@ continuation. Deliberately distinct from
-- 'isEffWrapper': neither predicate matches the other's shape.
isEffWrapperBefore :: MstgExpr -> Bool
isEffWrapperBefore (MTick tick (MChargeBytes n (MLet False [MstgBind binder _] (MVar ident)))) =
  tick == "source" && n == 8 && ident == actId && binderIdent binder == actId
isEffWrapperBefore _ = False

moduleContainsEff :: (MstgExpr -> Bool) -> MstgModule -> Bool
moduleContainsEff shape = getAny . walk (\_ _ -> mempty) (Any . shape)

-- | Post-image wrappers around bare @MVar act@.
effWrappersRetained :: MstgModule -> Bool
effWrappersRetained = moduleContainsEff isEffWrapper

-- | Pre-image wrappers around the @act@ @MLet@.
effWrappersBefore :: MstgModule -> Bool
effWrappersBefore = moduleContainsEff isEffWrapperBefore

stringItemsOf :: MstgModule -> [MstgItem]
stringItemsOf mm = [item | item@(MStringItem _ _) <- mstgItems mm]

-- | A proper string item: a global binder carrying the @addr@
-- representation lane (even-length hex bytes are pinned by lint).
properStrItem :: MstgItem -> Bool
properStrItem (MStringItem binder _) =
  binderReps binder == [MstgRep "addr"]
    && miUnit (binderIdent binder) /= Nothing
    && miModule (binderIdent binder) /= Nothing
properStrItem _ = False

-- | @act@ bind occurrences inside the worker body of the module.
actInside :: MstgModule -> [Bool]
actInside mm = [inside | (inside, ident) <- bindsInWorker mm, ident == actId]

main :: IO ()
main = do
  results <- sequence
    [ runCheck "regression-inside-before" (actInside regMod == [True])
    , runCheck "regression-floats" (countFloatOutSites regMod == 1)
    , runCheck "regression-outside-after"
        (let after = actInside (floatOutInvariant regMod)
         in not (null after) && all not after)
    , runCheck "regression-lint-clean"
        (lintModule regMod == Right () && lintModule (floatOutInvariant regMod) == Right ())
    , runCheck "positive-peel-through-let"
        (countFloatOutSites posMod == 1
           && all not (actInside (floatOutInvariant posMod))
           && not (null (actInside (floatOutInvariant posMod))))
    , runCheck "negative-loop-capture"
        (countFloatOutSites negMod == 0 && floatOutInvariant negMod == negMod)
    , runCheck "negative-shadow-refused"
        (malformedBinderInput shMod && floatOutInvariant shMod == shMod)
    , runCheck "negative-nullary-reentrant-refused"
        (refusedUnchanged negNullMod)
    , runCheck "negative-nullary-updatable-refused"
        (refusedUnchanged negUpdMod)
    , runCheck "negative-single-entry-refused"
        (refusedUnchanged negSingleMod)
    , runCheck "negative-jumped-to-refused"
        (refusedUnchanged negJumpMod)
    , runCheck "positive-canonical-void-arg-floated"
        (countFloatOutSites regMod == 1
           && not (null (actInside (floatOutInvariant regMod)))
           && all not (actInside (floatOutInvariant regMod)))
    , runCheck "positive-strict-arg-floated"
        (countFloatOutSites strictMod == 1
           && not (null (actInside (floatOutInvariant strictMod)))
           && all not (actInside (floatOutInvariant strictMod))
           && lintModule strictMod == Right ()
           && lintModule (floatOutInvariant strictMod) == Right ())
    , runCheck "pipeline-regression-floated"
        (countFloatOutSites regMod == 1
           && countFloatOutSites (floatOutInvariant regMod) == 0
           && pipelineFloated regMod)
    , runCheck "pipeline-positive-strict-arg"
        (countFloatOutSites strictMod == 1 && pipelineFloated strictMod)
    , runCheck "pipeline-positive-effect-wrappers"
        (countFloatOutSites effMod == 1 && pipelineFloated effMod)
    , runCheck "pipeline-positive-decls-preserved"
        (pipelineFloated declMod
           && mstgExternals (prepareJvmArchiveModule declMod) == mstgExternals declMod
           && any isStrItem (mstgItems (prepareJvmArchiveModule declMod)))
    , runCheck "positive-effect-wrappers-retained"
        (lintModule effMod == Right ()
           && lintModule (floatOutInvariant effMod) == Right ()
           && effWrappersBefore effMod
           && effWrappersRetained (floatOutInvariant effMod))
    , runCheck "negative-effect-wrapper-shapes-exact"
        (not (effWrappersRetained effMod)
           && not (effWrappersBefore (floatOutInvariant effMod)))
    , runCheck "positive-decls-proper-string-item"
        (lintModule declMod == Right ()
           && lintModule (floatOutInvariant declMod) == Right ()
           && not (null (stringItemsOf declMod))
           && all properStrItem (stringItemsOf declMod)
           && all properStrItem (stringItemsOf (floatOutInvariant declMod)))
    , runCheck "pipeline-negative-loop-capture"
        (refusedUnchanged negMod
           && countFloatOutSites (prepareJvmArchiveModule negMod) == 0
           && actId `elem` map snd (bindsInWorker (prepareJvmArchiveModule negMod))
           && lintModule (prepareJvmArchiveModule negMod) == Right ())
    ]
  if and results then exitSuccess else exitFailure
