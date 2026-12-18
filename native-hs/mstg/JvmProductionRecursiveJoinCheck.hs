-- SPDX-License-Identifier: Apache-2.0
-- | Triad for recursive saturated join workers:
-- 'lowerLetTail' in 'JvmProductionLower' built an eager recursive
-- @Pap@ (@Pap.unsafeSharingEnv@ + knot fill + @Pap.seal@) for the
-- measured @go1@ fork of @GHC.Internal.Bignum.Backend.Native@
-- (blocks 59\/182: build, seal, then saturate in the same entry,
-- 371MB of @Pap$N@ and 334MB of @long[]@ on Temurin in the
-- production JFR capture, same BCI chain on GraalVM). A proved
-- singleton shape now trades the knot for the shared join worker
-- of Note [Saturated join workers]: 'workerWithCaptures' over the
-- transitive captures excluding self, the @LJoin@ records those
-- captures plus the planned formal reps, the self location is
-- injected into the worker environment, and every use -- outer
-- body and worker body, alt bodies included -- is an exact
-- saturated tail application transferring through
-- 'joinTailTransfer' (no @Pap@, no @Apply@, no Java recursion; a
-- self call in the worker bounces or backedges in place).
-- Eligibility is exactly: singleton recursive group, @jumped-to@,
-- concrete result shape equal to the enclosing tail shape, not
-- dead-end, at least one physical capture besides self, no formal
-- or transitive capture carrying the self key, and no self mention
-- anywhere except saturated tail callees in either body. Every
-- other shape keeps the exact recursive @localPap@ lowering via
-- the saved-state fallback in 'tryRecursiveJoin'.
--
-- (R) the measured shape: @go1@ with @int@\/@word@\/@void@
-- formals (the @State#@ token rides the erased void formal),
-- word+ref captures plus the void capture, recursive saturated
-- tail application in a worker alt body, saturated application
-- as the outer body -- lowers with neither the @Pap@ nor the
-- @Apply@ owner in the class bytes.
-- (+) a saturated outer application inside a case alt, and a
-- same-named inner binder with a different ordinal (exact-key
-- discipline: name equality alone never shadows) beside the
-- recursive tail application, likewise lower Pap\/Apply-free.
-- (-) a @reentrant@ twin, a dead-end twin, a two-bind recursive
-- group, a worker that never calls itself, a void-only-capture
-- worker, a bare self escape in a worker alt, self passed as an
-- argument, a self application suspended in a let RHS, an
-- undersaturated outer application and a bare outer escape all
-- keep the ordinary recursive @Pap@ lowering
-- (@unsafeSharingEnv@ present).
--
-- Capture shadowing: 'joinTailTransfer' reloads captures by exact
-- key at the call site, so a worker or outer tail application under
-- a case, alt or let binder carrying a capture key would pass the
-- shadowed value. (R) an alt binder rebinding capture @w@ over the
-- recursive application, a case binder rebinding @f@, a let binder
-- rebinding @w@, and outer case\/let binders rebinding @f@\/@tok@
-- all keep the Pap; (+) a same-named binder with a different
-- ordinal and the @MLetNoEscape@ measured shape stay Pap-free.
-- A nested closure whose free metadata claims self (stale or
-- suspended) likewise refuses promotion, unless it is a nested
-- jumped-to self-join whose body saturated-tail-applies the worker
-- (R\/+ below, the @quotRemWord2#@ @loop@ shape; a reentrant twin
-- and a self-as-argument twin keep the Pap).  Co-target expansion:
-- an outer admitted join $j1 really using worker formal @ds@ and
-- capture @w@ stores {@ds@,@w@,@f@} transitively, so a $j2 in
-- $j1's let body really freeing only {$j1, worker} widens 2 -> 3
-- lanes when $j1 expands, although the worker-only bound admits
-- it (@{w,f}@ over two target lanes); the transitive bound keeps
-- the Pap there (-) and stands when $j2 also really frees @ds@ (+).
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionRecursiveJoinCheck.hs
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower
  (ProductionProgram (..), lowerProductionArchive)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, modName :: String
unitName = "ghc-internal"; modName = "RecursiveJoinCheck"
top :: String -> String -> MstgIdent
top ns n = MstgIdent (Just unitName) (Just modName) ns n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
binder :: MstgIdent -> [String] -> MstgBinder
binder i reps = MstgBinder i (map MstgRep reps) Nothing
funBind :: String -> [MstgBinder] -> [String] -> MstgExpr -> MstgBind
funBind n args res body = MstgBind (binder (top "v" n) [])
  (MClosure "reentrant" "dont-care" [] args body (Just (map MstgRep res)) Nothing)
intP :: MstgIdent -> MstgBinder
intP i = binder i ["int"]
refP :: MstgIdent -> MstgBinder
refP i = binder i ["lifted"]
voidP :: MstgIdent -> MstgBinder
voidP i = binder i ["void"]
wId, fId, tokId :: MstgIdent
wId = loc "w" 6; fId = loc "f" 61; tokId = loc "tok" 24
goId, dsId, ds1Id, vjId, dwId :: MstgIdent
goId = loc "go1" 0; dsId = loc "ds" 1; ds1Id = loc "ds1" 2
vjId = loc "void" 6; dwId = loc "dw" 40
wrapR :: MstgExpr -> MstgIdent -> Integer -> MstgExpr
wrapR acc r i = MCase (MVar r) (binder (loc "dsx" i) ["lifted"])
  MPolyAlt [MstgAlt MDefaultAlt [] acc]
plusW :: MstgIdent -> MstgIdent -> MstgExpr
plusW a b = MOp (MPrimOp "+#") [MVarArg a, MVarArg b] [MstgRep "int"] Nothing
satArgsW :: [MstgArg]
satArgsW = [MVarArg dsId, MVarArg ds1Id, MVarArg tokId]
satOuter :: MstgExpr
satOuter = MApp goId [ MLitArg (NumberLit "int" "3")
                      , MLitArg (NumberLit "word" "5"), MVarArg tokId ]
-- The (R) worker body: a base alt returning over the captures, a
-- recursive saturated tail application (void actual included) in
-- the default alt.
goBody :: MstgExpr
goBody = MCase (MVar dsId) (binder dwId ["int"]) (MPrimAlt (MstgRep "int"))
  [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (plusW dwId wId)
  , MstgAlt MDefaultAlt [] (wrapR (MApp goId satArgsW) fId 100) ]
goBind :: String -> Maybe Bool -> MstgBind
goBind upd de = MstgBind (binder goId ["lifted"])
  (MClosure upd "dont-care" []
    [binder dsId ["int"], binder ds1Id ["word"], voidP vjId] goBody
    (Just [MstgRep "int"]) de)
paramsR :: [MstgBinder]
paramsR = [intP wId, refP fId, voidP tokId]
-- (+) same-named inner binder, different ordinal: exact keys mean
-- the recursive application below still names the worker.
goBodyShadow :: MstgExpr
goBodyShadow = MCase (MVar dsId) (binder dwId ["int"]) (MPrimAlt (MstgRep "int"))
  [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (plusW dwId wId)
  , MstgAlt MDefaultAlt []
      (MLet False
        [MstgBind (binder (loc "go1" 77) ["int"])
          (MThunk (MLit (NumberLit "int" "0")))]
        (wrapR (MApp goId satArgsW) fId 101)) ]
goBindBody :: MstgExpr -> MstgBind
goBindBody body = MstgBind (binder goId ["lifted"])
  (MClosure "jumped-to" "dont-care" []
    [binder dsId ["int"], binder ds1Id ["word"], voidP vjId] body
    (Just [MstgRep "int"]) Nothing)
-- (-) worker that never mentions itself.
goBodyNoSelf :: MstgExpr
goBodyNoSelf = MCase (MVar dsId) (binder dwId ["int"]) (MPrimAlt (MstgRep "int"))
  [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (plusW dwId wId)
  , MstgAlt MDefaultAlt [] (wrapR (plusW dwId wId) fId 102) ]
-- (-) void-only captures (the erased token beside self).
goBodyNoCap :: MstgExpr
goBodyNoCap = MCase (MVar dsId) (binder dwId ["int"]) (MPrimAlt (MstgRep "int"))
  [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (MLit (NumberLit "int" "0"))
  , MstgAlt MDefaultAlt [] (MApp goId satArgsW) ]
-- (-) bare self escape in a worker alt (lifted-result twin).
goBodyBare :: MstgExpr
goBodyBare = MCase (MVar dsId) (binder dwId ["int"]) (MPrimAlt (MstgRep "int"))
  [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (MVar fId)
  , MstgAlt MDefaultAlt [] (MVar goId) ]
goBindLifted :: MstgBind
goBindLifted = MstgBind (binder goId ["lifted"])
  (MClosure "jumped-to" "dont-care" []
    [binder dsId ["int"], binder ds1Id ["word"], voidP vjId] goBodyBare
    (Just [MstgRep "lifted"]) Nothing)
-- (-) self passed as an argument to a top-level function.
fnRId :: MstgIdent
fnRId = top "v" "fnR"
fnRBind :: MstgBind
fnRBind = funBind "fnR" [refP (loc "fr" 63)] ["int"]
  (MCase (MVar (loc "fr" 63)) (binder (loc "dfr" 64) ["lifted"]) MPolyAlt
    [MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "0"))])
goBodyArg :: MstgExpr
goBodyArg = MCase (MVar dsId) (binder dwId ["int"]) (MPrimAlt (MstgRep "int"))
  [ MstgAlt (MLitAlt (NumberLit "int" "0")) []
      (wrapR (MApp goId satArgsW) fId 103)
  , MstgAlt MDefaultAlt [] (MApp fnRId [MVarArg goId]) ]
-- (-) self application suspended in a let-RHS closure (unused).
goBodyLetRhs :: MstgExpr
goBodyLetRhs = MCase (MVar dsId) (binder dwId ["int"]) (MPrimAlt (MstgRep "int"))
  [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (plusW dwId wId)
  , MstgAlt MDefaultAlt []
      (MLet False
        [MstgBind (binder (loc "x" 60) ["lifted"])
          (MClosure "jumped-to" "dont-care" []
            [binder (loc "y" 62) ["int"]] (MApp goId satArgsW)
            (Just [MstgRep "int"]) Nothing)]
        (wrapR (plusW dwId wId) fId 104)) ]
-- (-) recursive tail application under an alt binder that rebinds
-- capture @w@ (exact key): 'joinTailTransfer' reloads captures by
-- key at the call site, so promotion would pass the shadowed @w@.
goBodyCapAlt :: MstgExpr
goBodyCapAlt = MCase (MVar dsId) (binder dwId ["int"]) (MPrimAlt (MstgRep "int"))
  [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (plusW dwId wId)
  , MstgAlt MDefaultAlt []
      (MCase (MVar dsId) (binder wId ["int"]) (MPrimAlt (MstgRep "int"))
        [MstgAlt MDefaultAlt []
           (wrapR (MApp goId satArgsW) fId 200)]) ]
-- (-) recursive tail application under a case binder rebinding
-- capture @f@.
wrapRCap :: MstgExpr -> MstgExpr
wrapRCap acc = MCase (MVar fId) (binder fId ["lifted"]) MPolyAlt
  [MstgAlt MDefaultAlt [] acc]
goBodyCapCase :: MstgExpr
goBodyCapCase = MCase (MVar dsId) (binder dwId ["int"]) (MPrimAlt (MstgRep "int"))
  [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (plusW dwId wId)
  , MstgAlt MDefaultAlt [] (wrapRCap (MApp goId satArgsW)) ]
-- (-) recursive tail application under a let binder rebinding
-- capture @w@.
goBodyCapLet :: MstgExpr
goBodyCapLet = MCase (MVar dsId) (binder dwId ["int"]) (MPrimAlt (MstgRep "int"))
  [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (plusW dwId wId)
  , MstgAlt MDefaultAlt []
      (MLet False
        [MstgBind (binder wId ["int"])
          (MThunk (MLit (NumberLit "int" "0")))]
        (wrapR (MApp goId satArgsW) fId 202)) ]
-- (+) same-named case binder, different ordinal, over the recursive
-- application: exact keys mean capture @w@ is not shadowed.
goBodyCapDiffOrd :: MstgExpr
goBodyCapDiffOrd = MCase (MVar dsId) (binder dwId ["int"]) (MPrimAlt (MstgRep "int"))
  [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (plusW dwId wId)
  , MstgAlt MDefaultAlt []
      (MCase (MVar dsId) (binder (loc "w" 999) ["int"]) (MPrimAlt (MstgRep "int"))
        [MstgAlt MDefaultAlt []
           (wrapR (MApp goId satArgsW) fId 204)]) ]
-- (-) nested closure whose free metadata claims self (stale or
-- suspended capture) beside a genuine recursive tail application.
goBodyNestedFree :: MstgExpr
goBodyNestedFree = MCase (MVar dsId) (binder dwId ["int"]) (MPrimAlt (MstgRep "int"))
  [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (plusW dwId wId)
  , MstgAlt MDefaultAlt []
      (MLet False
        [MstgBind (binder (loc "x" 60) ["lifted"])
          (MClosure "jumped-to" "dont-care" [goId]
            [binder (loc "y" 62) ["int"]] (plusW dwId wId)
            (Just [MstgRep "int"]) Nothing)]
        (wrapR (MApp goId satArgsW) fId 203)) ]
-- (-) outer application under a case binder rebinding capture @f@.
outerCapCase :: MstgExpr
outerCapCase = MCase (MVar fId) (binder fId ["lifted"]) MPolyAlt
  [MstgAlt MDefaultAlt [] satOuter]
-- (-) outer application under a let binder rebinding capture @tok@.
outerCapLet :: MstgExpr
outerCapLet = MLet False
  [MstgBind (binder tokId ["void"]) (MThunk (MLit (NumberLit "int" "0")))]
  satOuter
-- (-) second recursive-group sibling.
otherBind :: MstgBind
otherBind = MstgBind (binder (loc "other" 50) ["lifted"])
  (MClosure "jumped-to" "dont-care" [] [binder (loc "oi" 51) ["int"]]
    (plusW (loc "oi" 51) wId) (Just [MstgRep "int"]) Nothing)
-- (R) nested self-join: the worker body binds a jumped-to join
-- capturing the worker and tail-applies it; the join body
-- saturated-tail-applies the worker (the @quotRemWord2#@ @loop@
-- shape: the worker body itself has no direct self application).
-- The nested lets are non-recursive (@MLetNoEscape False@), as in
-- the measured @Native.mstg@ (every nested @$j@\/@$j1@\/@$j2@ let is
-- @let-no-escape f@; only the outer @go@\/@loop@ workers are @t@):
-- a recursive nested let instead routes the join through the
-- recursive-group fallback in 'lowerLetTail', where its own
-- self-application count is zero and it keeps the @Pap@ knot even
-- though the outer worker promotion succeeded.
j1Id, jvId, j2Id, jv2Id :: MstgIdent
j1Id = loc "$j1" 1; jvId = loc "jv" 70; j2Id = loc "$j2" 2; jv2Id = loc "jv2" 71
nestedJoinBind :: MstgIdent -> MstgIdent -> String -> MstgExpr -> MstgBind
nestedJoinBind jid jv upd body = MstgBind (binder jid ["lifted"])
  (MClosure upd "dont-care" [goId] [binder jv ["int"]] body
    (Just [MstgRep "int"]) Nothing)
goBodyNestedJoin :: MstgExpr
goBodyNestedJoin = MCase (MVar dsId) (binder dwId ["int"]) (MPrimAlt (MstgRep "int"))
  [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (plusW dwId wId)
  , MstgAlt MDefaultAlt []
      (MLetNoEscape False
        [nestedJoinBind j1Id jvId "jumped-to" (MApp goId satArgsW)]
        (MApp j1Id [MVarArg dsId])) ]
-- (+) two nested joins: $j1 binds $j2 capturing the worker, $j2
-- saturated-tail-applies it.
goBodyNestedJoin2 :: MstgExpr
goBodyNestedJoin2 = MCase (MVar dsId) (binder dwId ["int"]) (MPrimAlt (MstgRep "int"))
  [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (plusW dwId wId)
  , MstgAlt MDefaultAlt []
      (MLetNoEscape False
        [nestedJoinBind j1Id jvId "jumped-to"
          (MLetNoEscape False
            [nestedJoinBind j2Id jv2Id "jumped-to" (MApp goId satArgsW)]
            (MApp j2Id [MVarArg jvId]))]
        (MApp j1Id [MVarArg dsId])) ]
-- The occurrence in a dormant RHS must not qualify the worker as
-- recursive. Only a saturated tail jump into the nested join counts.
nestedLet :: MstgExpr -> MstgExpr
nestedLet = MLetNoEscape False
  [nestedJoinBind j1Id jvId "jumped-to" (MApp goId satArgsW)]
unusedNestedJoin :: MstgExpr
unusedNestedJoin = nestedLet (plusW dsId wId)
scrutNestedJoin :: MstgExpr
scrutNestedJoin =
  MCase (nestedLet (MApp j1Id [MVarArg dsId])) (intP dwId) (MPrimAlt (MstgRep "int"))
    [MstgAlt MDefaultAlt [] (plusW dwId wId)]
nestedTailCase :: MstgExpr
nestedTailCase =
  nestedLet (MCase (MVar dsId) (intP dwId) (MPrimAlt (MstgRep "int"))
    [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (plusW dwId wId)
    , MstgAlt MDefaultAlt [] (MApp j1Id [MVarArg dwId]) ])
-- (-) nested capturing closure not jumped-to.
goBodyNestedReentrant :: MstgExpr
goBodyNestedReentrant = MCase (MVar dsId) (binder dwId ["int"]) (MPrimAlt (MstgRep "int"))
  [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (plusW dwId wId)
  , MstgAlt MDefaultAlt []
      (MLetNoEscape False
        [nestedJoinBind j1Id jvId "reentrant" (MApp goId satArgsW)]
        (MApp j1Id [MVarArg dsId])) ]
-- Expansion cost: the worker below captures both @w@ and @f@
-- (the base alt references each), so expanding the promoted
-- self @LJoin@ into the nested join replaces its one self lane
-- with both physical capture lanes unless the nested RHS really
-- uses one of them ('localCaptures' derives the nested capture
-- vector from @freeVars@ of the RHS, not from declared free
-- metadata).  A bare self-application RHS really frees neither
-- @w@ nor @f@: the descriptor would widen on every jump and
-- promotion declines to the @localPap@ fallback, whatever the
-- metadata claims (- below, both @[go]@ and the stale @[go,w]@
-- whose @w@ is never used).  Genuinely using @w@ in the nested
-- RHS leaves only @f@ to add -- exactly the lane the self
-- occupied -- and the promotion stands (+ below).
nestedJoinBindFree :: [MstgIdent] -> MstgIdent -> MstgIdent -> String
                   -> MstgExpr -> MstgBind
nestedJoinBindFree free jid jv upd body = MstgBind (binder jid ["lifted"])
  (MClosure upd "dont-care" free [binder jv ["int"]] body
    (Just [MstgRep "int"]) Nothing)
goBodyNestedJoinWide :: [MstgIdent] -> MstgExpr
goBodyNestedJoinWide free =
  MCase (MVar dsId) (binder dwId ["int"]) (MPrimAlt (MstgRep "int"))
  [ MstgAlt (MLitAlt (NumberLit "int" "0")) []
      (wrapR (plusW dwId wId) fId 300)
  , MstgAlt MDefaultAlt []
      (MLetNoEscape False
        [nestedJoinBindFree free j1Id jvId "jumped-to" (MApp goId satArgsW)]
        (MApp j1Id [MVarArg dsId])) ]
-- (+) genuine positive use: the nested RHS really references @w@
-- (case scrutinee) before its saturated tail self-application, so
-- the physical nested capture vector already carries @w@.
goBodyNestedJoinRealW :: [MstgIdent] -> MstgExpr
goBodyNestedJoinRealW free =
  MCase (MVar dsId) (binder dwId ["int"]) (MPrimAlt (MstgRep "int"))
  [ MstgAlt (MLitAlt (NumberLit "int" "0")) []
      (wrapR (plusW dwId wId) fId 300)
  , MstgAlt MDefaultAlt []
      (MLetNoEscape False
        [nestedJoinBindFree free j1Id jvId "jumped-to"
          (MCase (MVar wId) (binder (loc "jw" 301) ["int"])
            (MPrimAlt (MstgRep "int"))
            [MstgAlt MDefaultAlt [] (MApp goId satArgsW)])]
        (MApp j1Id [MVarArg dsId])) ]
-- Co-target expansion (regression): worker captures @w@ and @f@
-- (base alt), so @capKeys = {w,f}@.  $j1 really uses worker
-- formal @ds@ and capture @w@ (case scrutinees) before its
-- saturated tail self-application, so $j1 itself is admissible
-- (only @f@ is added over the self lane) and its transitively
-- expanded stored keys are {@ds@,@w@,@f@,@tok@}.  $j2 sits in
-- $j1's let body (so $j1 is an active target at $j2) and, in the
-- wide twin, really frees only {$j1, go, tok}: the worker-only
-- bound admits ({w,f} over the two target lanes) yet expanding
-- $j1 widens $j2's descriptor from two physical lanes to
-- {ds,w,f}.  Really freeing @ds@ in $j2 as well covers the added
-- lane and the promotion stands (+ twin).
goBodyNestedJoinCoTarget :: Bool -> MstgExpr
goBodyNestedJoinCoTarget useE =
  MCase (MVar dsId) (binder dwId ["int"]) (MPrimAlt (MstgRep "int"))
  [ MstgAlt (MLitAlt (NumberLit "int" "0")) []
      (wrapR (plusW dwId wId) fId 315)
  , MstgAlt MDefaultAlt []
      (MLetNoEscape False
        [nestedJoinBindFree [goId] j1Id jvId "jumped-to" coJ1Rhs]
        (MLetNoEscape False
          [nestedJoinBindFree [goId, j1Id] j2Id jv2Id "jumped-to"
            (if useE then coJ2Pos else coJ2Core)]
          (MApp j2Id [MVarArg dsId]))) ]
  where
    coJ1Rhs = MCase (MVar dsId) (binder (loc "je" 310) ["int"])
      (MPrimAlt (MstgRep "int"))
      [MstgAlt MDefaultAlt []
        (MCase (MVar wId) (binder (loc "jw" 311) ["int"])
          (MPrimAlt (MstgRep "int"))
          [MstgAlt MDefaultAlt []
            (MApp goId [MVarArg jvId
                      , MLitArg (NumberLit "word" "5")
                      , MVarArg tokId])])]
    coJ2Core = MCase (MVar jv2Id) (binder (loc "jb" 313) ["int"])
      (MPrimAlt (MstgRep "int"))
      [ MstgAlt (MLitAlt (NumberLit "int" "0")) []
          (MApp j1Id [MVarArg jv2Id])
      , MstgAlt MDefaultAlt []
          (MApp goId [MVarArg jv2Id
                    , MLitArg (NumberLit "word" "5")
                    , MVarArg tokId]) ]
    coJ2Pos = MCase (MVar dsId) (binder (loc "je2" 314) ["int"])
      (MPrimAlt (MstgRep "int"))
      [MstgAlt MDefaultAlt [] coJ2Core]
-- (-) nested join passes the worker as an argument.
goBodyNestedArg :: MstgExpr
goBodyNestedArg = MCase (MVar dsId) (binder dwId ["int"]) (MPrimAlt (MstgRep "int"))
  [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (plusW dwId wId)
  , MstgAlt MDefaultAlt []
      (MLetNoEscape False
        [nestedJoinBind j1Id jvId "jumped-to" (MApp fnRId [MVarArg goId])]
        (wrapR (MApp j1Id [MVarArg dsId]) fId 105)) ]
runRec :: [MstgBinder] -> [String] -> [MstgBind] -> MstgExpr
       -> [MstgBind] -> Either String ProductionProgram
runRec = runRecW MLet
runRecN :: [MstgBinder] -> [String] -> [MstgBind] -> MstgExpr
        -> [MstgBind] -> Either String ProductionProgram
runRecN = runRecW MLetNoEscape
runRecW :: (Bool -> [MstgBind] -> MstgExpr -> MstgExpr)
        -> [MstgBinder] -> [String] -> [MstgBind] -> MstgExpr
        -> [MstgBind] -> Either String ProductionProgram
runRecW wrap params res binds body extra = case lowerProductionArchive [mkMod] of
    Left why -> Left why
    Right (classes, _) -> Right (ProductionProgram modName classes)
  where
    mkMod = MstgModule
      { mstgUnit = unitName, mstgName = modName, mstgTarget = "jvm25"
      , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
      , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
      , mstgItems = [MBindGroup False
          (extra ++ [funBind "entry" params res
            (wrap True binds body)])] }
bytesOf :: ProductionProgram -> String
bytesOf prog = map (toEnum . fromIntegral)
  (concatMap (BS.unpack . snd) (prodClasses prog))
has :: String -> Either String ProductionProgram -> Bool
has needle (Right prog) = needle `isInfixOf` bytesOf prog
has _ (Left _) = False
lacks :: String -> Either String ProductionProgram -> Bool
lacks needle r = case r of
  Right prog -> not (needle `isInfixOf` bytesOf prog)
  Left _ -> False
papFree :: Either String ProductionProgram -> Bool
papFree r = lacks "ghcjvm/rts/Pap" r && lacks "ghcjvm/rts/Apply" r
  && lacks "unsafeSharingEnv" r && lacks "apply1W" r
keepsPap :: Either String ProductionProgram -> Bool
keepsPap r = has "unsafeSharingEnv" r
checks :: [(String, Bool)]
checks =
  [ ("R-measured-go1-no-pap",
      papFree (runRec paramsR ["int"] [goBind "jumped-to" Nothing]
        satOuter []))
  , ("+outer-case-arm",
      papFree (runRec paramsR ["int"] [goBind "jumped-to" Nothing]
        (MCase (MVar wId) (binder (loc "sw" 10) ["int"])
          (MPrimAlt (MstgRep "int"))
          [MstgAlt MDefaultAlt [] satOuter]) []))
  , ("+same-name-diff-ordinal",
      papFree (runRec paramsR ["int"] [goBindBody goBodyShadow]
        satOuter []))
  , ("-reentrant-keeps-pap",
      keepsPap (runRec paramsR ["int"] [goBind "reentrant" Nothing]
        satOuter []))
  , ("-deadend-keeps-pap",
      keepsPap (runRec paramsR ["int"] [goBind "jumped-to" (Just True)]
        satOuter []))
  , ("-two-binds-keeps-pap",
      keepsPap (runRec paramsR ["int"]
        [goBind "jumped-to" Nothing, otherBind] satOuter []))
  , ("-no-worker-self-use-keeps-pap",
      keepsPap (runRec paramsR ["int"] [goBindBody goBodyNoSelf]
        satOuter []))
  , ("-void-only-captures-keeps-pap",
      keepsPap (runRec paramsR ["int"] [goBindBody goBodyNoCap]
        satOuter []))
  , ("-bare-escape-worker-keeps-pap",
      keepsPap (runRec paramsR ["lifted"] [goBindLifted] satOuter []))
  , ("-self-as-argument-keeps-pap",
      keepsPap (runRec paramsR ["int"] [goBindBody goBodyArg]
        satOuter [fnRBind]))
  , ("-suspended-let-rhs-keeps-pap",
      keepsPap (runRec paramsR ["int"] [goBindBody goBodyLetRhs]
        satOuter []))
  , ("-undersaturated-outer-keeps-pap",
      keepsPap (runRec paramsR ["lifted"] [goBind "jumped-to" Nothing]
        (MApp goId [MLitArg (NumberLit "int" "3")]) []))
  , ("-escaping-value-outer-keeps-pap",
      keepsPap (runRec paramsR ["lifted"] [goBind "jumped-to" Nothing]
        (MVar goId) []))
  , ("+cap-name-diff-ordinal",
      papFree (runRec paramsR ["int"] [goBindBody goBodyCapDiffOrd]
        satOuter []))
  , ("+noescape-let-measured-shape",
      papFree (runRecN paramsR ["int"] [goBind "jumped-to" Nothing]
        satOuter []))
  , ("-R-shadow-capture-alt-keeps-pap",
      keepsPap (runRec paramsR ["int"] [goBindBody goBodyCapAlt]
        satOuter []))
  , ("-shadow-capture-case-binder-keeps-pap",
      keepsPap (runRec paramsR ["int"] [goBindBody goBodyCapCase]
        satOuter []))
  , ("-shadow-capture-let-keeps-pap",
      keepsPap (runRec paramsR ["int"] [goBindBody goBodyCapLet]
        satOuter []))
  , ("-outer-case-shadows-capture-keeps-pap",
      keepsPap (runRec paramsR ["int"] [goBind "jumped-to" Nothing]
        outerCapCase []))
  , ("-outer-let-shadows-capture-keeps-pap",
      keepsPap (runRec paramsR ["int"] [goBind "jumped-to" Nothing]
        outerCapLet []))
  , ("-nested-free-self-keeps-pap",
      keepsPap (runRec paramsR ["int"] [goBindBody goBodyNestedFree]
        satOuter []))
  , ("R-nested-join-captures-self-no-pap",
      papFree (runRecN paramsR ["int"] [goBindBody goBodyNestedJoin]
        satOuter []))
  , ("+nested-join-depth2-no-pap",
      papFree (runRecN paramsR ["int"] [goBindBody goBodyNestedJoin2]
        satOuter []))
  , ("R-unused-nested-self-call-keeps-pap",
      keepsPap (runRecN paramsR ["int"] [goBindBody unusedNestedJoin] satOuter []))
  , ("+jump-from-tail-case",
      papFree (runRecN paramsR ["int"] [goBindBody nestedTailCase] satOuter []))
  , ("-nested-scrutinee-keeps-pap",
      keepsPap (runRecN paramsR ["int"] [goBindBody scrutNestedJoin] satOuter []))
  , ("-nested-reentrant-keeps-pap",
      keepsPap (runRecN paramsR ["int"] [goBindBody goBodyNestedReentrant]
        satOuter []))
  , ("-nested-self-as-argument-keeps-pap",
      keepsPap (runRecN paramsR ["int"] [goBindBody goBodyNestedArg]
        satOuter [fnRBind]))
  , ("-nested-expansion-widens-keeps-pap",
      keepsPap (runRecN paramsR ["int"]
        [goBindBody (goBodyNestedJoinWide [goId])] satOuter []))
  , ("-nested-expansion-stale-free-keeps-pap",
      keepsPap (runRecN paramsR ["int"]
        [goBindBody (goBodyNestedJoinWide [goId, wId])] satOuter []))
  , ("+nested-expansion-replaces-self-lane-no-pap",
      papFree (runRecN paramsR ["int"]
        [goBindBody (goBodyNestedJoinRealW [goId, wId])] satOuter []))
  , ("-nested-cotarget-expansion-widens-keeps-pap",
      keepsPap (runRecN paramsR ["int"]
        [goBindBody (goBodyNestedJoinCoTarget False)] satOuter []))
  , ("+nested-cotarget-expansion-covered-no-pap",
      papFree (runRecN paramsR ["int"]
        [goBindBody (goBodyNestedJoinCoTarget True)] satOuter []))
  ]
main :: IO ()
main = do
  let fails = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) fails
  unless (null fails) exitFailure
  putStrLn ("JvmProductionRecursiveJoinCheck ok=" ++ show (length checks))
