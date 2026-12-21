-- SPDX-License-Identifier: Apache-2.0
-- | Stream-fold (cf) fusion triad (INV-QUAL-007).
--
-- * regression: canonical chain whose producer guard returns @[]@
--   on @False@ (not a @False@ constructor) with a concrete prefix.
--   Pre-fix it declined (and the module did not typecheck:
--   'MstgBind' vs 'MstgBinder'); post-fix it fuses, prefix kept
--   ending in a fresh nil, result FV-closed.
-- * positives (@+@): that chain, and the prefix-empty chain.
-- * negatives (@-@): a user-written recursive worker in place of
--   the canonical parts, and an escaped producer as init argument;
--   neither fuses (no @$cfGo@ fresh name), whatever the
--   producer-only fusion does.
-- * regression (@-@, escaped local): the tail site nested inside a
--   let-bound closure, a scrutinee, or a thunk. Pre-fix the rewrite
--   matched at any depth, the discarded case binder went free and
--   capture recomputation propagated it to the top-level entry
--   (unsupported top-level closure in production); post-fix none
--   fuses and the result stays FV-closed. A positive reaches the
--   tail site through a let body whose binds use the head.
-- * regressions (surviving binders): a tail site whose removed
--   case binder reappears as an accumulator argument (@case ys
--   of b -> go b b@), a prefix cell passed as the accumulator
--   (@go p p@) or reached through the exit body/captures, and a
--   step function bound by a producer seed let. Pre-fix each
--   fused with the binder free or truncated; post-fix none
--   fuses. Positives: the accumulator is the head (substituted),
--   the prefix is only the spine argument, and the step is the
--   external canonical one (the cases above).
-- * regression+positives (top-level fold): the consumer floated
--   to a closed top-level strict fold (spine + one unboxed-@int@
--   accumulator/result, nil returning the accumulator), applied
--   once at the end of a producer chain carrying the @Int@
--   positivity guard, with and without a concrete prefix.
--   Pre-fix it declined (no local exit/loop joins; the guard is
--   not the @Bool@ form); post-fix it fuses through the existing
--   local-chain proof, FV-closed, the top fold bind preserved,
--   fresh @$cfTopExit@ present. Negatives: nil returning a literal
--   instead of the accumulator, the spine top as the initial
--   accumulator, a recursive call in a scrutinee, a capturing
--   fold, a wrong guard operator, and the accumulator rebound as
--   the tail-case binder; none fuses.
-- * regression+positive (tail join): the tail site inside a
--   non-recursive one-parameter let-no-escape @"jumped-to"@ join
--   capturing the spine and loop, applied in tail position (the
--   production word-bitops shape), including from two mutually
--   exclusive case branches. Pre-fix it declined (binds got
--   substitution only, and a second branch use was rejected);
--   post-fix it fuses FV-closed. Negatives: the same join under a
--   plain let, with two parameters, used as an argument, used in
--   a scrutinee, used twice (thunk + tail), used as an argument in
--   one exclusive branch, or applied with the wrong arity.
-- * strict-next sinking: the step is a closed total scalar chain
--   (@timesWord64#@ then @plusWord64#@ to the same constructor);
--   branches casing the head to that scalar construct the next
--   value strictly and the @$cfNext@ thunk bind disappears.
--   Negatives keep the thunk: a partial (@remWord64#@) step, an
--   open step capturing a local, a step on another type, and a
--   consumer that never cases the head.
-- * regression+positives (guard/internal-binder collision): the
--   producer guard case binder shares an identity with a binder
--   internal to the floated consumer body (its tail-case binder, or
--   the scalar pattern binder of its head case) in a disjoint
--   top-level scope. Pre-963 the complete-disjointness audit
--   declined the site, although renaming the consumer-internal
--   locals against the caller scope before composition makes the
--   spliced copies capture-free; post-963 both fuse FV-closed.
--   Negative counterpart: the guard binder sharing an identity
--   with a consumer parameter (the spine tail, like the existing
--   accumulator cases) still declines, since parameters are not
--   consumer-internal locals and are never renamed.
-- * regression (synthetic supply threading): the guard-colliding
--   fixture above renames one consumer-internal binder before
--   copying, so every synthetic @$cfTopExit@/@$cfGo@/@$cfN@
--   ordinal in its fused output is exactly one greater than in
--   the structurally identical noncolliding control at the same
--   maximum outer ordinal (the renamed binder takes the
--   pre-threading fresh base, the synthetics the threaded one).
--   With a fixed fresh base both fuse but no ordinal advances.
-- * regression (exact final value): a chain computing
--   @a = y + 1@, @b = a + 1@ but returning @W64# a@ must not sink
--   (the sink would wrongly return @b@); the identity chain
--   @W64# y@ sinks with no primops. A mixed consumer (sunk scalar
--   arm beside a live fallback arm) keeps the entry @$cfNext@
--   bind exactly for the surviving arm, and an unwired
--   @negateWord64#@ step keeps the thunk.
module Main (main) where
import Data.List (isInfixOf, isPrefixOf)
import MstgAst
import MstgLint (hasRepDrift)
import MstgOptGeneral (fuseCountedIterate, isFvClosed)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)
liftedR, intR :: MstgRep
liftedR = MstgRep "lifted"
intR = MstgRep "int"
ghcId :: String -> String -> String -> MstgIdent
ghcId m k n = MstgIdent (Just "ghc-internal") (Just m) k n Nothing Nothing
boolT, intT, listT, falseC, trueC, nilC, consC, iHashC, word64T, w64C :: MstgIdent
boolT = ghcId "GHC.Internal.Types" "t" "Bool"
intT = ghcId "GHC.Internal.Types" "t" "Int"
listT = ghcId "GHC.Internal.Types" "t" "List"
falseC = ghcId "GHC.Internal.Types" "d" "False"
trueC = ghcId "GHC.Internal.Types" "d" "True"
nilC = ghcId "GHC.Internal.Types" "d" "[]"
consC = ghcId "GHC.Internal.Types" "d" ":"
iHashC = ghcId "GHC.Internal.Types" "d" "I#"
word64T = ghcId "GHC.Internal.Word" "t" "Word64"
w64C = ghcId "GHC.Internal.Word" "d" "W64#"
word64R :: MstgRep
word64R = MstgRep "word64"
iterateG, takeG, dropG, stepG, headG, initG, entryG :: MstgIdent
iterateG = ghcId "GHC.Internal.List" "v" "iterate"
takeG = ghcId "GHC.Internal.List" "v" "$wunsafeTake"
dropG = ghcId "GHC.Internal.List" "v" "$wunsafeDrop"
stepG = MstgIdent (Just "t") (Just "T") "v" "step" Nothing Nothing
foldG, kernG :: MstgIdent
foldG = MstgIdent (Just "t") (Just "T") "v" "foldTop" Nothing Nothing
kernG = MstgIdent (Just "t") (Just "T") "v" "kernTop" Nothing Nothing
headG = MstgIdent (Just "t") (Just "T") "v" "head" Nothing Nothing
initG = MstgIdent (Just "t") (Just "T") "v" "init" Nothing Nothing
entryG = MstgIdent (Just "t") (Just "T") "v" "wEntry" Nothing Nothing
loc :: String -> Integer -> MstgBinder
loc n o = MstgBinder (localIdent n o) [liftedR] Nothing
locI :: String -> Integer -> MstgBinder
locI n o = MstgBinder (localIdent n o) [intR] Nothing
locW :: String -> Integer -> MstgBinder
locW n o = MstgBinder (localIdent n o) [word64R] Nothing
lid :: MstgBinder -> MstgIdent
lid = binderIdent
dataCons :: [MstgDataCon]
dataCons = [ MstgDataCon nilC listT 0 0 (FieldReps []), MstgDataCon consC listT 1 2 (FieldReps [liftedR, liftedR])
            , MstgDataCon falseC boolT 0 0 (FieldReps []), MstgDataCon trueC boolT 1 0 (FieldReps [])
            , MstgDataCon iHashC intT 0 1 (FieldReps [intR]), MstgDataCon w64C word64T 0 1 (FieldReps [word64R]) ]
tyCons :: [MstgTyCon]
tyCons = [MstgTyCon listT [(nilC, 0), (consC, 1)], MstgTyCon boolT [(falseC, 0), (trueC, 1)], MstgTyCon intT [(iHashC, 0)], MstgTyCon word64T [(w64C, 0)]]
externals :: [MstgExternal]
externals = [ MstgExternal iterateG 2 "function" "iterate" (Just [liftedR]) Nothing
            , MstgExternal takeG 2 "function" "$wunsafeTake" (Just [liftedR]) Nothing ]
canonInner :: MstgExpr
canonInner = let sat2 = loc "sat2" 25; v1 = loc "v1" 26; v2 = loc "v2" 27; seed = loc "seed" 1; nB = locI "n" 4
             in MLet False [MstgBind sat2 (MClosure "updatable" "current" [lid seed] [] (MApp stepG [MVarArg (lid seed)]) (Just [liftedR]) Nothing)]
                  (MCase (MApp iterateG [MVarArg stepG, MVarArg (lid sat2)]) v1 (MAlgAlt listT)
                     [MstgAlt MDefaultAlt [] (MCase (MApp dropG [MLitArg (NumberLit "int" "1"), MVarArg (lid v1)]) v2 (MAlgAlt listT)
                        [MstgAlt MDefaultAlt [] (MApp takeG [MVarArg (lid nB), MVarArg (lid v2)])])])
workerInner :: MstgExpr
workerInner = let wB = loc "wassistant" 30; xB = loc "wx" 31
              in MLet True [MstgBind wB (MClosure "reentrant" "current" [] [xB] (MApp stepG [MVarArg (lid xB)]) Nothing Nothing)]
                   (MApp (lid wB) [MLitArg (NumberLit "int" "1"), MVarArg (lid (loc "seed" 1))])
-- | Consumer bodies by shape. The tail site is
-- @case ys of _ -> go ys' acc@; variants nest it in positions the
-- rewrite must refuse (a let-bound closure, a scrutinee, a thunk)
-- or reach it through a let body whose binds use the head.
stdCons, nestedCons, scrutCons, thunkCons, letBodyCons, selfAccCons, headAccCons
  :: MstgBinder -> MstgBinder -> MstgBinder -> MstgBinder -> MstgBinder -> MstgExpr
stdCons _yB ysB goB accB ysCaseB =
  MCase (MVar (lid ysB)) ysCaseB (MAlgAlt listT)
    [MstgAlt MDefaultAlt [] (MApp (lid goB) [MVarArg (lid ysCaseB), MVarArg (lid accB)])]
nestedCons yB ysB goB accB ysCaseB =
  MLet False [MstgBind satB (MClosure "updatable" "current" [lid ysB, lid accB] [] (stdCons yB ysB goB accB ysCaseB) (Just [liftedR]) Nothing)]
       (stdCons yB ysB goB accB ysCaseB)
  where satB = loc "sat" 31
scrutCons yB ysB goB accB ysCaseB =
  MCase (stdCons yB ysB goB accB ysCaseB) (loc "w2" 32) (MAlgAlt listT)
    [MstgAlt MDefaultAlt [] (MApp headG [MVarArg (lid (loc "w2" 32))])]
thunkCons yB ysB goB accB ysCaseB =
  MLet False [MstgBind cellB (MThunk (stdCons yB ysB goB accB ysCaseB))]
       (MApp headG [MVarArg (lid cellB)])
  where cellB = loc "cell" 33
letBodyCons yB ysB goB accB ysCaseB =
  MLet False [MstgBind eB (MClosure "updatable" "current" [lid yB] [] (MApp stepG [MVarArg (lid yB)]) (Just [liftedR]) Nothing)]
       (stdCons yB ysB goB accB ysCaseB)
  where eB = loc "e" 34
-- | The removed tail-case binder survives as the accumulator.
selfAccCons _yB ysB goB _accB ysCaseB =
  MCase (MVar (lid ysB)) ysCaseB (MAlgAlt listT)
    [MstgAlt MDefaultAlt [] (MApp (lid goB) [MVarArg (lid ysCaseB), MVarArg (lid ysCaseB)])]
-- | Positive counterpart: the accumulator is the head binder,
-- which the rewrite substitutes (list mode keeps it under the
-- cons alternative that binds it).
headAccCons yB ysB goB _accB ysCaseB =
  MCase (MVar (lid ysB)) ysCaseB (MAlgAlt listT)
    [MstgAlt MDefaultAlt [] (MApp (lid goB) [MVarArg (lid ysCaseB), MVarArg (lid yB)])]
-- | Producer whose step function is bound by a seed let: the fused
-- loop body calls the step from outside those lets, so this must
-- decline (the external step of 'canonInner' is the positive).
localFInner :: MstgExpr
localFInner = let fB = loc "stepF" 35; sat2 = loc "sat2" 25; v1 = loc "v1" 26; v2 = loc "v2" 27; seed = loc "seed" 1; nB = locI "n" 4
              in MLet False [MstgBind fB (MClosure "updatable" "current" [lid seed] [] (MApp stepG [MVarArg (lid seed)]) (Just [liftedR]) Nothing)]
                   (MLet False [MstgBind sat2 (MClosure "updatable" "current" [lid fB, lid seed] [] (MApp (lid fB) [MVarArg (lid seed)]) (Just [liftedR]) Nothing)]
                      (MCase (MApp iterateG [MVarArg (lid fB), MVarArg (lid sat2)]) v1 (MAlgAlt listT)
                         [MstgAlt MDefaultAlt [] (MCase (MApp dropG [MLitArg (NumberLit "int" "1"), MVarArg (lid v1)]) v2 (MAlgAlt listT)
                            [MstgAlt MDefaultAlt [] (MApp takeG [MVarArg (lid nB), MVarArg (lid v2)])])]))
-- | The tail site inside a one-parameter @"jumped-to"@ join that
-- cases its parameter before reaching the site, capturing spine,
-- loop, and accumulator exactly. Continuation kinds: 0 = saturated
-- tail application; 1 = join passed as an argument; 2 = join
-- applied in a scrutinee; 3 = a thunk use plus a tail use;
-- 4 = saturated tail applications in both branches of a case on
-- the accumulator; 5 = a tail use in one branch and an argument
-- use in the other; 6 = a two-argument application in tail position.
joinCons :: Bool -> Int -> Int
         -> MstgBinder -> MstgBinder -> MstgBinder -> MstgBinder -> MstgBinder -> MstgExpr
joinCons noEsc nPar contKind yB ysB goB accB ysCaseB =
  let jb = loc "jtail" 42; pB = locI "jarg" 40; p2B = locI "jarg2" 43; pbB = loc "jbcase" 41
      params = if nPar == 1 then [pB] else [pB, p2B]
      jbody = MCase (MVar (lid pB)) pbB (MPrimAlt intR)
                [MstgAlt MDefaultAlt [] (stdCons yB ysB goB accB ysCaseB)]
      jbind = MstgBind jb (MClosure "jumped-to" "current" [lid ysB, lid goB, lid accB] params jbody (Just [liftedR]) Nothing)
      app1 = MApp (lid jb) (if nPar == 1 then [MLitArg (NumberLit "int" "0")] else [MLitArg (NumberLit "int" "0"), MLitArg (NumberLit "int" "1")])
      cont = case contKind of
               0 -> app1
               1 -> MApp headG [MVarArg (lid jb)]
               2 -> MCase app1 (loc "jw" 44) (MAlgAlt listT)
                      [MstgAlt MDefaultAlt [] (MApp headG [MVarArg (lid (loc "jw" 44))])]
               4 -> MCase (MVar (lid accB)) (loc "jcase" 46) (MAlgAlt boolT)
                      [MstgAlt (MDataAlt trueC) [] app1, MstgAlt (MDataAlt falseC) [] app1]
               5 -> MCase (MVar (lid accB)) (loc "jcase" 47) (MAlgAlt boolT)
                      [MstgAlt (MDataAlt trueC) [] app1
                      , MstgAlt (MDataAlt falseC) [] (MApp headG [MVarArg (lid jb)])]
               6 -> MApp (lid jb) [MLitArg (NumberLit "int" "0"), MLitArg (NumberLit "int" "1")]
               _ -> MLet False [MstgBind (loc "jcell" 45) (MThunk app1)] app1
   in if noEsc then MLetNoEscape False [jbind] cont else MLet False [jbind] cont
mkModule :: String -> MstgExpr -> MstgIdent -> Bool
         -> (MstgBinder -> MstgBinder -> MstgBinder -> MstgBinder -> MstgBinder -> MstgExpr)
         -> MstgModule
mkModule name inner initId usePrefix consOf =
  mkModuleV name inner initId usePrefix consOf (\_ i -> i) (\_ etaB -> ([], MVar (lid etaB)))
-- | As 'mkModule', with the accumulator argument of the entry call
-- chosen from the spine top identity, and the exit closure's
-- capture list/body chosen from the prefix binder and its parameter.
mkModuleV :: String -> MstgExpr -> MstgIdent -> Bool
          -> (MstgBinder -> MstgBinder -> MstgBinder -> MstgBinder -> MstgBinder -> MstgExpr)
          -> (MstgIdent -> MstgIdent -> MstgIdent)
          -> (MstgBinder -> MstgBinder -> ([MstgIdent], MstgExpr))
          -> MstgModule
mkModuleV name inner initId usePrefix consOf initOf exitOf =
  mkModuleVG name inner initId usePrefix consOf initOf exitOf (loc "wild2" 23)
-- | As 'mkModuleV', with the producer guard's count-case binder
-- chosen by the caller (the collision negative reuses the consumer
-- accumulator identity for it, in a disjoint scope).
mkModuleVG :: String -> MstgExpr -> MstgIdent -> Bool
           -> (MstgBinder -> MstgBinder -> MstgBinder -> MstgBinder -> MstgBinder -> MstgExpr)
           -> (MstgIdent -> MstgIdent -> MstgIdent)
           -> (MstgBinder -> MstgBinder -> ([MstgIdent], MstgExpr))
           -> MstgBinder -> MstgModule
mkModuleVG name inner initId usePrefix consOf initOf exitOf cntCaseB = MstgModule "t" name "jvm25" "3.0" [] [] dataCons tyCons externals [MBindGroup False [entryBind]]
  where
    seedB = loc "seed" 1; cntB = loc "count" 2; lvlB = loc "lvl" 3; nB = locI "n" 4
    prodB = loc "prod" 11; p1B = loc "p1" 12; exitB = loc "exit" 13; etaB = loc "eta" 14
    goB = loc "go1" 15; dsB = loc "ds" 16; accB = loc "acc" 17; wildB = loc "wild" 18
    yB = loc "y" 19; ysB = loc "ys" 20; ysCaseB = loc "ys1" 21; lvlCaseB = loc "wild1" 22
    wwB = locI "ww" 24
    prodBody = MCase (MVar (lid lvlB)) lvlCaseB (MAlgAlt boolT)
                 [MstgAlt (MDataAlt falseC) [] (MCon nilC []), MstgAlt (MDataAlt trueC) []
                    (MCase (MVar (lid cntB)) cntCaseB (MAlgAlt intT) [MstgAlt (MDataAlt iHashC) [wwB] inner])]
    prodBind = MstgBind prodB (MClosure "updatable" "current" [lid seedB, lid cntB, lid lvlB] [] prodBody (Just [liftedR]) Nothing)
    prefixBind = MstgBind p1B (MConRhs "current" consC [MVarArg headG, MVarArg (lid prodB)] Nothing)
    topId = if usePrefix then lid p1B else lid prodB
    (exitFreeVars, exitBodyExpr) = exitOf p1B etaB
    exitBind = MstgBind exitB (MClosure "jumped-to" "current" exitFreeVars [etaB] exitBodyExpr (Just [liftedR]) Nothing)
    consBody = consOf yB ysB goB accB ysCaseB
    goBody = MCase (MVar (lid dsB)) wildB (MAlgAlt listT)
               [MstgAlt (MDataAlt nilC) [] (MApp (lid exitB) [MVarArg (lid accB)]), MstgAlt (MDataAlt consC) [yB, ysB] consBody]
    goBind = MstgBind goB (MClosure "jumped-to" "current" [lid goB] [dsB, accB] goBody (Just [liftedR]) Nothing)
    afterProd = MLetNoEscape False [exitBind] (MLetNoEscape True [goBind] (MApp (lid goB) [MVarArg topId, MVarArg (initOf topId initId)]))
    chainBody = if usePrefix then MLet False [prodBind] (MLet False [prefixBind] afterProd) else MLet False [prodBind] afterProd
    entryBind = MstgBind (MstgBinder entryG [liftedR] (Just False)) (MThunk (MLet False
                  [MstgBind seedB (MThunk (MLit (NumberLit "int" "0"))), MstgBind cntB (MThunk (MLit (NumberLit "int" "3")))
                  , MstgBind lvlB (MThunk (MCon trueC [])), MstgBind nB (MThunk (MLit (NumberLit "int" "5")))] chainBody))
-- | Top-level-fold consumer bodies. The accumulator is computed
-- by an eager primop case, then the strict spine tail site calls
-- the top fold; variants move the recursive call to a scrutinee
-- or rebound the accumulator as the tail-case binder.
topStdCons, topHeadAccCons, topScrutCons
  :: MstgBinder -> MstgBinder -> MstgBinder -> MstgBinder -> MstgBinder -> MstgExpr
topStdCons _yB ysB goB accB ysCaseB =
  MCase (MOp (MPrimOp "+#") [MVarArg (lid accB), MLitArg (NumberLit "int" "1")] [intR] Nothing)
    (locI "accNext" 56) (MPrimAlt intR)
    [MstgAlt MDefaultAlt [] (MCase (MVar (lid ysB)) ysCaseB (MAlgAlt listT)
        [MstgAlt MDefaultAlt [] (MApp (lid goB) [MVarArg (lid ysCaseB), MVarArg (lid (locI "accNext" 56))])])]
topHeadAccCons yB ysB goB accB ysCaseB =
  MCase (MOp (MPrimOp "+#") [MVarArg (lid accB), MLitArg (NumberLit "int" "1")] [intR] Nothing)
    (locI "accNext" 56) (MPrimAlt intR)
    [MstgAlt MDefaultAlt [] (MCase (MVar (lid ysB)) ysCaseB (MAlgAlt listT)
        [MstgAlt MDefaultAlt [] (MApp (lid goB) [MVarArg (lid ysCaseB), MVarArg (lid yB)])])]
topScrutCons _yB ysB goB accB _ysCaseB =
  MCase (MApp (lid goB) [MVarArg (lid ysB), MVarArg (lid accB)]) (loc "tw" 57) (MAlgAlt listT)
    [MstgAlt MDefaultAlt [] (MVar (lid accB))]
-- | Lifted-accumulator counterparts: the head (lifted) is the new
-- accumulator, and the rebound variant rebinds the accumulator
-- itself as the tail-case binder. Both case binders are lifted,
-- matching the list scrutinee, so neither fixture is ill-typed in
-- representation; the rebound one is blocked by the rebound audit.
topLiftHeadCons, topLiftReboundCons
  :: MstgBinder -> MstgBinder -> MstgBinder -> MstgBinder -> MstgBinder -> MstgExpr
topLiftHeadCons yB ysB goB _accB ysCaseB =
  MCase (MVar (lid ysB)) ysCaseB (MAlgAlt listT)
    [MstgAlt MDefaultAlt [] (MApp (lid goB) [MVarArg (lid ysCaseB), MVarArg (lid yB)])]
topLiftReboundCons _yB ysB goB accB _ysCaseB =
  MCase (MVar (lid ysB)) accB (MAlgAlt listT)
    [MstgAlt MDefaultAlt [] (MApp (lid goB) [MVarArg (lid accB), MVarArg (lid accB)])]
-- | Top consumer casing the head to its @Word64@ scalar payload
-- before the tail site (the production word shape): the scalar
-- pattern binder is internal to the consumer body, so a producer
-- guard binder sharing its identity is a caller-scope collision
-- the pre-composition renaming resolves, not a parameter clash.
topScalarCons :: MstgBinder -> MstgBinder -> MstgBinder -> MstgBinder -> MstgBinder -> MstgExpr
topScalarCons yB ysB goB accB ysCaseB =
  MCase (MVar (lid yB)) (loc "scalarCaseT" 66) (MAlgAlt word64T)
    [MstgAlt (MDataAlt w64C) [locW "wScalarT" 67]
       (MCase (MVar (lid ysB)) ysCaseB (MAlgAlt listT)
          [MstgAlt MDefaultAlt [] (MApp (lid goB) [MVarArg (lid ysCaseB), MVarArg (lid accB)])])]
-- | Module whose producer chain (with the @Int@ positivity guard
-- over the given operator) ends in one application of a top-level
-- strict fold: parameters spine + unboxed-@int@ accumulator,
-- result @int@, nil alternative from 'nilOf', the fold capturing
-- the kernel seed iff 'foldCaptures', initial accumulator from
-- 'initOf', optional concrete prefix cell.
mkTopModule :: String -> Bool -> Bool -> String
            -> (MstgIdent -> MstgArg) -> (MstgBinder -> MstgExpr)
            -> (MstgBinder -> MstgBinder -> MstgBinder -> MstgBinder -> MstgBinder -> MstgExpr)
            -> MstgModule
mkTopModule name usePrefix foldCaptures guardOp initOf nilOf consOf =
  mkTopModuleG name usePrefix foldCaptures guardOp initOf nilOf consOf
    (locI "accT" 51) [intR] (locI "wwT" 64) (loc "cntCase" 63) canonInner
-- | As 'mkTopModule', with the accumulator binder and result lane,
-- the producer guard's payload and count-case binders, and the
-- producer inner expression chosen by the caller. The lifted and
-- collision fixtures share this builder; the producer capture list
-- declares every kern local its body references (@seed@, @count@,
-- and the take count @n@ the inner expression passes).
mkTopModuleG :: String -> Bool -> Bool -> String
             -> (MstgIdent -> MstgArg) -> (MstgBinder -> MstgExpr)
             -> (MstgBinder -> MstgBinder -> MstgBinder -> MstgBinder -> MstgBinder -> MstgExpr)
             -> MstgBinder -> [MstgRep] -> MstgBinder -> MstgBinder -> MstgExpr
             -> MstgModule
mkTopModuleG name usePrefix foldCaptures guardOp initOf nilOf consOf accB resReps wwB cntCaseB inner =
  MstgModule "t" name "jvm25" "3.0" [] [] dataCons tyCons externals
    [MBindGroup False [kernBind, foldBind]]
  where
    seedB = loc "seed" 1; cntB = loc "count" 2; nB = locI "n" 4
    prodB = loc "prod" 11; p1B = loc "p1" 12
    dsB = loc "dsT" 50; dsCaseB = loc "dsCaseT" 52
    yB = loc "yT" 53; ysB = loc "ysT" 54; ysCaseB = loc "ysCaseT" 55
    ltB = locI "lt" 65
    foldB = MstgBinder foldG [liftedR] (Just False)
    kernB = MstgBinder kernG [liftedR] (Just False)
    prodBody = MCase (MVar (lid cntB)) cntCaseB (MAlgAlt intT)
                 [MstgAlt (MDataAlt iHashC) [wwB]
                    (MCase (MOp (MPrimOp guardOp)
                                [MLitArg (NumberLit "int" "0"), MVarArg (lid wwB)] [intR] Nothing)
                           ltB (MPrimAlt intR)
                           [MstgAlt MDefaultAlt [] (MCon nilC [])
                           , MstgAlt (MLitAlt (NumberLit "int" "1")) [] inner])]
    prodBind = MstgBind prodB (MClosure "updatable" "current" [lid seedB, lid cntB, lid nB] [] prodBody (Just [liftedR]) Nothing)
    prefixBind = MstgBind p1B (MConRhs "current" consC [MVarArg headG, MVarArg (lid prodB)] Nothing)
    topId = if usePrefix then lid p1B else lid prodB
    siteBody = MApp foldG [MVarArg topId, initOf topId]
    site = if usePrefix
           then MLet False [prodBind] (MLet False [prefixBind] siteBody)
           else MLet False [prodBind] siteBody
    kernBind = MstgBind kernB (MClosure "reentrant" "current" [] [cntB, seedB, nB] site (Just [intR]) Nothing)
    foldBody = MCase (MVar (lid dsB)) dsCaseB (MAlgAlt listT)
                 [MstgAlt (MDataAlt nilC) [] (nilOf accB)
                 , MstgAlt (MDataAlt consC) [yB, ysB] (consOf yB ysB foldB accB ysCaseB)]
    foldFree = if foldCaptures then [lid seedB] else []
    foldBind = MstgBind foldB (MClosure "reentrant" "current" foldFree [dsB, accB] foldBody (Just resReps) Nothing)
-- | Lifted-accumulator top fold: the accumulator binder and result
-- are lifted, so guard case binders (also lifted) can collide with
-- it by identity, and the head is a valid new accumulator.
mkTopLiftModule :: String -> Bool -> String
                -> (MstgIdent -> MstgArg) -> (MstgBinder -> MstgExpr)
                -> (MstgBinder -> MstgBinder -> MstgBinder -> MstgBinder -> MstgBinder -> MstgExpr)
                -> MstgModule
mkTopLiftModule name usePrefix guardOp initOf nilOf consOf =
  mkTopModuleG name usePrefix False guardOp initOf nilOf consOf
    (loc "accT" 51) [liftedR] (locI "wwT" 64) (loc "cntCase" 63) canonInner
posTopPrefix, posTopEmpty, posTopHeadAcc, negTopNilLit, negTopInitTop :: MstgModule
negTopScrut, negTopCaptured, negTopGuard, negTopRebound :: MstgModule
negTopHeadAccInt, negTopGuardCntCase, negTopBeforeCollide, negTopInitBig :: MstgModule
posTopPrefix = mkTopModule "CfPosTopPrefix" True False "<#" (\_ -> MLitArg (NumberLit "int" "0")) (\a -> MVar (lid a)) topStdCons
posTopEmpty = mkTopModule "CfPosTopEmpty" False False "<#" (\_ -> MLitArg (NumberLit "int" "0")) (\a -> MVar (lid a)) topStdCons
posTopHeadAcc = mkTopLiftModule "CfPosTopHeadAcc" True "<#" (\_ -> MVarArg (lid (loc "seed" 1))) (\a -> MVar (lid a)) topLiftHeadCons
negTopNilLit = mkTopModule "CfNegTopNilLit" True False "<#" (\_ -> MLitArg (NumberLit "int" "0")) (\_ -> MLit (NumberLit "int" "0")) topStdCons
negTopInitTop = mkTopModule "CfNegTopInitTop" True False "<#" (\t -> MVarArg t) (\a -> MVar (lid a)) topStdCons
negTopScrut = mkTopModule "CfNegTopScrut" True False "<#" (\_ -> MLitArg (NumberLit "int" "0")) (\a -> MVar (lid a)) topScrutCons
negTopCaptured = mkTopModule "CfNegTopCaptured" True True "<#" (\_ -> MLitArg (NumberLit "int" "0")) (\a -> MVar (lid a)) topStdCons
negTopGuard = mkTopModule "CfNegTopGuard" True False "<=#" (\_ -> MLitArg (NumberLit "int" "0")) (\a -> MVar (lid a)) topStdCons
negTopRebound = mkTopLiftModule "CfNegTopRebound" True "<#" (\_ -> MVarArg (lid (loc "seed" 1))) (\a -> MVar (lid a)) topLiftReboundCons
negTopHeadAccInt = mkTopModule "CfNegTopHeadAccInt" True False "<#" (\_ -> MLitArg (NumberLit "int" "0")) (\a -> MVar (lid a)) topHeadAccCons
negTopGuardCntCase = mkTopModuleG "CfNegTopGuardCntCase" True False "<#" (\_ -> MVarArg (lid (loc "seed" 1))) (\a -> MVar (lid a)) topLiftHeadCons (loc "accT" 51) [liftedR] (locI "wwT" 64) (loc "accT" 51) canonInner
negTopBeforeCollide = mkTopModuleG "CfNegTopBeforeCollide" True False "<#" (\_ -> MLitArg (NumberLit "int" "0")) (\a -> MVar (lid a)) topStdCons (locI "accT" 51) [intR] (locI "wwT" 64) (loc "cntCase" 63) (MLet False [MstgBind (locI "accT" 51) (MThunk (MLit (NumberLit "int" "0")))] canonInner)
negTopInitBig = mkTopModule "CfNegTopInitBig" True False "<#" (\_ -> MLitArg (NumberLit "int" "99999999999999999999999999")) (\a -> MVar (lid a)) topStdCons
-- | Guard/internal-binder collision triad. The count-case binder
-- identity is chosen per fixture: the consumer tail-case binder
-- (@ysCaseT@ 55, internal to 'topStdCons'), the lifted case binder
-- of 'topScalarCons' (@scalarCaseT@ 66), and the spine-tail
-- parameter (@ysT@ 54, never renamed).
posTopGuardTailCase, posTopGuardScalarCase, negTopGuardSpineParam :: MstgModule
posTopGuardTailCase = mkTopModuleG "CfPosTopGuardTailCase" True False "<#" (\_ -> MLitArg (NumberLit "int" "0")) (\a -> MVar (lid a)) topStdCons (locI "accT" 51) [intR] (locI "wwT" 64) (loc "ysCaseT" 55) canonInner
posTopGuardScalarCase = mkTopModuleG "CfPosTopGuardScalarCase" True False "<#" (\_ -> MLitArg (NumberLit "int" "0")) (\a -> MVar (lid a)) topScalarCons (locI "accT" 51) [intR] (locI "wwT" 64) (loc "scalarCaseT" 66) canonInner
negScalarRepDrift :: MstgModule
negScalarRepDrift = mkTopModuleG "CfNegScalarRepDrift" True False "<#" (\_ -> MLitArg (NumberLit "int" "0")) (\a -> MVar (lid a)) topScalarCons (locI "accT" 51) [intR] (locI "wwT" 64) (loc "wScalarT" 67) canonInner
negTopGuardSpineParam = mkTopModuleG "CfNegTopGuardSpineParam" True False "<#" (\_ -> MLitArg (NumberLit "int" "0")) (\a -> MVar (lid a)) topStdCons (locI "accT" 51) [intR] (locI "wwT" 64) (loc "ysT" 54) canonInner
posPrefix, posEmpty, posLetBody, negWorker, negEscape, negNested, negScrut, negThunk :: MstgModule
posPrefix = mkModule "CfPosPrefix" canonInner initG True stdCons
posEmpty = mkModule "CfPosEmpty" canonInner initG False stdCons
posLetBody = mkModule "CfPosLetBody" canonInner initG True letBodyCons
negWorker = mkModule "CfNegWorker" workerInner initG True stdCons
negEscape = mkModule "CfNegEscape" canonInner (localIdent "prod" 11) True stdCons
negNested = mkModule "CfNegNested" canonInner initG True nestedCons
negScrut = mkModule "CfNegScrut" canonInner initG True scrutCons
negThunk = mkModule "CfNegThunk" canonInner initG True thunkCons
posJoin, posJoinExcl, negJoinPlain, negJoinTwoParam, negJoinArg, negJoinScrut, negJoinTwice :: MstgModule
negJoinBranchArg, negJoinArity :: MstgModule
posJoin = mkModule "CfPosJoin" canonInner initG True (joinCons True 1 0)
posJoinExcl = mkModule "CfPosJoinExcl" canonInner initG True (joinCons True 1 4)
negJoinPlain = mkModule "CfNegJoinPlain" canonInner initG True (joinCons False 1 0)
negJoinTwoParam = mkModule "CfNegJoinTwoParam" canonInner initG True (joinCons True 2 0)
negJoinArg = mkModule "CfNegJoinArg" canonInner initG True (joinCons True 1 1)
negJoinScrut = mkModule "CfNegJoinScrut" canonInner initG True (joinCons True 1 2)
negJoinTwice = mkModule "CfNegJoinTwice" canonInner initG True (joinCons True 1 3)
negJoinBranchArg = mkModule "CfNegJoinBranchArg" canonInner initG True (joinCons True 1 5)
negJoinArity = mkModule "CfNegJoinArity" canonInner initG True (joinCons True 1 6)
posTailHeadAcc, negTailSelfAcc, negLocalStepF, negLocalGuardAcc :: MstgModule
negLocalGuardAcc = mkModuleVG "CfNegLocalGuardAcc" canonInner initG True stdCons (\_ i -> i) (\_ etaB -> ([], MVar (lid etaB))) (loc "acc" 17)
negPrefixAsAcc, negExitBodyPrefix, negExitFreePrefix :: MstgModule
posTailHeadAcc = mkModule "CfPosTailHeadAcc" canonInner initG True headAccCons
negTailSelfAcc = mkModule "CfNegTailSelfAcc" canonInner initG True selfAccCons
negLocalStepF = mkModule "CfNegLocalStepF" localFInner initG True stdCons
negPrefixAsAcc = mkModuleV "CfNegPrefixAsAcc" canonInner initG True stdCons (\t _ -> t) (\_ etaB -> ([], MVar (lid etaB)))
negExitBodyPrefix = mkModuleV "CfNegExitBodyPrefix" canonInner initG True stdCons (\_ i -> i) (\pB _ -> ([], MVar (lid pB)))
negExitFreePrefix = mkModuleV "CfNegExitFreePrefix" canonInner initG True stdCons (\_ i -> i) (\pB etaB -> ([lid pB], MVar (lid etaB)))
-- | Step-function top binds for the sinking triad. The good step is
-- the closed total chain @W64# y -> W64# (1442695040888963407
-- plusWord64# (6364136223846793005 timesWord64# y))@; variants swap
-- the first primop for a partial one, capture a top-bound local, or
-- step on @Int#@ instead of @Word64@.
fBindGood, fBindPartial, fBindInt :: MstgBind
fBindEarly, fBindIdentity, fBindNegW64 :: MstgBind
fBindOpen, capBind :: MstgBind
fxB, fyB, fs1B, fs2B :: MstgBinder
fxB = loc "fx" 50; fyB = locW "fy" 51; fs1B = locW "fs1" 52; fs2B = locW "fs2" 53
fStepTop :: MstgBinder
fStepTop = MstgBinder stepG [liftedR] (Just True)
fOpCase :: String -> MstgArg -> MstgExpr
fOpCase op arg1 = MCase (MOp (MPrimOp op) [MLitArg (NumberLit "word64" "6364136223846793005"), arg1] [word64R] Nothing)
  fs1B (MPrimAlt word64R) [MstgAlt MDefaultAlt []
    (MCase (MOp (MPrimOp "plusWord64#") [MVarArg (lid fs1B), MLitArg (NumberLit "word64" "1442695040888963407")] [word64R] Nothing)
      fs2B (MPrimAlt word64R) [MstgAlt MDefaultAlt [] (MCon w64C [MVarArg (lid fs2B)])])]
fBodyOf :: MstgArg -> String -> MstgExpr
fBodyOf arg1 op = MCase (MVar (lid fxB)) (loc "fwild" 54) (MAlgAlt word64T)
  [MstgAlt (MDataAlt w64C) [fyB] (fOpCase op arg1)]
fBindGood = MstgBind fStepTop (MClosure "reentrant" "dont-care" [] [fxB] (fBodyOf (MVarArg (lid fyB)) "timesWord64#") (Just [liftedR]) Nothing)
fBindPartial = MstgBind fStepTop (MClosure "reentrant" "dont-care" [] [fxB] (fBodyOf (MVarArg (lid fyB)) "remWord64#") (Just [liftedR]) Nothing)
capB :: MstgBinder
capB = loc "fcap" 55
capBind = MstgBind capB (MThunk (MLit (NumberLit "word64" "7")))
fBindOpen = MstgBind fStepTop (MClosure "reentrant" "dont-care" [lid capB] [fxB] (fBodyOf (MVarArg (lid capB)) "timesWord64#") (Just [liftedR]) Nothing)
fBindInt = MstgBind fStepTop (MClosure "reentrant" "dont-care" [] [fxB]
  (MCase (MVar (lid fxB)) (loc "fwild" 54) (MAlgAlt intT)
    [MstgAlt (MDataAlt iHashC) [locI "fy" 51]
      (MCase (MOp (MPrimOp "+#") [MVarArg (lid (locI "fy" 51)), MLitArg (NumberLit "int" "1")] [intR] Nothing)
        (locI "fs1" 52) (MPrimAlt intR) [MstgAlt MDefaultAlt [] (MCon iHashC [MVarArg (lid (locI "fs1" 52))])])])
  (Just [liftedR]) Nothing)
-- | Exact-final-value counterexample: @a = y + 1@, @b = a + 1@,
-- returns @W64# a@. Sinking it as the last step would return @b@.
fBindEarly = MstgBind fStepTop (MClosure "reentrant" "dont-care" [] [fxB]
  (MCase (MVar (lid fxB)) (loc "fwild" 54) (MAlgAlt word64T)
    [MstgAlt (MDataAlt w64C) [fyB]
      (MCase (MOp (MPrimOp "plusWord64#") [MVarArg (lid fyB), MLitArg (NumberLit "word64" "1")] [word64R] Nothing)
        fs1B (MPrimAlt word64R) [MstgAlt MDefaultAlt []
          (MCase (MOp (MPrimOp "plusWord64#") [MVarArg (lid fs1B), MLitArg (NumberLit "word64" "1")] [word64R] Nothing)
            fs2B (MPrimAlt word64R) [MstgAlt MDefaultAlt [] (MCon w64C [MVarArg (lid fs1B)])])])])
  (Just [liftedR]) Nothing)
-- | Identity step @W64# y -> W64# y@: exact final value is the
-- initial scalar, no primop steps.
fBindIdentity = MstgBind fStepTop (MClosure "reentrant" "dont-care" [] [fxB]
  (MCase (MVar (lid fxB)) (loc "fwild" 54) (MAlgAlt word64T)
    [MstgAlt (MDataAlt w64C) [fyB] (MCon w64C [MVarArg (lid fyB)])])
  (Just [liftedR]) Nothing)
-- | Unwired unary step: @negateWord64#@ has no exact lane wiring.
fBindNegW64 = MstgBind fStepTop (MClosure "reentrant" "dont-care" [] [fxB]
  (MCase (MVar (lid fxB)) (loc "fwild" 54) (MAlgAlt word64T)
    [MstgAlt (MDataAlt w64C) [fyB]
      (MCase (MOp (MPrimOp "negateWord64#") [MVarArg (lid fyB)] [word64R] Nothing)
        fs1B (MPrimAlt word64R) [MstgAlt MDefaultAlt [] (MCon w64C [MVarArg (lid fs1B)])])])
  (Just [liftedR]) Nothing)
withF :: MstgModule -> [MstgBind] -> MstgModule
withF mm binds = mm {mstgItems = MBindGroup False binds : mstgItems mm}
-- | Consumer casing the head to its @Word64@ scalar, tail site inside.
sinkCons :: MstgBinder -> MstgBinder -> MstgBinder -> MstgBinder -> MstgBinder -> MstgExpr
sinkCons yB ysB goB accB ysCaseB =
  MCase (MVar (lid yB)) (loc "ywild" 60) (MAlgAlt word64T)
    [MstgAlt (MDataAlt w64C) [locW "w" 61] (stdCons yB ysB goB accB ysCaseB)]
-- | Production-like: the scalar branch defines a one-param tail join
-- capturing the scalar, and calls it in tail position.
joinSinkCons :: MstgBinder -> MstgBinder -> MstgBinder -> MstgBinder -> MstgBinder -> MstgExpr
joinSinkCons yB ysB goB _accB ysCaseB =
  MCase (MVar (lid yB)) (loc "ywild" 60) (MAlgAlt word64T)
    [MstgAlt (MDataAlt w64C) [wB] (MLetNoEscape False [jbind] (MApp (lid jb) [MLitArg (NumberLit "int" "0")]))]
  where
    wB = locW "w" 61; jb = loc "jtail" 62; pB = locI "jarg" 63
    jbody = MCase (MVar (lid ysB)) ysCaseB (MAlgAlt listT)
              [MstgAlt MDefaultAlt [] (MApp (lid goB) [MVarArg (lid ysCaseB), MVarArg (lid wB)])]
    jbind = MstgBind jb (MClosure "jumped-to" "current" [lid ysB, lid goB, lid wB] [pB]
              (MCase (MVar (lid pB)) (loc "jbcase" 64) (MPrimAlt intR) [MstgAlt MDefaultAlt [] jbody])
              (Just [liftedR]) Nothing)
-- | Mixed branches: the scalar arm sinks, the fallback arm has
-- no case on the head and keeps the @$cfNext@ use (and entry bind).
mixedSinkCons :: MstgBinder -> MstgBinder -> MstgBinder -> MstgBinder -> MstgBinder -> MstgExpr
mixedSinkCons yB ysB goB accB ysCaseB =
  MCase (MVar (lid accB)) (loc "mixwild" 65) (MAlgAlt boolT)
    [ MstgAlt (MDataAlt trueC) [] (sinkCons yB ysB goB accB ysCaseB)
    , MstgAlt (MDataAlt falseC) [] (stdCons yB ysB goB accB ysCaseB) ]
posSink, posSinkJoin, negSinkPartial, negSinkOpen, negSinkWrongTy, negSinkNoCase :: MstgModule
posSinkIdentity, posSinkMixed, negSinkEarly, negSinkNegW64 :: MstgModule
posSink = withF (mkModule "CfPosSink" canonInner initG True sinkCons) [fBindGood]
posSinkJoin = withF (mkModule "CfPosSinkJoin" canonInner initG True joinSinkCons) [fBindGood]
negSinkPartial = withF (mkModule "CfNegSinkPartial" canonInner initG True sinkCons) [fBindPartial]
negSinkOpen = withF (mkModule "CfNegSinkOpen" canonInner initG True sinkCons) [capBind, fBindOpen]
negSinkWrongTy = withF (mkModule "CfNegSinkWrongTy" canonInner initG True sinkCons) [fBindInt]
negSinkNoCase = withF (mkModule "CfNegSinkNoCase" canonInner initG True stdCons) [fBindGood]
posSinkIdentity = withF (mkModule "CfPosSinkIdentity" canonInner initG True sinkCons) [fBindIdentity]
posSinkMixed = withF (mkModule "CfPosSinkMixed" canonInner initG True mixedSinkCons) [fBindGood]
negSinkEarly = withF (mkModule "CfNegSinkEarly" canonInner initG True sinkCons) [fBindEarly]
negSinkNegW64 = withF (mkModule "CfNegSinkNegW64" canonInner initG True sinkCons) [fBindNegW64]
countSub :: String -> String -> Int
countSub needle hay = go hay
  where go [] = 0
        go s@(_ : cs) = (if needle `isPrefixOf` s then 1 else 0) + go cs
hasCfGo, hasCfNil, hasCfTopExit :: MstgModule -> Bool
hasCfGo mm = "$cfGo" `isInfixOf` show mm
hasCfNil mm = "$cfNil" `isInfixOf` show mm
hasCfTopExit mm = "$cfTopExit" `isInfixOf` show mm
-- Inspect the generated exit, loop and count parameter directly.
-- The two fixtures have identical upper bounds on input ordinals
-- (the same comparison binder). Only one needs a fresh case binder.
joinOrdinals :: MstgModule -> [Integer]
joinOrdinals mm = concat
  [ [exitOrd, loopOrd, countOrd]
  | MBindGroup _ bs <- mstgItems mm
  , MstgBind b (MClosure _ _ _ _ body _ _) <- bs
  , binderIdent b == kernG
  , MLetNoEscape _ [MstgBind exitB _]
      (MLetNoEscape True [MstgBind loopB
          (MClosure "jumped-to" _ _ (countB : _) _ _ _)] _) <- [body]
  , Just exitOrd <- [miOrdinal (binderIdent exitB)]
  , Just loopOrd <- [miOrdinal (binderIdent loopB)]
  , Just countOrd <- [miOrdinal (binderIdent countB)]
  ]

cases :: [(String, Bool)]
cases = [ ("regression+positive: False->[] guard with prefix fuses, fresh nil kept, FV-closed"
           , let f = fuseCountedIterate posPrefix in f /= posPrefix && hasCfGo f && hasCfNil f && isFvClosed f)
        , ("positive: prefix-empty chain fuses and is FV-closed"
           , let f = fuseCountedIterate posEmpty in f /= posEmpty && hasCfGo f && isFvClosed f)
        , ("positive: tail site reached through a let body whose binds use the head fuses FV-closed"
           , let f = fuseCountedIterate posLetBody in f /= posLetBody && hasCfGo f && isFvClosed f)
        , ("negative: user-written recursive worker not consumed", not (hasCfGo (fuseCountedIterate negWorker)))
        , ("negative: escaped producer as init argument declines", not (hasCfGo (fuseCountedIterate negEscape)))
        , ("regression: tail site nested in a let-bound closure declines, no escaped case binder"
           , let f = fuseCountedIterate negNested in not (hasCfGo f) && isFvClosed f)
        , ("negative: tail site in a scrutinee declines", not (hasCfGo (fuseCountedIterate negScrut)))
        , ("negative: tail site in a constructor thunk declines", not (hasCfGo (fuseCountedIterate negThunk)))
        , ("regression+positive: tail site in a proved one-param tail join fuses FV-closed"
           , let f = fuseCountedIterate posJoin in f /= posJoin && hasCfGo f && isFvClosed f)
        , ("regression+positive: tail join called from both exclusive case branches fuses FV-closed"
           , let f = fuseCountedIterate posJoinExcl in f /= posJoinExcl && hasCfGo f && isFvClosed f)
        , ("negative: tail join under a plain let declines", not (hasCfGo (fuseCountedIterate negJoinPlain)))
        , ("negative: two-parameter tail join declines", not (hasCfGo (fuseCountedIterate negJoinTwoParam)))
        , ("negative: join passed as an argument declines", not (hasCfGo (fuseCountedIterate negJoinArg)))
        , ("negative: join applied in a scrutinee declines", not (hasCfGo (fuseCountedIterate negJoinScrut)))
        , ("negative: join used in a thunk and in tail declines"
           , let f = fuseCountedIterate negJoinTwice in not (hasCfGo f) && isFvClosed f)
        , ("negative: join used as an argument in one exclusive branch declines"
           , let f = fuseCountedIterate negJoinBranchArg in not (hasCfGo f) && isFvClosed f)
        , ("negative: join applied with wrong arity in tail declines"
           , let f = fuseCountedIterate negJoinArity in not (hasCfGo f) && isFvClosed f)
        , ("positive: tail accumulator is the head binder, substituted, fuses FV-closed"
           , let f = fuseCountedIterate posTailHeadAcc in f /= posTailHeadAcc && hasCfGo f && isFvClosed f)
        , ("regression: removed tail-case binder as accumulator (go b b) declines, no free binder"
           , let f = fuseCountedIterate negTailSelfAcc in not (hasCfGo f) && isFvClosed f)
        , ("regression: prefix cell as accumulator (go p p) declines, no truncated escape"
           , let f = fuseCountedIterate negPrefixAsAcc in not (hasCfGo f) && isFvClosed f)
        , ("regression: exit body referring to the prefix cell declines, no free prefix"
           , let f = fuseCountedIterate negExitBodyPrefix in not (hasCfGo f) && isFvClosed f)
        , ("regression: exit captures referring to the prefix cell decline, no free prefix"
           , let f = fuseCountedIterate negExitFreePrefix in not (hasCfGo f) && isFvClosed f)
        , ("regression: step function bound by a producer seed let declines, not lifted out of scope"
           , let f = fuseCountedIterate negLocalStepF in not (hasCfGo f) && isFvClosed f)
        , ("regression+positive: top-level strict fold with Int guard and prefix fuses, top bind preserved, FV-closed"
           , let f = fuseCountedIterate posTopPrefix in f /= posTopPrefix && hasCfGo f && hasCfTopExit f && "foldTop" `isInfixOf` show f && isFvClosed f)
        , ("positive: top-level strict fold, prefix-empty chain fuses FV-closed"
           , let f = fuseCountedIterate posTopEmpty in f /= posTopEmpty && hasCfGo f && hasCfTopExit f && isFvClosed f)
        , ("positive: top-level fold tail accumulator is the head, substituted, fuses FV-closed"
           , let f = fuseCountedIterate posTopHeadAcc in f /= posTopHeadAcc && hasCfGo f && hasCfTopExit f && isFvClosed f)
        , ("negative: top fold nil returning a literal declines"
           , let f = fuseCountedIterate negTopNilLit in not (hasCfTopExit f) && not (hasCfGo f) && isFvClosed f)
        , ("negative: spine top as initial accumulator declines"
           , let f = fuseCountedIterate negTopInitTop in not (hasCfTopExit f) && not (hasCfGo f) && isFvClosed f)
        , ("negative: top fold recursive call in a scrutinee declines"
           , let f = fuseCountedIterate negTopScrut in not (hasCfTopExit f) && not (hasCfGo f) && isFvClosed f)
        , ("negative: capturing top fold declines"
           , let f = fuseCountedIterate negTopCaptured in not (hasCfTopExit f) && not (hasCfGo f) && isFvClosed f)
        , ("negative: wrong producer guard operator declines"
           , let f = fuseCountedIterate negTopGuard in not (hasCfTopExit f) && not (hasCfGo f) && isFvClosed f)
        , ("regression: accumulator rebound as tail-case binder declines, no free binder"
           , let f = fuseCountedIterate negTopRebound in not (hasCfTopExit f) && not (hasCfGo f) && isFvClosed f)
        , ("negative: lifted head passed to int accumulator declines, lane mismatch"
           , let f = fuseCountedIterate negTopHeadAccInt in not (hasCfTopExit f) && not (hasCfGo f) && isFvClosed f)
        , ("negative: producer guard case binder collides with lifted accumulator declines"
           , let f = fuseCountedIterate negTopGuardCntCase in not (hasCfTopExit f) && not (hasCfGo f) && isFvClosed f)
        , ("negative: producer seed-let binder collides with accumulator declines"
           , let f = fuseCountedIterate negTopBeforeCollide in not (hasCfTopExit f) && not (hasCfGo f) && isFvClosed f)
        , ("negative: too-large int initial accumulator literal declines"
           , let f = fuseCountedIterate negTopInitBig in not (hasCfTopExit f) && not (hasCfGo f) && isFvClosed f)
        , ("regression+positive: producer guard case binder shares identity with consumer tail-case binder fuses FV-closed, fold preserved"
           , let f = fuseCountedIterate posTopGuardTailCase in f /= posTopGuardTailCase && hasCfGo f && hasCfTopExit f && "foldTop" `isInfixOf` show f && isFvClosed f)
        , ("regression+positive: producer guard case binder shares identity with consumer scalar head-case binder fuses FV-closed"
           , let f = fuseCountedIterate posTopGuardScalarCase in f /= posTopGuardScalarCase && hasCfGo f && hasCfTopExit f && isFvClosed f)
        , ("negative: producer guard case binder shares identity with consumer spine-tail parameter declines"
           , let f = fuseCountedIterate negTopGuardSpineParam in not (hasCfTopExit f) && not (hasCfGo f) && isFvClosed f)
        , ("regression: guard-colliding rename advances fused $cfTopExit/$cfGo/$cfN ordinals by one vs noncolliding control at same outer max, both fuse FV-closed"
           , let fc = fuseCountedIterate posTopGuardTailCase
                 fn = fuseCountedIterate posTopPrefix
             in fc /= posTopGuardTailCase && fn /= posTopPrefix && hasCfTopExit fc && hasCfGo fc
                && isFvClosed fc && isFvClosed fn
                && length (joinOrdinals fn) == 3
                && joinOrdinals fc == map (+ 1) (joinOrdinals fn))
        , ("negative: drift between lifted guard and unboxed field refuses the whole transform"
           , hasRepDrift negScalarRepDrift && fuseCountedIterate negScalarRepDrift == negScalarRepDrift)
        , ("negative: local guard case binder collides with consumer accumulator declines"
           , let f = fuseCountedIterate negLocalGuardAcc in not (hasCfGo f) && isFvClosed f) ]
  ++ sinkCases
-- | Strict-next sinking triad (see the module header): positives
-- drop the @$cfNext@ bind and inline the total chain at the scalar
-- branch; negatives keep the thunk and the original chain count.
sinkCases :: [(String, Bool)]
sinkCases =
  [ ("regression+positive: scalar branch with total step sinks next, no $cfNext bind, chain inlined, FV-closed"
    , let f = fuseCountedIterate posSink in f /= posSink && hasCfGo f && not ("$cfNext" `isInfixOf` show f)
        && countSub "timesWord64#" (show f) >= 2 && countSub "plusWord64#" (show f) >= 2 && isFvClosed f)
  , ("positive: scalar branch through a tail join capturing the scalar sinks next FV-closed"
    , let f = fuseCountedIterate posSinkJoin in f /= posSinkJoin && hasCfGo f && not ("$cfNext" `isInfixOf` show f)
        && countSub "plusWord64#" (show f) >= 2 && isFvClosed f)
  , ("negative: partial remWord64# step keeps the $cfNext thunk"
    , let f = fuseCountedIterate negSinkPartial in hasCfGo f && "$cfNext" `isInfixOf` show f
        && countSub "plusWord64#" (show f) == 1 && isFvClosed f)
  , ("negative: open step capturing a local keeps the $cfNext thunk"
    , let f = fuseCountedIterate negSinkOpen in hasCfGo f && "$cfNext" `isInfixOf` show f
        && countSub "plusWord64#" (show f) == 1)
  , ("negative: step on Int# does not sink into a Word64 branch"
    , let f = fuseCountedIterate negSinkWrongTy in hasCfGo f && "$cfNext" `isInfixOf` show f && isFvClosed f)
  , ("regression: consumer never casing the head keeps the lazy $cfNext thunk"
    , let f = fuseCountedIterate negSinkNoCase in hasCfGo f && "$cfNext" `isInfixOf` show f
        && countSub "timesWord64#" (show f) == 1 && isFvClosed f)
  , ("regression: chain returning earlier step (W64# a after b=a+1) does not sink, thunk kept, no inlined copy"
    , let f = fuseCountedIterate negSinkEarly in hasCfGo f && "$cfNext" `isInfixOf` show f
        && countSub "plusWord64#" (show f) == 2 && isFvClosed f)
  , ("positive: identity step (initial scalar is exact final value) sinks, no $cfNext bind, FV-closed"
    , let f = fuseCountedIterate posSinkIdentity in f /= posSinkIdentity && hasCfGo f
        && not ("$cfNext" `isInfixOf` show f) && isFvClosed f)
  , ("positive: mixed branches sink scalar arm but keep entry $cfNext bind for live fallback"
    , let f = fuseCountedIterate posSinkMixed in hasCfGo f && "$cfNext" `isInfixOf` show f
        && countSub "plusWord64#" (show f) >= 2 && isFvClosed f)
  , ("negative: unwired negateWord64# step keeps the $cfNext thunk"
    , let f = fuseCountedIterate negSinkNegW64 in hasCfGo f && "$cfNext" `isInfixOf` show f
        && countSub "negateWord64#" (show f) == 1 && isFvClosed f) ]
main :: IO ()
main = do
  mapM_ (\(n, ok) -> hPutStrLn stderr ((if ok then "PASS " else "FAIL ") ++ n)) cases
  if all snd cases then exitSuccess else exitFailure
