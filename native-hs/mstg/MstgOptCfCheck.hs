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
module Main (main) where
import Data.List (isInfixOf)
import MstgAst
import MstgOptGeneral (fuseCountedIterate, isFvClosed)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)
liftedR, intR :: MstgRep
liftedR = MstgRep "lifted"
intR = MstgRep "int"
ghcId :: String -> String -> String -> MstgIdent
ghcId m k n = MstgIdent (Just "ghc-internal") (Just m) k n Nothing Nothing
boolT, intT, listT, falseC, trueC, nilC, consC, iHashC :: MstgIdent
boolT = ghcId "GHC.Internal.Types" "t" "Bool"
intT = ghcId "GHC.Internal.Types" "t" "Int"
listT = ghcId "GHC.Internal.Types" "t" "List"
falseC = ghcId "GHC.Internal.Types" "d" "False"
trueC = ghcId "GHC.Internal.Types" "d" "True"
nilC = ghcId "GHC.Internal.Types" "d" "[]"
consC = ghcId "GHC.Internal.Types" "d" ":"
iHashC = ghcId "GHC.Internal.Types" "d" "I#"
iterateG, takeG, dropG, stepG, headG, initG, entryG :: MstgIdent
iterateG = ghcId "GHC.Internal.List" "v" "iterate"
takeG = ghcId "GHC.Internal.List" "v" "$wunsafeTake"
dropG = ghcId "GHC.Internal.List" "v" "$wunsafeDrop"
stepG = MstgIdent (Just "t") (Just "T") "v" "step" Nothing Nothing
headG = MstgIdent (Just "t") (Just "T") "v" "head" Nothing Nothing
initG = MstgIdent (Just "t") (Just "T") "v" "init" Nothing Nothing
entryG = MstgIdent (Just "t") (Just "T") "v" "wEntry" Nothing Nothing
loc :: String -> Integer -> MstgBinder
loc n o = MstgBinder (localIdent n o) [liftedR] Nothing
locI :: String -> Integer -> MstgBinder
locI n o = MstgBinder (localIdent n o) [intR] Nothing
lid :: MstgBinder -> MstgIdent
lid = binderIdent
dataCons :: [MstgDataCon]
dataCons = [ MstgDataCon nilC listT 0 0 (FieldReps []), MstgDataCon consC listT 1 2 (FieldReps [liftedR, liftedR])
            , MstgDataCon falseC boolT 0 0 (FieldReps []), MstgDataCon trueC boolT 1 0 (FieldReps [])
            , MstgDataCon iHashC intT 0 1 (FieldReps [intR]) ]
tyCons :: [MstgTyCon]
tyCons = [MstgTyCon listT [(nilC, 0), (consC, 1)], MstgTyCon boolT [(falseC, 0), (trueC, 1)], MstgTyCon intT [(iHashC, 0)]]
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
mkModuleV name inner initId usePrefix consOf initOf exitOf = MstgModule "t" name "jvm25" "3.0" [] [] dataCons tyCons externals [MBindGroup False [entryBind]]
  where
    seedB = loc "seed" 1; cntB = loc "count" 2; lvlB = loc "lvl" 3; nB = locI "n" 4
    prodB = loc "prod" 11; p1B = loc "p1" 12; exitB = loc "exit" 13; etaB = loc "eta" 14
    goB = loc "go1" 15; dsB = loc "ds" 16; accB = loc "acc" 17; wildB = loc "wild" 18
    yB = loc "y" 19; ysB = loc "ys" 20; ysCaseB = loc "ys1" 21; lvlCaseB = loc "wild1" 22
    cntCaseB = loc "wild2" 23; wwB = locI "ww" 24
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
posTailHeadAcc, negTailSelfAcc, negLocalStepF :: MstgModule
negPrefixAsAcc, negExitBodyPrefix, negExitFreePrefix :: MstgModule
posTailHeadAcc = mkModule "CfPosTailHeadAcc" canonInner initG True headAccCons
negTailSelfAcc = mkModule "CfNegTailSelfAcc" canonInner initG True selfAccCons
negLocalStepF = mkModule "CfNegLocalStepF" localFInner initG True stdCons
negPrefixAsAcc = mkModuleV "CfNegPrefixAsAcc" canonInner initG True stdCons (\t _ -> t) (\_ etaB -> ([], MVar (lid etaB)))
negExitBodyPrefix = mkModuleV "CfNegExitBodyPrefix" canonInner initG True stdCons (\_ i -> i) (\pB _ -> ([], MVar (lid pB)))
negExitFreePrefix = mkModuleV "CfNegExitFreePrefix" canonInner initG True stdCons (\_ i -> i) (\pB etaB -> ([lid pB], MVar (lid etaB)))
hasCfGo, hasCfNil :: MstgModule -> Bool
hasCfGo mm = "$cfGo" `isInfixOf` show mm
hasCfNil mm = "$cfNil" `isInfixOf` show mm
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
           , let f = fuseCountedIterate negLocalStepF in not (hasCfGo f) && isFvClosed f) ]
main :: IO ()
main = do
  mapM_ (\(n, ok) -> hPutStrLn stderr ((if ok then "PASS " else "FAIL ") ++ n)) cases
  if all snd cases then exitSuccess else exitFailure
