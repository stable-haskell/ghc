-- SPDX-License-Identifier: Apache-2.0
-- | Executable probe for Note [Nullary Join Splicing]
-- (MstgOptGeneral.inlineNullaryJoins).
--
-- Builds synthetic 'MstgModule' fixtures, runs 'inlineNullaryJoins',
-- and prints one @key:value@ line per check. Exits nonzero on any
-- property failure. Shapes are generic (a join point over @int@
-- lanes); no benchmark, workload, or library symbol appears.
module Main where

import qualified Data.Set as Set
import MstgAst
import MstgOptGeneral (inlineNullaryJoins)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

-- ---------------------------------------------------------------------------
-- Builders.

intRep :: MstgRep
intRep = MstgRep "int"

bI :: String -> Integer -> MstgBinder
bI name ord = MstgBinder (localIdent name ord) [intRep] Nothing

top :: String -> MstgIdent
top name = MstgIdent (Just "probe-unit") (Just "Probe") "v" name Nothing Nothing

topBinder :: String -> MstgBinder
topBinder name = MstgBinder (top name) [intRep] Nothing

num :: String -> MstgLit
num = NumberLit "int"

-- | A nullary join-point right-hand side capturing the given locals.
mkJoin :: [MstgIdent] -> MstgExpr -> MstgRhs
mkJoin free body = MClosure "jumped-to" "ccs" free [] body Nothing Nothing

mkFun :: [MstgBinder] -> MstgExpr -> MstgRhs
mkFun args body = MClosure "reentrant" "ccs" [] args body Nothing Nothing

mkModule :: [MstgBind] -> MstgModule
mkModule binds =
  MstgModule
    { mstgUnit = "probe-unit"
    , mstgName = "Probe"
    , mstgTarget = "test"
    , mstgJstgVersion = "3.0"
    , mstgHeader = []
    , mstgAdvisory = []
    , mstgDataCons = []
    , mstgTyCons = []
    , mstgExternals = []
    , mstgItems = [MBindGroup False binds]
    }

accB, nB, xB :: MstgBinder
accB = bI "acc" 0
nB = bI "n" 1
xB = bI "x" 2

accI, nI, xI :: MstgIdent
accI = binderIdent accB
nI = binderIdent nB
xI = binderIdent xB

jB :: MstgBinder
jB = bI "j" 3

jI :: MstgIdent
jI = binderIdent jB

mainB :: MstgBinder
mainB = topBinder "main"

mainI :: MstgIdent
mainI = binderIdent mainB

-- | @case v of { 0 -> a; _ -> b }@ over the @int@ lane. The
-- caller supplies a distinct wildcard ordinal per case so the module
-- carries no accidental duplicate binders (backends key locals by
-- identity).
intCase :: Integer -> MstgIdent -> MstgExpr -> MstgExpr -> MstgExpr
intCase wildOrd v onZero onOther =
  MCase (MVar v) (bI "wild" wildOrd) (MPrimAlt intRep)
    [ MstgAlt (MLitAlt (num "0")) [] onZero
    , MstgAlt MDefaultAlt [] onOther
    ]

-- ---------------------------------------------------------------------------
-- Fixtures.

-- | Multi-use tail join: @j@ jumps from two case arms.
jumpBasic :: MstgModule
jumpBasic = mkModule [MstgBind mainB (mkFun [accB, nB] body)]
  where
    joinRhs = mkJoin [accI, nI] (MApp mainI [MVarArg accI, MVarArg nI])
    body = intCase 9 nI (MVar accI)
      (MLetNoEscape False [MstgBind jB joinRhs]
        (intCase 11 accI (MVar jI) (MVar jI)))

-- | Join used from a nested worker tail (the lifted-worker shape).
jumpNested :: MstgModule
jumpNested = mkModule [MstgBind mainB (mkFun [accB, nB] body)]
  where
    joinRhs = mkJoin [accI, nI] (MApp mainI [MVarArg accI, MVarArg nI])
    worker = MstgBind (bI "w" 4) (mkFun [xB] (intCase 11 xI (MVar jI) (MVar accI)))
    body =
      MLetNoEscape False [MstgBind jB joinRhs]
        (MLet False [worker] (MApp (binderIdent (bI "w" 4)) [MVarArg nI]))

-- | Dead join: bound but never used.
jumpDead :: MstgModule
jumpDead = mkModule [MstgBind mainB (mkFun [accB, nB] body)]
  where
    joinRhs = mkJoin [accI, nI] (MApp mainI [MVarArg accI, MVarArg nI])
    body =
      MLetNoEscape False [MstgBind jB joinRhs] (MVar accI)

-- | Join passed as a call argument: not a jump, left untouched.
jumpArgUse :: MstgModule
jumpArgUse = mkModule [MstgBind mainB (mkFun [accB, nB] body)]
  where
    joinRhs = mkJoin [accI, nI] (MApp mainI [MVarArg accI, MVarArg nI])
    body =
      MLetNoEscape False [MstgBind jB joinRhs]
        (MApp (top "ext") [MVarArg jI])

-- | Join used in a scrutinee position: not a jump, left untouched.
jumpScrutinee :: MstgModule
jumpScrutinee = mkModule [MstgBind mainB (mkFun [accB, nB] body)]
  where
    joinRhs = mkJoin [accI, nI] (MApp mainI [MVarArg accI, MVarArg nI])
    body =
      MLetNoEscape False [MstgBind jB joinRhs]
        (intCase 9 accI (MVar jI) (MCase (MVar jI) (bI "wild" 8) (MPrimAlt intRep)
          [ MstgAlt MDefaultAlt [] (MVar accI) ]))

-- | Self-referential join body: left untouched.
jumpSelfRec :: MstgModule
jumpSelfRec = mkModule [MstgBind mainB (mkFun [accB, nB] body)]
  where
    joinRhs = mkJoin [accI, jI] (MApp mainI [MVarArg accI, MVarArg jI])
    body =
      MLetNoEscape False [MstgBind jB joinRhs] (MVar jI)

-- | Join with parameters: not nullary, left untouched.
jumpWithArgs :: MstgModule
jumpWithArgs = mkModule [MstgBind mainB (mkFun [accB, nB] body)]
  where
    joinRhs = MClosure "jumped-to" "ccs" [] [xB] (MVar xI) Nothing Nothing
    body =
      MLetNoEscape False [MstgBind jB joinRhs]
        (MApp jI [MVarArg accI])

-- | Non-join nullary closure (a lazy value): left untouched.
nonJoinNullary :: MstgModule
nonJoinNullary = mkModule [MstgBind mainB (mkFun [accB, nB] body)]
  where
    rhs = MClosure "reentrant" "ccs" [accI] [] (MVar accI) Nothing Nothing
    body =
      MLetNoEscape False [MstgBind jB rhs]
        (intCase 9 nI (MVar jI) (MVar accI))

-- | Multi-use join whose body binds a local: splices with freshly
-- bound copies (see Note [Nullary Join Splicing]), so no binder
-- occurs twice. The join body carries its own case binder and jumps
-- from two arms.
jumpMultiBind :: MstgModule
jumpMultiBind = mkModule [MstgBind mainB (mkFun [accB, nB] body)]
  where
    joinBody = MCase (MVar nI) (bI "wild" 10) (MPrimAlt intRep)
      [ MstgAlt (MLitAlt (num "0")) [] (MVar accI)
      , MstgAlt MDefaultAlt [] (MVar nI)
      ]
    joinRhs = mkJoin [accI, nI] joinBody
    body = intCase 9 nI (MVar accI)
      (MLetNoEscape False [MstgBind jB joinRhs]
        (intCase 11 accI (MVar jI) (MVar jI)))

-- | Join use shadowed by a rebinding: left untouched.
jumpShadowed :: MstgModule
jumpShadowed = mkModule [MstgBind mainB (mkFun [accB, nB] body)]
  where
    joinRhs = mkJoin [accI, nI] (MApp mainI [MVarArg accI, MVarArg nI])
    body =
      MLetNoEscape False [MstgBind jB joinRhs]
        (MCase (MVar nI) jB (MPrimAlt intRep)
          [ MstgAlt MDefaultAlt [] (MVar jI) ])

-- ---------------------------------------------------------------------------
-- Properties.

-- | Every variable occurrence resolves to an in-scope binder.
scopeOk :: MstgModule -> Bool
scopeOk mm = all bindOk (topBinds mm)
  where
    topIdents = Set.fromList [binderIdent b | (_, MstgBind b _) <- topBinds mm]
    bindOk (_, MstgBind _ rhs) = case rhs of
      MClosure _ _ _ args body _ _ ->
        go (topIdents `Set.union` Set.fromList (map binderIdent args)) body
      MThunk body -> go topIdents body
      MSingleEntry body -> go topIdents body
      _ -> True
    go bound expr = case expr of
      MApp fun args -> refOk bound fun && all (argOk bound) args
      MDirectCall fun args _ -> refOk bound fun && all (argOk bound) args
      MPureRecCall fun args _ _ -> refOk bound fun && all (argOk bound) args
      MVar v -> refOk bound v
      MLit _ -> True
      MCon _ args -> all (argOk bound) args
      MOp _ args _ _ -> all (argOk bound) args
      MCase scrut binder _ alts ->
        go bound scrut && all (altOk (Set.insert (binderIdent binder) bound)) alts
      MLet _ binds body ->
        let bound' = bound `Set.union` Set.fromList [binderIdent b | MstgBind b _ <- binds]
         in all (\(MstgBind b rhs) -> rhsOk (Set.insert (binderIdent b) bound) rhs) binds
              && go bound' body
      MLetNoEscape _ binds body ->
        let bound' = bound `Set.union` Set.fromList [binderIdent b | MstgBind b _ <- binds]
         in all (\(MstgBind b rhs) -> rhsOk (Set.insert (binderIdent b) bound) rhs) binds
              && go bound' body
      MTick _ sub -> go bound sub
      MUnboxedReturn _ args -> all (argOk bound) args
      MAllocCon _ _ args -> all (argOk bound) args
      MAllocSelector _ _ scrut -> argOk bound scrut
      MSpeculativeEval _ fast slow -> go bound fast && go bound slow
      MRegionVirtualCon _ args -> all (argOk bound) args
      MTmcLoop _ _ nil _ _ _ -> go bound nil
      MManagedSlice _ _ _ -> True
      MSimdCountedLoop _ _ _ sub -> go bound sub
      MMakeHaskellWeak _ _ _ -> True
      MChargeBytes _ sub -> go bound sub
    altOk bound (MstgAlt _ binders rhs) =
      go (bound `Set.union` Set.fromList (map binderIdent binders)) rhs
    rhsOk bound rhs = case rhs of
      MClosure _ _ _ args body _ _ ->
        go (bound `Set.union` Set.fromList (map binderIdent args)) body
      MThunk body -> go bound body
      MSingleEntry body -> go bound body
      _ -> True
    refOk bound v = v `Set.member` bound || not (isLocalIdent v)
    argOk bound (MVarArg v) = refOk bound v
    argOk _ (MLitArg _) = True

topBinds :: MstgModule -> [(Bool, MstgBind)]
topBinds mm =
  [ (rec, b)
  | MBindGroup rec binds <- mstgItems mm
  , b <- binds
  ]

-- | Occurrences of an identifier anywhere in a module.
countUses :: MstgIdent -> MstgModule -> Int
countUses target mm = sum [goBind b | (_, b) <- topBinds mm]
  where
    goBind (MstgBind _ rhs) = goRhs rhs
    goRhs rhs = case rhs of
      MClosure _ _ _ _ body _ _ -> go body
      MThunk body -> go body
      MSingleEntry body -> go body
      _ -> 0
    go expr = case expr of
      MApp fun args -> occ fun + sum (map goArg args)
      MDirectCall fun args _ -> occ fun + sum (map goArg args)
      MPureRecCall fun args _ _ -> occ fun + sum (map goArg args)
      MVar v -> occ v
      MLit _ -> 0
      MCon _ args -> sum (map goArg args)
      MOp _ args _ _ -> sum (map goArg args)
      MCase scrut _ _ alts -> go scrut + sum [go rhs | MstgAlt _ _ rhs <- alts]
      MLet _ binds body -> sum (map goBind binds) + go body
      MLetNoEscape _ binds body -> sum (map goBind binds) + go body
      MTick _ sub -> go sub
      MUnboxedReturn _ args -> sum (map goArg args)
      MAllocCon _ _ args -> sum (map goArg args)
      MAllocSelector _ _ scrut -> goArg scrut
      MSpeculativeEval _ fast slow -> go fast + go slow
      MRegionVirtualCon _ args -> sum (map goArg args)
      MTmcLoop _ _ nil _ _ _ -> go nil
      MManagedSlice _ _ _ -> 0
      MSimdCountedLoop _ _ _ sub -> go sub
      MMakeHaskellWeak _ _ _ -> 0
      MChargeBytes _ sub -> go sub
    occ v = if v == target then 1 else 0
    goArg (MVarArg v) = occ v
    goArg (MLitArg _) = 0

-- | Surviving nullary join-point groups in a module.
hasNullaryJoin :: MstgModule -> Bool
hasNullaryJoin mm = any bindHas (topBinds mm)
  where
    bindHas (_, MstgBind _ rhs) = rhsHas rhs
    rhsHas rhs = case rhs of
      MClosure _ _ _ _ body _ _ -> exprHas body
      MThunk body -> exprHas body
      MSingleEntry body -> exprHas body
      _ -> False
    exprHas expr = case expr of
      MCase scrut _ _ alts -> exprHas scrut || any (\(MstgAlt _ _ rhs) -> exprHas rhs) alts
      MLet _ binds body -> any (rhsHas . (\(MstgBind _ rhs) -> rhs)) binds || exprHas body
      MLetNoEscape _ binds body ->
        any isNullaryJoin binds || any (rhsHas . (\(MstgBind _ rhs) -> rhs)) binds || exprHas body
      MTick _ sub -> exprHas sub
      MSpeculativeEval _ fast slow -> exprHas fast || exprHas slow
      MTmcLoop _ _ nil _ _ _ -> exprHas nil
      MSimdCountedLoop _ _ _ sub -> exprHas sub
      MChargeBytes _ sub -> exprHas sub
      _ -> False
    isNullaryJoin (MstgBind _ rhs) = case rhs of
      MClosure upd _ _ [] _ _ _ -> upd == "jumped-to"
      _ -> False

-- ---------------------------------------------------------------------------
-- Checks.

check :: String -> Bool -> IO Bool
check name ok = do
  putStrLn (name ++ ":" ++ if ok then "True" else "False")
  return ok

-- | Every binder occurrence in a module.
allBinders :: MstgModule -> [MstgIdent]
allBinders mm = concatMap goBind (topBinds mm)
  where
    goBind (_, MstgBind _ rhs) = goRhs rhs
    goRhs rhs = case rhs of
      MClosure _ _ _ args body _ _ -> map binderIdent args ++ go body
      MThunk body -> go body
      MSingleEntry body -> go body
      _ -> []
    go expr = case expr of
      MApp _ args -> concatMap goArg args
      MDirectCall _ args _ -> concatMap goArg args
      MPureRecCall _ args _ _ -> concatMap goArg args
      MVar _ -> []
      MLit _ -> []
      MCon _ args -> concatMap goArg args
      MOp _ args _ _ -> concatMap goArg args
      MCase _ binder _ alts ->
        binderIdent binder : concatMap goAlt alts
      MLet _ binds body -> concatMap goLetBind binds ++ go body
      MLetNoEscape _ binds body -> concatMap goLetBind binds ++ go body
      MTick _ sub -> go sub
      MUnboxedReturn _ args -> concatMap goArg args
      MAllocCon _ _ args -> concatMap goArg args
      MAllocSelector _ _ scrut -> goArg scrut
      MSpeculativeEval _ fast slow -> go fast ++ go slow
      MRegionVirtualCon _ args -> concatMap goArg args
      MTmcLoop _ _ nil _ _ _ -> go nil
      MManagedSlice _ _ _ -> []
      MSimdCountedLoop _ _ _ sub -> go sub
      MMakeHaskellWeak _ _ _ -> []
      MChargeBytes _ sub -> go sub
    goAlt (MstgAlt _ binders rhs) = map binderIdent binders ++ go rhs
    goLetBind (MstgBind binder rhs) = binderIdent binder : goRhs rhs
    goArg (MVarArg _) = []
    goArg (MLitArg _) = []

-- | Binders occurring more than once (backends key locals by
-- identity and refuse these).
dupBinders :: MstgModule -> [MstgIdent]
dupBinders mm = [v | v <- Set.toList (Set.fromList binders), occ v > 1]
  where
    binders = allBinders mm
    occ v = length (filter (== v) binders)

positive :: String -> MstgModule -> IO Bool
positive name mm = do
  let once = inlineNullaryJoins mm
      twice = inlineNullaryJoins once
  spliced <- check ("spliced:" ++ name) (not (hasNullaryJoin once) && countUses jI once == 0)
  scoped <- check ("scope:" ++ name) (scopeOk once)
  idem <- check ("idem:" ++ name) (once == twice)
  nodups <- check ("nodups:" ++ name) (null (dupBinders once))
  return (spliced && scoped && idem && nodups)

negative :: String -> MstgModule -> IO Bool
negative name mm = do
  let once = inlineNullaryJoins mm
  kept <- check ("unchanged:" ++ name) (once == mm)
  scoped <- check ("scope:" ++ name) (scopeOk once)
  return (kept && scoped)

main :: IO ()
main = do
  p1 <- positive "jumpbasic" jumpBasic
  p2 <- positive "jumpnested" jumpNested
  p3 <- positive "jumpdead" jumpDead
  p4 <- positive "jumpmultibind" jumpMultiBind
  n1 <- negative "jumparguse" jumpArgUse
  n2 <- negative "jumpscrutinee" jumpScrutinee
  n3 <- negative "jumpselfrec" jumpSelfRec
  n4 <- negative "jumpwithargs" jumpWithArgs
  n5 <- negative "nonjoinnullary" nonJoinNullary
  n6 <- negative "jumpshadowed" jumpShadowed
  let ok = and [p1, p2, p3, p4, n1, n2, n3, n4, n5, n6]
  if ok
    then putStrLn "probe:joininline-ok"
    else do
      hPutStrLn stderr "probe:joininline-FAILED"
      exitFailure
