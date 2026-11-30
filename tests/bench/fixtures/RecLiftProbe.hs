-- SPDX-License-Identifier: Apache-2.0
-- | Executable probe for Note [Recursive lambda lifting]
-- (MstgOptGeneral.lambdaLift).
--
-- Builds synthetic lint-shaped 'MstgModule' fixtures, runs 'lambdaLift',
-- and prints one @key:value@ line per check. Exits nonzero on any
-- property failure. Shapes are generic (a @go@ worker over @int@
-- lanes); no benchmark, workload, or library symbol appears.
module Main where

import Data.List (intercalate, isPrefixOf, sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import MstgAst
import MstgOptGeneral (lambdaLift)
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

mkClosure :: [MstgIdent] -> [MstgBinder] -> MstgExpr -> MstgRhs
mkClosure free args body = MClosure "upd" "ccs" free args body Nothing Nothing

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

-- Top-level entries of a module, with their group recursion flag.
topBinds :: MstgModule -> [(Bool, MstgBind)]
topBinds mm =
  [ (rec, b)
  | MBindGroup rec binds <- mstgItems mm
  , b <- binds
  ]

helpersOf :: MstgModule -> [(Bool, MstgBind)]
helpersOf mm =
  [ (rec, b)
  | (rec, b@(MstgBind binder _)) <- topBinds mm
  , "$llLift" `isPrefixOf` miName (binderIdent binder)
  ]

-- All call sites @(target, argCount)@ in an expression.
callsIn :: MstgExpr -> [(MstgIdent, Int)]
callsIn expr = case expr of
  MApp fun args -> (fun, length args) : concatMap argCalls args
  MDirectCall fun args _ -> (fun, length args) : concatMap argCalls args
  MPureRecCall fun args _ _ -> (fun, length args) : concatMap argCalls args
  MVar _ -> []
  MLit _ -> []
  MCon _ args -> concatMap argCalls args
  MOp _ args _ _ -> concatMap argCalls args
  MCase scrut _ _ alts ->
    callsIn scrut ++ concatMap (\(MstgAlt _ _ rhs) -> callsIn rhs) alts
  MLet _ binds body ->
    concatMap (\(MstgBind _ rhs) -> rhsCalls rhs) binds ++ callsIn body
  MLetNoEscape _ binds body ->
    concatMap (\(MstgBind _ rhs) -> rhsCalls rhs) binds ++ callsIn body
  MTick _ sub -> callsIn sub
  MUnboxedReturn _ args -> concatMap argCalls args
  MAllocCon _ _ args -> concatMap argCalls args
  MAllocSelector _ _ scrut -> argCalls scrut
  MSpeculativeEval _ fast slow -> callsIn fast ++ callsIn slow
  MRegionVirtualCon _ args -> concatMap argCalls args
  MTmcLoop _ _ nil _ _ _ -> callsIn nil
  MManagedSlice _ _ _ -> []
  MSimdCountedLoop _ _ _ sub -> callsIn sub
  MMakeHaskellWeak _ _ _ -> []
  MChargeBytes _ sub -> callsIn sub
  where
    argCalls _ = []
    rhsCalls rhs = case rhs of
      MClosure _ _ _ _ body _ _ -> callsIn body
      MThunk body -> callsIn body
      MSingleEntry body -> callsIn body
      _ -> []

-- | Arity agreement: every call whose target is a module binder carries
-- exactly that binder's parameter count.
arityOk :: MstgModule -> Bool
arityOk mm = all siteOk (concatMap callsOf (topBinds mm))
  where
    arities = Map.fromList [(binderIdent b, length args) | (_, MstgBind b rhs) <- topBinds mm, args <- [rhsArgs rhs]]
    rhsArgs (MClosure _ _ _ args _ _ _) = args
    rhsArgs _ = []
    callsOf (_, MstgBind _ rhs) = case rhs of
      MClosure _ _ _ _ body _ _ -> callsIn body
      MThunk body -> callsIn body
      MSingleEntry body -> callsIn body
      _ -> []
    siteOk (fun, n) = case Map.lookup fun arities of
      Just arity -> n == arity
      Nothing -> True

-- | Scope closure: every referenced local is bound (top-level binders,
-- helper parameters, case and let binders); globals are always fine.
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
      MLet rec binds body ->
        let bound' = bound `Set.union` Set.fromList [binderIdent b | MstgBind b _ <- binds]
            -- Recursive siblings see each other; non-recursive
            -- right-hand sides see only enclosing binders plus the
            -- binder being defined.
            rhsBound = if rec then bound' else bound
         in all (\(MstgBind b rhs) -> rhsOk (Set.insert (binderIdent b) rhsBound) rhs) binds
              && go bound' body
      MLetNoEscape rec binds body ->
        let bound' = bound `Set.union` Set.fromList [binderIdent b | MstgBind b _ <- binds]
            rhsBound = if rec then bound' else bound
         in all (\(MstgBind b rhs) -> rhsOk (Set.insert (binderIdent b) rhsBound) rhs) binds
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
    refOk bound v = not (isLocalIdent v) || v `Set.member` bound
    argOk bound (MVarArg v) = refOk bound v
    argOk _ (MLitArg _) = True

-- | Helper free lists mention globals only.
freeGlobalOk :: MstgModule -> Bool
freeGlobalOk mm =
  all ok (topBinds mm)
  where
    ok (_, MstgBind _ rhs) = case rhs of
      MClosure _ _ free _ _ _ _ -> all (not . isLocalIdent) free
      _ -> True

-- ---------------------------------------------------------------------------
-- Fixtures. Every worker is @go@ over @int@ lanes; captured locals are
-- top-level parameters. @s@ is the captured local, @i@ the worker arg.

sI, iI, goI, cbI :: MstgIdent
sI = localIdent "s" 1
iI = localIdent "i" 2
goI = localIdent "go" 7
cbI = localIdent "cb" 8

sB, iB, cbB :: MstgBinder
sB = bI "s" 1
iB = bI "i" 2
cbB = bI "cb" 8

goBinder :: MstgBinder
goBinder = MstgBinder goI [intRep] Nothing

-- Worker body: @case i of 0 -> s; _ -> <self>@.
workerBody :: MstgExpr -> MstgExpr
workerBody self =
  MCase
    (MVar iI)
    cbB
    (MPrimAlt intRep)
    [ MstgAlt (MLitAlt (num "0")) [] (MVar sI)
    , MstgAlt MDefaultAlt [] self
    ]

selfApp, selfRecCall :: MstgExpr
selfApp = MApp goI [MVarArg iI]
selfRecCall = MPureRecCall goI [MVarArg iI] 4 [intRep]

mkMain :: MstgBind -> MstgBind
mkMain goBind =
  MstgBind
    (topBinder "main")
    (mkClosure [] [sB] (MLet True [goBind] (MApp goI [MVarArg sI])))

goWorker :: MstgExpr -> MstgBind
goWorker self = MstgBind goBinder (mkClosure [sI] [iB] (workerBody self))

fixture :: String -> MstgBind -> MstgModule
fixture name goBind = mkModule [namedMain]
  where
    MstgBind _ rhs = mkMain goBind
    namedMain = MstgBind (MstgBinder (top name) [intRep] Nothing) rhs

selfrecModule, nonrecModule, directModule :: MstgModule
selfrecModule = fixture "selfrec" (goWorker selfApp)
nonrecModule = fixture "nonrec" (MstgBind goBinder (mkClosure [sI] [iB] (MVar sI)))
directModule = fixture "direct" (goWorker selfRecCall)

mutualModule :: MstgModule
mutualModule = mkModule [mainBind]
  where
    maI = localIdent "a" 9
    mbI = localIdent "b" 10
    aBind = MstgBind (bI "a" 9) (mkClosure [] [iB] (MApp mbI [MVarArg iI]))
    bBind = MstgBind (bI "b" 10) (mkClosure [] [iB] (MApp maI [MVarArg iI]))
    mainBind =
      MstgBind
        (topBinder "mutual")
        (mkClosure [] [sB] (MLet True [aBind, bBind] (MApp maI [MVarArg sI])))

higherOrderModule :: MstgModule
higherOrderModule = mkModule [mainBind]
  where
    extI = MstgIdent (Just "probe-unit") (Just "Probe") "v" "ext" Nothing Nothing
    mainBind =
      MstgBind
        (topBinder "higherorder")
        (mkClosure [] [sB] (MLet False [goNonrec] (MApp extI [MVarArg goI])))
    goNonrec = MstgBind goBinder (mkClosure [sI] [iB] (MVar sI))

overcapModule :: MstgModule
overcapModule = mkModule [mainBind]
  where
    -- Five genuinely captured locals: the worker body applies them all
    -- to a global worker, so all five are free in the body.
    caps = [bI ("c" ++ show k) (20 + k) | k <- [1 .. 5]]
    capIs = map binderIdent caps
    ext5 = MstgIdent (Just "probe-unit") (Just "Probe") "v" "ext5" Nothing Nothing
    mainBind =
      MstgBind
        (topBinder "overcap")
        (mkClosure [] caps (MLet False [goBind] (MApp goI [MVarArg (localIdent "c1" 21)])))
    goBind = MstgBind goBinder (mkClosure capIs [iB] (MApp ext5 (map MVarArg capIs)))

shadowModule :: MstgModule
shadowModule = mkModule [mainBind]
  where
    dupBind = MstgBind goBinder (mkClosure [] [] (MVar sI))
    mainBind =
      MstgBind
        (topBinder "shadow")
        (mkClosure [] [sB] (MLet False [goNonrec] (MLet False [dupBind] (MApp goI [MVarArg sI]))))
    goNonrec = MstgBind goBinder (mkClosure [sI] [iB] (MVar sI))

workerShadowModule :: MstgModule
workerShadowModule = mkModule [mainBind]
  where
    dupBind = MstgBind goBinder (mkClosure [] [] (MVar sI))
    inner = MLet False [dupBind] selfApp
    mainBind =
      MstgBind
        (topBinder "workershadow")
        (mkClosure [] [sB] (MLet True [goBind] (MApp goI [MVarArg sI])))
    goBind = MstgBind goBinder (mkClosure [sI] [iB] inner)

-- ---------------------------------------------------------------------------
-- Checks.

report :: String -> String -> IO ()
report key val = putStrLn (key ++ ":" ++ val)

checkModule :: String -> MstgModule -> IO Bool
checkModule name mm = do
  let lifted = lambdaLift mm
      helpers = helpersOf lifted
      hasHelper = not (null helpers)
      recGroup = any fst helpers
      calls =
        [ site
        | (_, MstgBind _ rhs) <- topBinds lifted
        , site <- case rhs of
            MClosure _ _ _ _ body _ _ -> callsIn body
            MThunk body -> callsIn body
            MSingleEntry body -> callsIn body
            _ -> []
        ]
      helperNames = [binderIdent b | (_, MstgBind b _) <- helpers]
      toHelper = [n | (fun, n) <- calls, fun `elem` helperNames]
      staleDirect =
        [ ()
        | (fun, _) <- calls
        , fun == goI
        , name == "direct"
        ]
      arity = arityOk lifted
      scope = scopeOk lifted
      freeGlobal = freeGlobalOk lifted
      idem = lambdaLift lifted == lifted
      ok = and [arity, scope, freeGlobal, idem]
  report ("lifted:" ++ name) (show hasHelper)
  report ("recgroup:" ++ name) (show recGroup)
  report ("calls:" ++ name) (intercalate "," (map show (sort toHelper)))
  report ("staledirect:" ++ name) (show (null staleDirect))
  report ("arity:" ++ name) (show arity)
  report ("scope:" ++ name) (show scope)
  report ("freeglobal:" ++ name) (show freeGlobal)
  report ("idem:" ++ name) (show idem)
  return ok

main :: IO ()
main = do
  oks <-
    sequence
    [ checkModule "selfrec" selfrecModule
    , checkModule "nonrec" nonrecModule
    , checkModule "direct" directModule
    , checkModule "mutual" mutualModule
    , checkModule "higherorder" higherOrderModule
    , checkModule "overcap" overcapModule
    , checkModule "shadow" shadowModule
    , checkModule "workershadow" workerShadowModule
    ]
  if and oks
    then return ()
    else do
      hPutStrLn stderr "rec-lift probe SOUNDNESS property FAILED"
      exitFailure
