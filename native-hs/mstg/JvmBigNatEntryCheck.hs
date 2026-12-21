-- SPDX-License-Identifier: Apache-2.0
-- | Real-module triad for Note [Fast entry trial at canonical
-- BigNat workers] in 'JvmProductionLower', through the public
-- archive lowering only:
--
-- * (+) positive: the pinned @GHC.Internal.Bignum.BigNat@ JSTG
--   document, @lambdaLift@ed and lowered against the boot
--   archive manifests, emits both RTS entry trials.
-- * (R) regression: the lifted callees derived from both
--   workers' final calls replaced by identity bodies decline
--   both trials (guest classes still emitted).
-- * (-) negative: primop renames inside one worker's reached
--   lifts only (@timesWord2#@, @plusWord2#@, or the allocation
--   @uncheckedIShiftL#@) decline the matching trial while the
--   other trial remains untouched; an extra @writeWord8Array#@
--   wrapped around the callee bodies and an invented word-pair
--   primop decline theirs.
-- * (-) mutant callee: each worker's final calls are
--   retargeted to a cloned different same-module top whose
--   reached loop swaps one @word2#@ lane for the other
--   (well-typed @word@ for @word@); that worker's trial must
--   decline while the other trial survives.  Symmetric for
--   @timesWord2#@ (multiply) and @plusWord2#@ (add).
--
-- Usage: JvmBigNatEntryCheck <BigNat.jstg.json> <manifest-dir>
module Main (main) where

import Control.Monad (filterM, forM, unless)
import Data.Char (ord)
import Data.List (isInfixOf, nub)
import qualified Data.Set as Set
import Data.Word (Word8)
import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified JvmProductionLower as J
import qualified LinkMetadata as LM
import MstgAst
import MstgDriverPipeline (InputFormat (..), decodeDriverInput)
import qualified MstgOptGeneral as G
import System.Directory (doesFileExist, listDirectory)
import System.FilePath ((</>))
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

targetModule :: String
targetModule = "GHC.Internal.Bignum.BigNat"

failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure

moduleBinds :: MstgModule -> [MstgBind]
moduleBinds m = concat [ binds | MBindGroup _ binds <- mstgItems m ]

mapModuleBinds :: ([MstgBind] -> [MstgBind]) -> MstgModule -> MstgModule
mapModuleBinds f m = m { mstgItems = map item (mstgItems m) }
  where
    item (MBindGroup rec binds) = MBindGroup rec (f binds)
    item other = other

mapRhsExpr :: (MstgExpr -> MstgExpr) -> MstgRhs -> MstgRhs
mapRhsExpr f rhs = case rhs of
  MClosure u c fr args body tr dd ->
    MClosure u c fr args (mapExpr f body) tr dd
  MThunk body -> MThunk (mapExpr f body)
  MSingleEntry body -> MSingleEntry (mapExpr f body)
  other -> other

mapExpr :: (MstgExpr -> MstgExpr) -> MstgExpr -> MstgExpr
mapExpr f expr = f (case expr of
  MCase s b t alts -> MCase (mapExpr f s) b t
    [MstgAlt c fs (mapExpr f rhs) | MstgAlt c fs rhs <- alts]
  MLet rec binds body -> MLet rec (map bindOf binds) (mapExpr f body)
  MLetNoEscape rec binds body ->
    MLetNoEscape rec (map bindOf binds) (mapExpr f body)
  MTick t body -> MTick t (mapExpr f body)
  MChargeBytes n body -> MChargeBytes n (mapExpr f body)
  other -> other)
  where
    bindOf (MstgBind b rhs) = MstgBind b (mapRhsExpr f rhs)

appCalls :: MstgExpr -> [(MstgIdent, Int)]
appCalls expr = case expr of
  MApp fun args -> [(fun, length args)]
  MCase s _ _ alts ->
    appCalls s ++ concatMap (\(MstgAlt _ _ b) -> appCalls b) alts
  MLet _ binds body -> concatMap rhsOf binds ++ appCalls body
  MLetNoEscape _ binds body -> concatMap rhsOf binds ++ appCalls body
  MTick _ body -> appCalls body
  MChargeBytes _ body -> appCalls body
  _ -> []
  where
    rhsOf (MstgBind _ rhs) = case rhs of
      MClosure _ _ _ _ body _ _ -> appCalls body
      MThunk body -> appCalls body
      MSingleEntry body -> appCalls body
      _ -> []

isJumpedToTop :: MstgIdent -> [MstgBind] -> Bool
isJumpedToTop ident binds = any match binds
  where
    match (MstgBind b (MClosure "jumped-to" _ _ _ _ _ _)) =
      binderIdent b == ident
    match _ = False

-- | Callees called at least twice with >=4 args from a
-- worker: its final-arm lift calls, from the body dataflow.
workerCallees :: MstgModule -> String -> [MstgIdent]
workerCallees m workerName =
  [ fun
  | fun <- nub (map fst calls)
  , length [() | (g, argc) <- calls, g == fun, argc >= 4] >= 2
  , isJumpedToTop fun (moduleBinds m)
  ]
  where
    calls = concatMap workerApps (moduleBinds m)
    workerApps (MstgBind b (MClosure _ _ _ _ body _ _))
      | miName (binderIdent b) == workerName = appCalls body
    workerApps _ = []

firstUnlifted :: [MstgBinder] -> Maybe MstgIdent
firstUnlifted [] = Nothing
firstUnlifted (a : rest)
  | map repSpelling (binderReps a) == ["unlifted"] =
      Just (binderIdent a)
  | otherwise = firstUnlifted rest

identityBinds :: [MstgIdent] -> [MstgBind] -> [MstgBind]
identityBinds callees = map replace
  where
    replace (MstgBind b rhs)
      | binderIdent b `elem` callees = MstgBind b (identityRhs rhs)
      | otherwise = MstgBind b rhs
    identityRhs rhs@(MClosure u c fr args _ tr dd) =
      case firstUnlifted args of
        Just v -> MClosure u c fr args (MVar v) tr dd
        Nothing -> rhs
    identityRhs rhs = rhs

realWorldIdent :: MstgIdent
realWorldIdent = MstgIdent (Just "ghc-internal")
  (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing

emptyTupleCon :: MstgIdent
emptyTupleCon = MstgIdent (Just "ghc-internal")
  (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing

-- | Wrap each callee body in one extra @writeWord8Array#@ case:
-- the allocation spine and word-pair evidence remain intact, so
-- only the plain-body refusal can decline the trials.
writeWrappedBinds :: [MstgIdent] -> [MstgBind] -> [MstgBind]
writeWrappedBinds callees = map replace
  where
    replace (MstgBind b rhs)
      | binderIdent b `elem` callees = MstgBind b (wrapRhs rhs)
      | otherwise = MstgBind b rhs
    wrapRhs (MClosure u c fr args@(a0 : _) body tr dd) =
      MClosure u c fr args (writeCase a0 body) tr dd
    wrapRhs rhs = rhs
    writeCase a0 body =
      MCase (MOp (MPrimOp "writeWord8Array#")
              [ MVarArg (binderIdent a0)
              , MLitArg (NumberLit "int" "0")
              , MLitArg (NumberLit "word8" "0")
              , MVarArg realWorldIdent ] [] Nothing)
        (MstgBinder (MstgIdent Nothing Nothing "v"
                      "bignatEntryWriteState" Nothing
                      (Just 990001)) [] Nothing)
        (MMultiAlt 0)
        [MstgAlt (MDataAlt emptyTupleCon) [] body]

-- | Jumped-to tops transitively referenced from the given
-- lifts: the exact mutation scope for single-leg refusals, so
-- the surviving worker's lifts stay pristine.
reachedLiftNames :: MstgModule -> [MstgIdent] -> [MstgIdent]
reachedLiftNames m starts = go Set.empty starts
  where
    binds = moduleBinds m
    go _ [] = []
    go seen (x : rest)
      | Set.member x seen = go seen rest
      | otherwise = x : go (Set.insert x seen)
          (rest ++ [ r | MstgBind b rhs <- binds, binderIdent b == x
                       , r <- Set.toList (freeVarsRhsSet rhs)
                       , isJumpedToTop r binds ])

-- | Rename one primop in the named binds only.
renamePrimInBinds :: [MstgIdent] -> String -> String
                  -> MstgModule -> MstgModule
renamePrimInBinds targets from to = mapModuleBinds (map renameBind)
  where
    renameBind (MstgBind b rhs)
      | binderIdent b `elem` targets =
          MstgBind b (mapRhsExpr renameOp rhs)
      | otherwise = MstgBind b rhs
    renameOp expr = case expr of
      MOp (MPrimOp nm) args reps ty
        | nm == from -> MOp (MPrimOp to) args reps ty
      _ -> expr

allExprs :: MstgExpr -> [MstgExpr]
allExprs expr = expr : case expr of
  MCase s _ _ alts -> allExprs s
    ++ concatMap (\(MstgAlt _ _ b) -> allExprs b) alts
  MLet _ binds body -> concatMap rhsExprsOf binds ++ allExprs body
  MLetNoEscape _ binds body -> concatMap rhsExprsOf binds ++ allExprs body
  MTick _ body -> allExprs body
  MChargeBytes _ body -> allExprs body
  _ -> []
  where
    rhsExprsOf (MstgBind _ rhs) = rhsAllExprs rhs

rhsAllExprs :: MstgRhs -> [MstgExpr]
rhsAllExprs (MClosure _ _ _ _ body _ _) = allExprs body
rhsAllExprs (MThunk body) = allExprs body
rhsAllExprs (MSingleEntry body) = allExprs body
rhsAllExprs _ = []

exprArgs :: MstgExpr -> [MstgArg]
exprArgs (MOp _ args _ _) = args
exprArgs (MApp _ args) = args
exprArgs (MCon _ args) = args
exprArgs (MVar v) = [MVarArg v]
exprArgs _ = []

-- | Field binders of the first two-field word-pair case over
-- primop @want@ in a right-hand side, as @(low, high)@.
word2FieldPair :: String -> MstgRhs -> Maybe (MstgIdent, MstgIdent)
word2FieldPair want rhs = case pairs of
    (p : _) -> Just p
    [] -> Nothing
  where
    pairs = [ (binderIdent b0, binderIdent b1)
            | MCase (MOp (MPrimOp nm) _ _ _) _ (MMultiAlt 2)
                [MstgAlt (MDataAlt _) [b0, b1] _] <- rhsAllExprs rhs
            , nm == want ]

varArgUses :: MstgIdent -> MstgRhs -> Int
varArgUses v rhs =
  length [() | e <- rhsAllExprs rhs, MVarArg u <- exprArgs e, u == v]

swapVarArg :: MstgIdent -> MstgIdent -> MstgExpr -> MstgExpr
swapVarArg from to expr = case expr of
  MOp op args reps ty -> MOp op (map swapArg args) reps ty
  MApp fun args -> MApp fun (map swapArg args)
  MVar v | v == from -> MVar to
  _ -> expr
  where
    swapArg (MVarArg v) | v == from = MVarArg to
    swapArg arg = arg

-- | Replace every use of the @want@ word-pair low lane by its
-- high lane in this bind (both lanes are @word@ and in scope
-- at every low-lane use), counting the replaced uses.
swapCarryBind :: String -> MstgBind -> (MstgBind, Int)
swapCarryBind want (MstgBind b rhs) = case word2FieldPair want rhs of
  Just (lo, hi) -> ( MstgBind b (mapRhsExpr (swapVarArg lo hi) rhs)
                   , varArgUses lo rhs )
  Nothing -> (MstgBind b rhs, 0)

loadDeps :: FilePath -> IO [LM.Manifest]
loadDeps dir = do
  names <- listDirectory dir
  files <- filterM (doesFileExist . (dir </>)) names
  mans <- forM files $ \n -> do
    raw <- BS.readFile (dir </> n)
    either fail pure (LM.decodeManifest (T.unpack (TE.decodeUtf8 raw)))
  pure (filter ((/= targetModule) . LM.manifestModule) mans)

runLower :: [LM.Manifest] -> MstgModule
         -> Either String [(String, BS.ByteString)]
runLower deps modl = case J.lowerProductionArchiveWith deps [modl] of
  Left why -> Left why
  Right (classes, _) -> Right classes

hasNeedle :: String -> [(String, BS.ByteString)] -> Bool
hasNeedle needle classes =
  any (\bs -> needleBytes `isInfixOf` BS.unpack bs) (map snd classes)
  where
    needleBytes = map (fromIntegral . ord :: Char -> Word8) needle

-- | Exact-method needles only (see 'checkClasses').
expectTrial :: String -> [String] -> [String]
            -> Either String [(String, BS.ByteString)] -> IO ()
expectTrial label absent present res = case res of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right classes -> checkClasses label absent present classes

-- | The shared @BigNatOps@ pool ref survives a single-leg
-- refusal, so only the exact method names decide presence.
checkClasses :: String -> [String] -> [String]
             -> [(String, BS.ByteString)] -> IO ()
checkClasses label absent present classes = do
  unless (null [n | n <- absent, hasNeedle n classes])
    (failCheck (label ++ " declined trial still present"))
  unless (length [n | n <- present, hasNeedle n classes]
            == length present)
    (failCheck (label ++ " surviving trial missing"))

-- | Fail-closed leg: a refusal of the whole lowering, or classes
-- with the named trial absent (and any survivor present), both pass.
expectDeclined :: String -> [String] -> [String]
               -> Either String [(String, BS.ByteString)] -> IO ()
expectDeclined label absent present res = case res of
  Left _ -> pure ()
  Right classes -> checkClasses label absent present classes

-- | Mutant callee leg for one worker: clone its derived final
-- callee as a different same-module top, swap its reached
-- graph's @prim@ first word-pair lane for the second lane,
-- and retarget both final worker calls to the clone.  The
-- named trial must decline while the other survives.
-- Derivation guards fail loudly (never silently pass) if the
-- pinned graph does not expose the expected call/write shape.
mutantLeg :: [LM.Manifest] -> MstgModule -> String -> String -> String
          -> [String] -> [String] -> Integer -> IO ()
mutantLeg deps lifted label workerName prim absent present mutantOrd =
  case workerCallees lifted workerName of
    [] -> failCheck (label ++ ": no callees derived for " ++ workerName)
    (c0 : _) -> do
      let reached = reachedLiftNames lifted [c0]
          mutateBind bd@(MstgBind b _)
            | binderIdent b `elem` reached = swapCarryBind prim bd
            | otherwise = (bd, 0)
          carryUses = sum [n | (_, n) <- map mutateBind (moduleBinds lifted)]
          carried = mapModuleBinds (map (fst . mutateBind)) lifted
      unless (carryUses >= 1)
        (failCheck (label ++ ": derivation found " ++ show carryUses
           ++ " first-lane uses of " ++ prim ++ " in reached lifts; "
           ++ "inspect the pinned graph before trusting this leg"))
      case [bd | bd@(MstgBind b _) <- moduleBinds carried
           , binderIdent b == c0] of
        [MstgBind cb rhs] -> do
          let mutantIdent = c0 { miName = miName c0 ++ "$entryMutant"
                               , miOrdinal = Just mutantOrd }
              mutantBind = MstgBind cb { binderIdent = mutantIdent } rhs
              cloned = carried { mstgItems = mstgItems carried
                                 ++ [MBindGroup False [mutantBind]] }
              workerAppsOf (MstgBind b r)
                | miName (binderIdent b) == workerName =
                    [() | MApp f _ <- rhsAllExprs r, f == c0]
                | otherwise = []
              callUses = length (concatMap workerAppsOf (moduleBinds cloned))
          unless (callUses >= 2)
            (failCheck (label ++ ": derivation found " ++ show callUses
               ++ " final calls to the derived callee; expected >= 2"))
          let retarget (MstgBind b r)
                | miName (binderIdent b) == workerName =
                    MstgBind b (mapRhsExpr retargetApp r)
                | otherwise = MstgBind b r
              retargetApp expr = case expr of
                MApp f args | f == c0 -> MApp mutantIdent args
                _ -> expr
              mutantMod = mapModuleBinds (map retarget) cloned
          expectDeclined label absent present (runLower deps mutantMod)
        other -> failCheck (label ++ ": derived callee bind count "
          ++ show (length other) ++ ", expected exactly 1")

mulNeedles :: [String]
mulNeedles = ["tryMulWordEntry"]

addNeedles :: [String]
addNeedles = ["tryAddEntry"]

main :: IO ()
main = do
  args <- getArgs
  (docPath, manifestDir) <- case args of
    [d, dir] -> pure (d, dir)
    _ -> failCheck "usage: JvmBigNatEntryCheck <BigNat.jstg.json> <manifest-dir>" >> pure ("", "")
  deps <- loadDeps manifestDir
  doc <- BS.readFile docPath
  rawMod <- either fail pure
    (decodeDriverInput jvm25Profile InJstg doc)
  unless (mstgName rawMod == targetModule)
    (fail "JSTG document is not the pinned BigNat module")
  let lifted = G.lambdaLift rawMod
  expectTrial "real-positive" [] (mulNeedles ++ addNeedles)
    (runLower deps lifted)
  let mulCallees = workerCallees lifted "bigNatMulWord#"
      addCallees = workerCallees lifted "bigNatAdd"
      callees = mulCallees ++ addCallees
      mulReached = reachedLiftNames lifted mulCallees
      addReached = reachedLiftNames lifted addCallees
  unless (not (null callees)) (fail "no final-arm callees derived")
  unless (not (null mulReached) && not (null addReached))
    (fail "no reached lifts derived")
  -- One predecessor passes the private output as usual, while a
  -- second passes the input at the same unlifted position. One good
  -- predecessor must never authorize mutation on the other path.
  let splitDest e@(MApp loop (src@(MVarArg _) : w@(MVarArg _) : MVarArg _ :
                              count@(MVarArg len) : more))
        | loop `elem` mulReached =
            MCase (MVar len)
              (MstgBinder (localIdent "chooseDest" 990003) [MstgRep "int"] Nothing)
              (MPrimAlt (MstgRep "int"))
              [ MstgAlt MDefaultAlt [] e
              , MstgAlt (MLitAlt (NumberLit "int" "2")) []
                  (MApp loop (src : w : src : count : more)) ]
      splitDest e = e
      change bd@(MstgBind b rhs)
        | binderIdent b `elem` mulCallees = MstgBind b (mapRhsExpr splitDest rhs)
        | otherwise = bd
      mixed = mapModuleBinds (map change) lifted
  unless (mixed /= lifted) (fail "no writable multiply call found")
  expectTrial "mixed-private-destination" mulNeedles addNeedles (runLower deps mixed)
  expectTrial "identity-callee" (mulNeedles ++ addNeedles) []
    (runLower deps (mapModuleBinds (identityBinds callees) lifted))
  -- Single-leg refusals: rename inside that worker's reached
  -- lifts only, so the surviving trial is untouched.
  expectTrial "mul-arith-renamed" mulNeedles addNeedles
    (runLower deps
      (renamePrimInBinds mulReached "timesWord2#" "plusWord2#" lifted))
  expectTrial "add-arith-renamed" addNeedles mulNeedles
    (runLower deps
      (renamePrimInBinds addReached "plusWord2#" "timesWord2#" lifted))
  expectTrial "alloc-shift-renamed" (mulNeedles ++ addNeedles) []
    (runLower deps
      (renamePrimInBinds (mulReached ++ addReached)
        "uncheckedIShiftL#" "uncheckedIShiftRL#" lifted))
  -- Extra write in the reached lifts: one @writeWord8Array#@ case
  -- wrapped around each callee body must decline both trials.
  expectDeclined "extra-write-wrapped" (mulNeedles ++ addNeedles) []
    (runLower deps (mapModuleBinds (writeWrappedBinds callees) lifted))
  -- Hidden unknown op: an invented word-pair primop must not admit
  -- the multiply trial; refusal of the whole lowering also passes.
  expectDeclined "unknown-op-renamed" mulNeedles addNeedles
    (runLower deps
      (renamePrimInBinds mulReached "timesWord2#" "noSuchWord2#" lifted))
  -- Mutant callees, symmetric in both workers (see 'mutantLeg').
  mutantLeg deps lifted "mutant-callee-carry" "bigNatMulWord#"
    "timesWord2#" mulNeedles addNeedles 990002
  mutantLeg deps lifted "mutant-callee-carry-add" "bigNatAdd"
    "plusWord2#" addNeedles mulNeedles 990003
  putStrLn "JvmBigNatEntryCheck: ok"
