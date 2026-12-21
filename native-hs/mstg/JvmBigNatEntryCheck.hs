-- SPDX-License-Identifier: Apache-2.0
-- | Real-module triad for Note [Fast entry trial at canonical
-- BigNat workers] in 'JvmProductionLower', through the public
-- archive lowering only:
--
-- * (+) positive: the pinned @GHC.Internal.Bignum.BigNat@ JSTG
--   document, @lambdaLift@ed and lowered against the boot
--   archive manifests, emits all three RTS entry trials.  The
--   @tryRemEntry@ call occurs exactly once in the emitted
--   classes; alpha-renamed one-limb locals and an alpha-renamed
--   lifted rem callee still admit it.
-- * (R) regression: the lifted callees derived from both
--   workers' final calls replaced by identity bodies decline
--   both trials (guest classes still emitted).
-- * (-) negative: primop renames inside one worker's reached
--   lifts only (@timesWord2#@, @plusWord2#@, or the allocation
--   @uncheckedIShiftL#@) decline the matching trial while the
--   other trial remains untouched; an extra @writeWord8Array#@
--   wrapped around the callee bodies and an invented word-pair
--   primop decline theirs.
-- * (-) rem dataflow: in the one @quotRemWord2#@ case reached
--   from @bigNatRem@ through its derived callee (divisor the
--   @indexWordArray#@ @b 0@ field, remainder lane feeding the
--   recursion), substituting / swapping operands, feeding the
--   quotient lane into the recursion, shifting the divisor
--   index, or swapping the worker's operand arguments each
--   decline only the rem trial.
-- * (-) rem comparator: the compare join's callee is followed
--   to its qualified same-module definition; replacing that
--   body by constant @LT@ (@100 \`rem\` 7@ would alias @100@,
--   not @2@), or inverting the @gtWord#@ decision in its
--   reached equal-length lifted worker, declines only the
--   rem trial.  Qualified identity at the call site alone
--   never admits the entry.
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
import Data.List (isInfixOf, isPrefixOf, nub)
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

-- | Transform only the named binds' right-hand sides.
transformBinds :: [MstgIdent] -> (MstgRhs -> MstgRhs)
               -> [MstgBind] -> [MstgBind]
transformBinds targets f = map replace
  where
    replace (MstgBind b rhs)
      | binderIdent b `elem` targets = MstgBind b (f rhs)
      | otherwise = MstgBind b rhs

-- | Alpha-rename exact identities everywhere they occur:
-- binders (case, alternative, let and closure formals), closure
-- free lists, and uses (variables, operands, call heads).
-- Total over 'MstgExpr' and 'MstgRhs': @MLit@ carries no identity;
-- every other constructor's identity fields are renamed above, so
-- no catch-all may hide a stale use (e.g. a @MSimdCountedLoop@
-- bound or a @MRegionVirtualCon@ argument).
renameIdentsInExpr :: [(MstgIdent, MstgIdent)] -> MstgExpr -> MstgExpr
renameIdentsInExpr pairs expr = case expr of
  MApp fun args -> MApp (renId fun) (map renArg args)
  MVar v -> MVar (renId v)
  MLit lit -> MLit lit
  MCon con args -> MCon (renId con) (map renArg args)
  MOp op args reps mid -> MOp op (map renArg args) reps (fmap renId mid)
  MCase s b t alts -> MCase (ren s) (renBinder b) t
    [MstgAlt c (map renBinder fs) (ren body) | MstgAlt c fs body <- alts]
  MLet rec binds body -> MLet rec (map renBind binds) (ren body)
  MLetNoEscape rec binds body ->
    MLetNoEscape rec (map renBind binds) (ren body)
  MTick t body -> MTick t (ren body)
  MChargeBytes n body -> MChargeBytes n (ren body)
  MDirectCall fun args reps -> MDirectCall (renId fun) (map renArg args) reps
  MPureRecCall fun args n reps ->
    MPureRecCall (renId fun) (map renArg args) n reps
  MUnboxedReturn tag args -> MUnboxedReturn (renId tag) (map renArg args)
  MAllocCon pub con args -> MAllocCon pub (renId con) (map renArg args)
  MAllocSelector n sel arg -> MAllocSelector n (renId sel) (renArg arg)
  MSpeculativeEval n a b -> MSpeculativeEval n (ren a) (ren b)
  MRegionVirtualCon con args ->
    MRegionVirtualCon (renId con) (map renArg args)
  MTmcLoop b a body x y z -> MTmcLoop (renBinder b) (renArg a) (ren body)
    (renId x) (renId y) (renId z)
  MSimdCountedLoop n b arg body ->
    MSimdCountedLoop n (renBinder b) (renArg arg) (ren body)
  MManagedSlice a b c -> MManagedSlice (renArg a) (renArg b) (renArg c)
  MMakeHaskellWeak a b c ->
    MMakeHaskellWeak (renArg a) (renArg b) (fmap renArg c)
  where
    ren = renameIdentsInExpr pairs
    renId v = case lookup v pairs of
      Just w -> w
      Nothing -> v
    renArg (MVarArg v) = MVarArg (renId v)
    renArg arg = arg
    renBinder b = b { binderIdent = renId (binderIdent b) }
    renBind (MstgBind b rhs) =
      MstgBind (renBinder b) (renameIdentsInRhs pairs rhs)

renameIdentsInRhs :: [(MstgIdent, MstgIdent)] -> MstgRhs -> MstgRhs
renameIdentsInRhs pairs rhs = case rhs of
  MClosure u c fr args body tr dd ->
    MClosure u c (map renId fr) (map renBinder args)
      (renameIdentsInExpr pairs body) tr dd
  MThunk body -> MThunk (renameIdentsInExpr pairs body)
  MSingleEntry body -> MSingleEntry (renameIdentsInExpr pairs body)
  MConRhs _tag con args msel ->
    MConRhs _tag (renId con) (map renArg args) msel
  MSelector n sel arg -> MSelector n (renId sel) (renArg arg)
  where
    renId v = case lookup v pairs of
      Just w -> w
      Nothing -> v
    renArg (MVarArg v) = MVarArg (renId v)
    renArg arg = arg
    renBinder b = b { binderIdent = renId (binderIdent b) }

-- | Non-overlapping occurrences of a needle across all classes.
countNeedle :: String -> [(String, BS.ByteString)] -> Int
countNeedle needle classes =
  sum [countIn needleBytes (BS.unpack bs) | (_, bs) <- classes]
  where
    needleBytes = map (fromIntegral . ord :: Char -> Word8) needle
    countIn [] _ = 0
    countIn pat hay = go hay
      where
        go [] = 0
        go s@(_ : rest)
          | pat `isPrefixOf` s = 1 + go (drop (length pat) s)
          | otherwise = go rest

-- | The @(args, quotient field, remainder field)@ of every
-- @quotRemWord2#@ case in a right-hand side.
quotRemCases :: MstgRhs -> [([MstgArg], MstgIdent, MstgIdent)]
quotRemCases rhs =
  [ (args, binderIdent b0, binderIdent b1)
  | MCase (MOp (MPrimOp "quotRemWord2#") args _ _) _ (MMultiAlt 2)
      [MstgAlt (MDataAlt _) [b0, b1] _] <- rhsAllExprs rhs ]

-- | Field binders of @indexWordArray# arr 0@ cases (the divisor
-- load shape) in a right-hand side.
divisorLoadBinders :: MstgIdent -> MstgRhs -> [MstgIdent]
divisorLoadBinders arr rhs =
  [ binderIdent outB
  | MCase (MOp (MPrimOp "indexWordArray#")
              [MVarArg a, MLitArg (NumberLit "int" "0")] _ _)
          outB (MPrimAlt (MstgRep "word")) _ <- rhsAllExprs rhs
  , a == arr ]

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

remNeedles :: [String]
remNeedles = ["tryRemEntry"]

-- | Fail loudly with the derivation message instead of passing
-- vacuously when a pinned graph shape is absent.
requireJust :: String -> Maybe a -> IO a
requireJust _ (Just a) = pure a
requireJust msg Nothing = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure

singleOf :: [a] -> Maybe a
singleOf [x] = Just x
singleOf _other = Nothing

orderingConIdent :: String -> MstgIdent
orderingConIdent name = MstgIdent (Just "ghc-internal")
  (Just "GHC.Internal.Types") "d" name Nothing Nothing

orderingTyIdent :: MstgIdent
orderingTyIdent = MstgIdent (Just "ghc-internal")
  (Just "GHC.Internal.Types") "t" "Ordering" Nothing Nothing

-- | Body of the binder-free @name@ arm of an algebraic case.
orderingAltBody :: [MstgAlt] -> String -> Maybe MstgExpr
orderingAltBody alts name =
  case [body | MstgAlt (MDataAlt con) [] body <- alts
             , con == orderingConIdent name] of
    [body] -> Just body
    _other -> Nothing

-- | The qualified comparator at the one @Ordering@ compare case
-- in a right-hand side: a saturated two-variable application
-- whose @LT@ arm returns its first argument, with exactly the
-- binder-free @LT@/@EQ@/@GT@ arms under the @Ordering@ type.
-- Derived from that case shape, never from the callee spelling
-- alone, so an identity-only proof cannot trust it by itself.
compareCaseCallee :: MstgRhs -> Maybe MstgIdent
compareCaseCallee rhs = case candidates of
    [cmp] -> Just cmp
    _other -> Nothing
  where
    candidates =
      [ cmp
      | MCase (MApp cmp [MVarArg x, MVarArg _y]) _b (MAlgAlt ty) alts <-
          rhsAllExprs rhs
      , ty == orderingTyIdent
      , miUnit cmp == Just "ghc-internal"
      , miModule cmp == Just targetModule
      , miNamespace cmp == "v"
      , length alts == 3
      , orderingAltBody alts "LT" == Just (MVar x)
      , Just _eqBody <- [orderingAltBody alts "EQ"]
      , Just _gtBody <- [orderingAltBody alts "GT"]
      ]

-- | Rem legs over the one-limb branch reached from @bigNatRem@
-- through its derived callee.  Derivation tracks dataflow, never
-- spelling: the callee's second formal is the divisor array,
-- its @indexWordArray# .. 0@ field is the divisor operand of
-- the callee's sole @quotRemWord2#@ case, and that case's
-- second (remainder) field feeds the loop recursion.  Any
-- other shape fails loudly instead of passing vacuously.
-- Mutations are scoped to the callee bind (worker-operand swap
-- to the worker bind), so the multiply/add trials must survive.
remLegs :: [LM.Manifest] -> MstgModule -> MstgIdent -> IO ()
remLegs deps lifted remCallee = case calleeRhs of
  [rhs] -> legs rhs
  _ -> failCheck ("remLegs: derived callee bind count "
           ++ show (length calleeRhs) ++ ", expected exactly 1")
  where
    calleeRhs = [r | MstgBind b r <- moduleBinds lifted
                   , binderIdent b == remCallee]
    legs rhs = case (secondFormal rhs, candidates rhs) of
      (Just bArray, [(args, quotF, remF)]) -> runLegs bArray args quotF remF rhs
      (bArray, cands) -> failCheck ("remLegs: derivation found "
        ++ show (length cands) ++ " divisor-fed quotRemWord2# cases and second "
        ++ "formal " ++ show (isJust bArray) ++ "; expected exactly 1 of each; "
        ++ "inspect the pinned graph before trusting these legs")
    isJust (Just _) = True
    isJust Nothing = False
    secondFormal (MClosure _ _ _ (_ : b : _) _ _ _) = Just (binderIdent b)
    secondFormal _ = Nothing
    candidates rhs =
      [ c | c@(args, _, _) <- quotRemCases rhs
          , Just d <- [thirdVar args]
          , d `elem` divisorLoadBinders bArr rhs ]
      where
        thirdVar [_, _, MVarArg d] = Just d
        thirdVar _ = Nothing
        bArr = case secondFormal rhs of
          Just b -> b
          Nothing -> remCallee
    runLegs bArray args quotF remF rhs = case args of
      [_carry, _ai, _divisor] -> do
        let substDivisor [x, y, _] = [x, y, y]
            substDivisor as = as
            swapOperands [x, y, z] = [x, z, y]
            swapOperands as = as
        unless (length (quotRemCases rhs) == 1)
          (failCheck "remLegs: callee holds more than one quotRemWord2# case")
        let onCallee tf = mapModuleBinds
              (transformBinds [remCallee] (mapRhsExpr tf)) lifted
            others = mulNeedles ++ addNeedles
            opArgs f (MOp (MPrimOp "quotRemWord2#") as reps ty) =
              MOp (MPrimOp "quotRemWord2#") (f as) reps ty
            opArgs _ e = e
        -- Divisor operand substituted by the dividend limb.
        expectTrial "rem-divisor-substituted" remNeedles others
          (runLower deps (onCallee (opArgs substDivisor)))
        -- Same-arity operand swap: dividend limb and divisor trade.
        expectTrial "rem-operands-swapped" remNeedles others
          (runLower deps (onCallee (opArgs swapOperands)))
        -- Remainder lane disconnected: recursion fed the quotient.
        unless (varArgUses remF rhs >= 1)
          (failCheck "remLegs: derivation found no remainder-lane uses")
        expectTrial "rem-lane-disconnected" remNeedles others
          (runLower deps (onCallee (swapVarArg remF quotF)))
        -- Same-arity effect on the reached branch: divisor load
        -- shifted from limb 0 to limb 1.
        let shiftDivisor (MOp (MPrimOp "indexWordArray#")
                              [MVarArg a, MLitArg (NumberLit "int" "0")]
                              reps ty)
              | a == bArray = MOp (MPrimOp "indexWordArray#")
                  [MVarArg a, MLitArg (NumberLit "int" "1")] reps ty
            shiftDivisor e = e
            loadUses = length [()
              | MOp (MPrimOp "indexWordArray#")
                    [MVarArg a, MLitArg (NumberLit "int" "0")] _ _ <-
                  rhsAllExprs rhs, a == bArray]
        unless (loadUses == 1)
          (failCheck ("remLegs: derivation found " ++ show loadUses
             ++ " divisor loads; expected exactly 1"))
        expectTrial "rem-divisor-index-shifted" remNeedles others
          (runLower deps (onCallee shiftDivisor))
        -- Worker operand swap: dividend and divisor trade places
        -- at both final calls to the derived callee.
        let workerSwap (MApp f (x : y : rest))
              | f == remCallee = MApp f (y : x : rest)
            workerSwap e = e
            swapCalls bd@(MstgBind b r)
              | miName (binderIdent b) == "bigNatRem" =
                  MstgBind b (mapRhsExpr workerSwap r)
              | otherwise = bd
            callUses = length [()
              | MstgBind b r <- moduleBinds lifted
              , miName (binderIdent b) == "bigNatRem"
              , MApp f _ <- rhsAllExprs r, f == remCallee]
        unless (callUses == 2)
          (failCheck ("remLegs: derivation found " ++ show callUses
             ++ " worker calls to the derived callee; expected exactly 2"))
        expectTrial "rem-worker-operands-swapped" remNeedles others
          (runLower deps (mapModuleBinds (map swapCalls) lifted))
        -- Positive alpha-renames: one-limb locals renamed
        -- consistently, and the lifted callee top renamed at its
        -- bind and every call site.  Neither may decline.
        let alphaOf v = v { miName = miName v ++ "$remAlpha" }
            localPairs = [ (v, alphaOf v)
                         | MVarArg v <- args
                         , v `notElem` [quotF, remF] ]
              ++ [(quotF, alphaOf quotF), (remF, alphaOf remF)]
            alphaLocals = mapModuleBinds
              (transformBinds [remCallee] (renameIdentsInRhs localPairs)) lifted
        unless (alphaLocals /= lifted)
          (failCheck "remLegs: alpha-renamed locals unchanged")
        expectTrial "rem-alpha-locals" [] (others ++ remNeedles)
          (runLower deps alphaLocals)
        let topPairs = [(remCallee, alphaOf remCallee)]
            alphaTop = mapModuleBinds (map renTopBind) lifted
            renTopBind (MstgBind b r) =
              MstgBind (if binderIdent b == remCallee
                        then b { binderIdent = alphaOf (binderIdent b) }
                        else b)
                (renameIdentsInRhs topPairs r)
        expectTrial "rem-alpha-top" [] (others ++ remNeedles)
          (runLower deps alphaTop)
        -- Hidden primop in the reached lifts declines rem only.
        expectDeclined "rem-unknown-op" remNeedles others
          (runLower deps (renamePrimInBinds
            (reachedLiftNames lifted [remCallee])
            "quotRemWord2#" "noSuchQuotRemWord2#" lifted))
        -- Comparator definition legs: follow the compare join's
        -- callee to its qualified same-module definition.  The
        -- rem proof pins only that qualified identity at the
        -- call site, so identity alone must never admit the
        -- entry.  Both mutations are type-preserving (constant
        -- @LT@ keeps the @Ordering@ result and closure header;
        -- @gtWord#@ and @ltWord#@ share the word-relation type)
        -- and scoped to the comparator graph, so the multiply
        -- and addition trials must survive each leg.
        cmpIdent <- requireJust
          "remLegs: derivation found no unique qualified Ordering compare case in the rem lift; inspect the pinned graph before trusting the comparator legs"
          (compareCaseCallee rhs)
        cmpBind <- requireJust
          "remLegs: qualified comparator definition bind count is not exactly 1; inspect the pinned graph before trusting the comparator legs"
          (singleOf [bd | bd@(MstgBind b _) <- moduleBinds lifted
                        , binderIdent b == cmpIdent])
        let MstgBind _ cmpRhs = cmpBind
            cmpBodyM = case cmpRhs of
              MClosure _ _ _ _ body _ _ -> Just body
              _other -> Nothing
        cmpBody <- requireJust
          "remLegs: qualified comparator definition is not a closure; inspect the pinned graph before trusting the comparator legs"
          cmpBodyM
        cmpWorker <- requireJust
          "remLegs: derivation found no unique jumped-to lift called by the comparator definition; inspect the pinned graph before trusting the comparator legs"
          (singleOf (nub [f | (f, _argc) <- appCalls cmpBody
                            , isJumpedToTop f (moduleBinds lifted)]))
        workerBind <- requireJust
          "remLegs: comparator worker definition bind count is not exactly 1; inspect the pinned graph before trusting the comparator legs"
          (singleOf [bd | bd@(MstgBind b _) <- moduleBinds lifted
                        , binderIdent b == cmpWorker])
        let MstgBind _ workerRhs = workerBind
            gtUses = length [() | MOp (MPrimOp "gtWord#") _ _ _
                                  <- rhsAllExprs workerRhs]
            conUses nm = length [() | MCon con _ <- rhsAllExprs workerRhs
                                    , con == orderingConIdent nm]
        unless (gtUses == 1 && conUses "LT" >= 1
                && conUses "EQ" >= 1 && conUses "GT" >= 1)
          (failCheck ("remLegs: derivation found " ++ show gtUses
             ++ " gtWord# uses and " ++ show (conUses "LT") ++ "/"
             ++ show (conUses "EQ") ++ "/" ++ show (conUses "GT")
             ++ " LT/EQ/GT constructor uses in the comparator worker; "
             ++ "expected exactly 1 gtWord# decision over all three "
             ++ "Ordering constructors; inspect the pinned graph "
             ++ "before trusting the comparator legs"))
        -- Constant-LT comparator definition declines rem only.
        let constLtBind (MstgBind b r)
              | binderIdent b == cmpIdent =
                  MstgBind b (constLtRhs r)
              | otherwise = MstgBind b r
            constLtRhs (MClosure u c fr args _body tr dd) =
              MClosure u c fr args
                (MCon (orderingConIdent "LT") []) tr dd
            constLtRhs r = r
            ltMod = mapModuleBinds (map constLtBind) lifted
        unless (ltMod /= lifted)
          (failCheck "remLegs: constant-LT comparator mutation unchanged")
        expectTrial "rem-comparator-constant-lt" remNeedles others
          (runLower deps ltMod)
        -- Inverted gtWord# decision in the reached comparator
        -- worker declines rem only: in the unequal-limb branch
        -- ltWord# selects exactly the opposite LT/GT arm.
        let inverted = renamePrimInBinds [cmpWorker]
              "gtWord#" "ltWord#" lifted
        unless (inverted /= lifted)
          (failCheck "remLegs: inverted-comparator mutation unchanged")
        expectTrial "rem-comparator-inverted" remNeedles others
          (runLower deps inverted)
      _ -> failCheck "remLegs: quotRemWord2# case is not three operands"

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
  case runLower deps lifted of
    Left why -> failCheck ("real-positive refused: " ++ why)
    Right classes -> do
      checkClasses "real-positive" [] (mulNeedles ++ addNeedles ++ remNeedles) classes
      unless (countNeedle "tryRemEntry" classes == 1)
        (failCheck ("real-positive: tryRemEntry occurs "
          ++ show (countNeedle "tryRemEntry" classes)
          ++ " times in emitted classes, expected exactly 1"))
  let mulCallees = workerCallees lifted "bigNatMulWord#"
      addCallees = workerCallees lifted "bigNatAdd"
      remCallees = workerCallees lifted "bigNatRem"
      callees = mulCallees ++ addCallees ++ remCallees
      mulReached = reachedLiftNames lifted mulCallees
      addReached = reachedLiftNames lifted addCallees
      remReached = reachedLiftNames lifted remCallees
  unless (not (null callees)) (fail "no final-arm callees derived")
  unless (length remCallees == 1) (fail "no unique rem callee derived")
  unless (not (null mulReached) && not (null addReached) && not (null remReached))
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
  expectTrial "mixed-private-destination" mulNeedles (addNeedles ++ remNeedles) (runLower deps mixed)
  expectTrial "identity-callee" (mulNeedles ++ addNeedles ++ remNeedles) []
    (runLower deps (mapModuleBinds (identityBinds callees) lifted))
  -- Single-leg refusals: rename inside that worker's reached
  -- lifts only, so the surviving trials are untouched.
  expectTrial "mul-arith-renamed" mulNeedles (addNeedles ++ remNeedles)
    (runLower deps
      (renamePrimInBinds mulReached "timesWord2#" "plusWord2#" lifted))
  expectTrial "add-arith-renamed" addNeedles (mulNeedles ++ remNeedles)
    (runLower deps
      (renamePrimInBinds addReached "plusWord2#" "timesWord2#" lifted))
  expectTrial "alloc-shift-renamed" (mulNeedles ++ addNeedles ++ remNeedles) []
    (runLower deps
      (renamePrimInBinds (mulReached ++ addReached ++ remReached)
        "uncheckedIShiftL#" "uncheckedIShiftRL#" lifted))
  -- Extra write in the reached lifts: one @writeWord8Array#@ case
  -- wrapped around each callee body must decline all trials.
  expectDeclined "extra-write-wrapped" (mulNeedles ++ addNeedles ++ remNeedles) []
    (runLower deps (mapModuleBinds (writeWrappedBinds callees) lifted))
  -- Hidden unknown op: an invented word-pair primop must not admit
  -- the multiply trial; refusal of the whole lowering also passes.
  expectDeclined "unknown-op-renamed" mulNeedles (addNeedles ++ remNeedles)
    (runLower deps
      (renamePrimInBinds mulReached "timesWord2#" "noSuchWord2#" lifted))
  -- Mutant callees, symmetric in both workers (see 'mutantLeg').
  mutantLeg deps lifted "mutant-callee-carry" "bigNatMulWord#"
    "timesWord2#" mulNeedles (addNeedles ++ remNeedles) 990002
  mutantLeg deps lifted "mutant-callee-carry-add" "bigNatAdd"
    "plusWord2#" addNeedles (mulNeedles ++ remNeedles) 990003
  case remCallees of
    [remCallee] -> remLegs deps lifted remCallee
    _ -> failCheck "no unique rem callee derived"
  putStrLn "JvmBigNatEntryCheck: ok"
