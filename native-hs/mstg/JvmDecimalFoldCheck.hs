-- SPDX-License-Identifier: Apache-2.0
-- | Metamorphic triad for the decimal fold fusion (see
-- Note [Folding a decimal rendering] in 'JvmProductionLower')
-- on pinned-GHC @bignum-arith-show@ input.
--
-- Arguments: the directory holding the 208 boot-archive
-- manifests (@0..207@), @Harness.mstg@, and @Main.mstg@.
-- Both modules are thawed and lambda-lifted once; each leg
-- drives 'JvmProductionLower.lowerProductionArchiveWith' plus
-- 'JvmEmitVerify.verifyProductionAbiClasses' on the unmodified
-- lifted pair or on an in-memory mutation of it.
--
-- * Regression: the unmodified producer call
--   (@$w$cshowsPrec2 prec n []@ over the same-module Char fold
--   worker and its exit worker) emits
--   @BigNatOps.tryDecimalFoldBytes@ and
--   @BigNatOps.commitDecimalFold@ with both exact descriptors.
-- * Positive: alpha-renaming the result and integer binders to
--   fresh identities, swapping the fold step's @+#@ for @-#@,
--   and changing the literal precedence all still fire.
-- * Negative: a non-@[]@ producer tail, the seed in place of
--   the result use, the case binder itself as seed, the
--   worker's head scrutinee replaced by its accumulator, an
--   applied step in place of the pure arithmetic step, and a
--   non-static alternate seed each still lower and verify as
--   guest code with no trial linkage.  A mutation whose
--   pattern is absent or that leaves the AST unchanged fails
--   rather than passing vacuously.
--
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmDecimalFoldCheck.hs -o JvmDecimalFoldCheck
-- JvmDecimalFoldCheck <manifest-dir> <Harness.mstg> <Main.mstg>
module Main (main) where

import Control.Monad (forM, unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified LinkMetadata as L
import JvmEmitVerify (verifyProductionAbiClasses)
import JvmProductionLower (lowerProductionArchiveWith)
import JvmRtsAbi (assertNoBridgeRt)
import MstgAst
  ( MstgAlt (..), MstgAltCon (..), MstgAltType (..), MstgArg (..)
  , MstgBind (..), MstgBinder (..), MstgExpr (..), MstgIdent (..)
  , MstgItem (..), MstgLit (..), MstgModule (..), MstgOp (..)
  , MstgRep (..), MstgRhs (..) )
import MstgCodec (thawText)
import MstgOptGeneral (lambdaLift)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

failCheck :: String -> IO a
failCheck msg = do
  hPutStrLn stderr ("FAIL: " ++ msg)
  exitFailure

must :: String -> Either String a -> IO a
must _ (Right x) = pure x
must tag (Left why) = failCheck (tag ++ " refused: " ++ why)

-- | Entry names and exact descriptors the fused trial must link.
trialNeedles :: [String]
trialNeedles =
  [ "tryDecimalFoldBytes"
  , "commitDecimalFold"
  , "(Lghcjvm/rts/Fiber;JLjava/lang/Object;Lghcjvm/rts/Info;Lghcjvm/rts/Info;Lghcjvm/rts/Info;)[B"
  , "(Lghcjvm/rts/Fiber;IILghcjvm/rts/Info;Lghcjvm/rts/Info;Lghcjvm/rts/Info;)Z"
  ]

-- | One leg: lower the (possibly mutated) lifted pair against the
-- shared archive, verify the emitted classes, and check trial
-- linkage presence ('True') or absence ('False').
runLeg :: [L.Manifest] -> String -> Bool -> [MstgModule] -> IO ()
runLeg archive label expectFast mods = do
  (classes, _jar) <- must label (lowerProductionArchiveWith archive mods)
  _ <- must label (assertNoBridgeRt classes)
  _ <- must label (verifyProductionAbiClasses [] classes)
  let text = map (toEnum . fromIntegral)
        (concatMap (BS.unpack . snd) classes)
  if expectFast
    then unless (all (`isInfixOf` text) trialNeedles)
      (failCheck (label ++ " emitted no decimal-fold trial"))
    else unless (not (any (`isInfixOf` text) trialNeedles))
      (failCheck (label ++ " unexpectedly emitted the decimal-fold trial"))
  putStrLn ("ok " ++ label ++ " classes=" ++ show (length classes))

-- Total AST traversals (subtree replacement, collection, renaming)

-- | Apply a function to the immediate subexpressions of a node,
-- including right-hand sides of let-bound binders.
mapExprChildren :: (MstgExpr -> MstgExpr) -> MstgExpr -> MstgExpr
mapExprChildren f expr = case expr of
  MLet rec binds body ->
    MLet rec (map (mapBindChildren f) binds) (f body)
  MLetNoEscape rec binds body ->
    MLetNoEscape rec (map (mapBindChildren f) binds) (f body)
  MCase scrut binder ty alts ->
    MCase (f scrut) binder ty (map (mapAltChildren f) alts)
  MTick tick body -> MTick tick (f body)
  MSpeculativeEval n fast fallback ->
    MSpeculativeEval n (f fast) (f fallback)
  MTmcLoop binder arg body a b c -> MTmcLoop binder arg (f body) a b c
  MSimdCountedLoop n binder bound body -> MSimdCountedLoop n binder bound (f body)
  MChargeBytes n body -> MChargeBytes n (f body)
  MApp {} -> expr
  MVar {} -> expr
  MLit {} -> expr
  MCon {} -> expr
  MOp {} -> expr
  MDirectCall {} -> expr
  MPureRecCall {} -> expr
  MUnboxedReturn {} -> expr
  MAllocCon {} -> expr
  MAllocSelector {} -> expr
  MRegionVirtualCon {} -> expr
  MManagedSlice {} -> expr
  MMakeHaskellWeak {} -> expr

mapAltChildren :: (MstgExpr -> MstgExpr) -> MstgAlt -> MstgAlt
mapAltChildren f (MstgAlt con binders body) = MstgAlt con binders (f body)

mapBindChildren :: (MstgExpr -> MstgExpr) -> MstgBind -> MstgBind
mapBindChildren f (MstgBind binder rhs) =
  MstgBind binder (mapRhsChildren f rhs)

mapRhsChildren :: (MstgExpr -> MstgExpr) -> MstgRhs -> MstgRhs
mapRhsChildren f rhs = case rhs of
  MClosure upd ccs free args body reps dead ->
    MClosure upd ccs free args (f body) reps dead
  MThunk body -> MThunk (f body)
  MSingleEntry body -> MSingleEntry (f body)
  MConRhs {} -> rhs
  MSelector {} -> rhs

-- | Replace every bottom-up occurrence of @old@ by @new@.  Each
-- mutation's @new@ subtree does not contain @old@, so one pass is
-- exact and the caller verifies the AST actually changed.
replaceExpr :: MstgExpr -> MstgExpr -> MstgExpr -> MstgExpr
replaceExpr old new = go
  where
    go expr =
      let rebuilt = mapExprChildren go expr
      in if rebuilt == old then new else rebuilt

replaceBindExpr :: MstgExpr -> MstgExpr -> MstgBind -> MstgBind
replaceBindExpr old new (MstgBind binder rhs) =
  MstgBind binder (mapRhsChildren (replaceExpr old new) rhs)

replaceExprModule :: MstgExpr -> MstgExpr -> MstgModule -> MstgModule
replaceExprModule old new mm = mm { mstgItems = map item (mstgItems mm) }
  where
    item (MBindGroup rec binds) =
      MBindGroup rec (map (replaceBindExpr old new) binds)
    item it@(MStringItem _ _) = it

-- | Immediate subexpressions of a node (for collection).
exprChildren :: MstgExpr -> [MstgExpr]
exprChildren expr = case expr of
  MLet _ binds body -> concatMap bindExprs binds ++ [body]
  MLetNoEscape _ binds body -> concatMap bindExprs binds ++ [body]
  MCase scrut _ _ alts -> scrut : map altBody alts
  MTick _ body -> [body]
  MSpeculativeEval _ fast fallback -> [fast, fallback]
  MTmcLoop _ _ body _ _ _ -> [body]
  MSimdCountedLoop _ _ _ body -> [body]
  MChargeBytes _ body -> [body]
  MApp {} -> []
  MVar {} -> []
  MLit {} -> []
  MCon {} -> []
  MOp {} -> []
  MDirectCall {} -> []
  MPureRecCall {} -> []
  MUnboxedReturn {} -> []
  MAllocCon {} -> []
  MAllocSelector {} -> []
  MRegionVirtualCon {} -> []
  MManagedSlice {} -> []
  MMakeHaskellWeak {} -> []

altBody :: MstgAlt -> MstgExpr
altBody (MstgAlt _ _ body) = body

bindExprs :: MstgBind -> [MstgExpr]
bindExprs (MstgBind _ rhs) = rhsExprs rhs

rhsExprs :: MstgRhs -> [MstgExpr]
rhsExprs rhs = case rhs of
  MClosure _ _ _ _ body _ _ -> [body]
  MThunk body -> [body]
  MSingleEntry body -> [body]
  MConRhs {} -> []
  MSelector {} -> []

-- | Preorder list of every subexpression of a node.
allExprs :: MstgExpr -> [MstgExpr]
allExprs expr = expr : concatMap allExprs (exprChildren expr)

-- | Proper subexpressions of top-level bodies (depth at least
-- one).  The production consumer sits in an enclosing case
-- alternative, never as a top-level body root, so it is
-- searched for only here.
nestedExprsModule :: MstgModule -> [MstgExpr]
nestedExprsModule mm = concatMap itemExprs (mstgItems mm)
  where
    itemExprs (MBindGroup _ binds) =
      concatMap (concatMap (drop 1 . allExprs) . bindExprs) binds
    itemExprs (MStringItem _ _) = []

-- | Rename identities at every occurrence slot (binders, uses,
-- heads, free-variable lists, alt heads).  Constructor and type
-- tables never carry the local identities renamed here.
mapIdentsModule :: (MstgIdent -> MstgIdent) -> MstgModule -> MstgModule
mapIdentsModule f mm = mm { mstgItems = map item (mstgItems mm) }
  where
    item (MBindGroup rec binds) = MBindGroup rec (map bind binds)
    item (MStringItem binder str) = MStringItem (binder' binder) str
    binder' (MstgBinder ident reps exported) = MstgBinder (f ident) reps exported
    bind (MstgBind binder rhs) = MstgBind (binder' binder) (rhs' rhs)
    rhs' rhs = case rhs of
      MClosure upd ccs free args body reps dead ->
        MClosure upd ccs (map f free) (map binder' args) (expr' body) reps dead
      MConRhs tag con args layout -> MConRhs tag (f con) (map arg' args) layout
      MThunk body -> MThunk (expr' body)
      MSingleEntry body -> MSingleEntry (expr' body)
      MSelector n sel arg -> MSelector n (f sel) (arg' arg)
    arg' (MVarArg ident) = MVarArg (f ident)
    arg' a@(MLitArg _) = a
    alt' (MstgAlt con binders body) =
      MstgAlt (con' con) (map binder' binders) (expr' body)
    con' (MDataAlt con) = MDataAlt (f con)
    con' c = c
    ty' (MAlgAlt ty) = MAlgAlt (f ty)
    ty' t = t
    expr' expr = case expr of
      MApp funId args -> MApp (f funId) (map arg' args)
      MVar ident -> MVar (f ident)
      MLit {} -> expr
      MCon con args -> MCon (f con) (map arg' args)
      MOp op args reps ret -> MOp op (map arg' args) reps (fmap f ret)
      MCase scrut binder ty alts ->
        MCase (expr' scrut) (binder' binder) (ty' ty) (map alt' alts)
      MLet rec binds body -> MLet rec (map bind binds) (expr' body)
      MLetNoEscape rec binds body ->
        MLetNoEscape rec (map bind binds) (expr' body)
      MTick tick body -> MTick tick (expr' body)
      MDirectCall funId args reps -> MDirectCall (f funId) (map arg' args) reps
      MPureRecCall funId args n reps ->
        MPureRecCall (f funId) (map arg' args) n reps
      MUnboxedReturn funId args -> MUnboxedReturn (f funId) (map arg' args)
      MAllocCon mode con args -> MAllocCon mode (f con) (map arg' args)
      MAllocSelector n sel arg -> MAllocSelector n (f sel) (arg' arg)
      MSpeculativeEval n fast fallback ->
        MSpeculativeEval n (expr' fast) (expr' fallback)
      MRegionVirtualCon con args -> MRegionVirtualCon (f con) (map arg' args)
      MTmcLoop binder arg body a b c ->
        MTmcLoop (binder' binder) (arg' arg) (expr' body) (f a) (f b) (f c)
      MSimdCountedLoop n binder bound body ->
        MSimdCountedLoop n (binder' binder) (arg' bound) (expr' body)
      MManagedSlice a b c -> MManagedSlice (arg' a) (arg' b) (arg' c)
      MMakeHaskellWeak a b mArg ->
        MMakeHaskellWeak (arg' a) (arg' b) (fmap arg' mArg)
      MChargeBytes n body -> MChargeBytes n (expr' body)

-- Consumer site and fold worker decomposition (structural, by shape)

-- | The one producer/consumer site: a case on
-- @$w$cshowsPrec2 prec n []@ whose default alt feeds the result
-- to a two-argument fold worker with a seed.
data Consumer = Consumer
  { cnsWhole :: MstgExpr
  , cnsCallee :: MstgIdent
  , cnsPrec :: MstgArg
  , cnsN :: MstgArg
  , cnsTail :: MstgArg
  , cnsBinder :: MstgBinder
  , cnsTy :: MstgAltType
  , cnsFold :: MstgIdent
  , cnsRes :: MstgIdent
  , cnsSeed :: MstgArg
  }

isNilTailArg :: MstgArg -> Bool
isNilTailArg (MVarArg t) = miName t == "[]" && miNamespace t == "v"
isNilTailArg _ = False

-- | Exact pinned identities, as in the production matcher.
showWorkerIdent :: MstgIdent
showWorkerIdent = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Show")
  "v" "$w$cshowsPrec2" Nothing Nothing

listTyIdent :: MstgIdent
listTyIdent = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types")
  "t" "List" Nothing Nothing

matchConsumer :: MstgExpr -> Maybe Consumer
matchConsumer expr@(MCase scrut binder ty alts) = case (scrut, alts) of
  (MApp callee [precArg, nArg, tailArg],
   [MstgAlt MDefaultAlt [] (MApp foldId [MVarArg resId, seedArg])])
    | callee == showWorkerIdent
    , isNilTailArg tailArg
    , resId == binderIdent binder
    , binderReps binder == [MstgRep "lifted"]
    , ty == MAlgAlt listTyIdent
    -> Just Consumer
        { cnsWhole = expr, cnsCallee = callee, cnsPrec = precArg
        , cnsN = nArg, cnsTail = tailArg, cnsBinder = binder
        , cnsTy = ty, cnsFold = foldId, cnsRes = resId, cnsSeed = seedArg }
  _ -> Nothing
matchConsumer _ = Nothing

-- | Rebuild the consumer case with chosen prec, tail, and fold
-- arguments (the callee, integer, binder, and alt type are kept).
consumerCase :: Consumer -> MstgArg -> MstgArg -> [MstgArg] -> MstgExpr
consumerCase c precArg tailArg foldArgs =
  MCase (MApp (cnsCallee c) [precArg, cnsN c, tailArg])
    (cnsBinder c) (cnsTy c)
    [MstgAlt MDefaultAlt [] (MApp (cnsFold c) foldArgs)]

findUniqueConsumer :: [MstgModule] -> Either String (Int, Consumer)
findUniqueConsumer mods = case matches of
  [(idx, c)] -> Right (idx, c)
  [] -> Left "no $w$cshowsPrec2 case-to-fold consumer site found"
  _ -> Left "multiple $w$cshowsPrec2 case-to-fold consumer sites found"
  where
    matches =
      [ (idx, c)
      | (idx, mm) <- zip [0 ..] mods
      , expr <- nestedExprsModule mm
      , Just c <- [matchConsumer expr] ]

-- | Top-level binds with their module index, in module order.
topBinds :: [MstgModule] -> [(Int, MstgBind)]
topBinds mods =
  [ (idx, bind)
  | (idx, mm) <- zip [0 ..] mods
  , MBindGroup _ binds <- mstgItems mm
  , bind <- binds ]

findUniqueTopBind :: [MstgModule] -> MstgIdent -> Either String (Int, MstgBind)
findUniqueTopBind mods ident = case matches of
  [(idx, bind)] -> Right (idx, bind)
  [] -> Left ("fold worker bind not found: " ++ miName ident)
  _ -> Left ("multiple fold worker binds for: " ++ miName ident)
  where
    matches = [ (idx, bind)
              | (idx, bind) <- topBinds mods
              , binderIdent (bindBinder bind) == ident ]

bindBinder :: MstgBind -> MstgBinder
bindBinder (MstgBind binder _) = binder

-- | Replace the single top-level bind equal to @old@; 'Nothing'
-- when there is not exactly one such bind.
replaceTopBind :: MstgBind -> MstgBind -> [MstgModule] -> Maybe [MstgModule]
replaceTopBind old new mods
  | count == 1 = Just replaced
  | otherwise = Nothing
  where
    count = length [() | (_, bind) <- topBinds mods, bind == old]
    replaced = map replMod mods
    replMod mm = mm { mstgItems = map replItem (mstgItems mm) }
    replItem (MBindGroup rec binds) =
      MBindGroup rec (map replBind binds)
    replItem it@(MStringItem _ _) = it
    replBind bind = if bind == old then new else bind

-- | Apply a module edit at one module index.
editModule :: Int -> (MstgModule -> MstgModule) -> [MstgModule] -> [MstgModule]
editModule idx f mods =
  [ if i == idx then f mm else mm | (i, mm) <- zip [0 ..] mods ]

-- | Pieces of the fold worker the mutations edit: its exit
-- worker, accumulator formal, head case scrutinee binder, the
-- head case expression itself, and the pure step expression.
data Worker = Worker
  { wkExit :: MstgIdent
  , wkAcc :: MstgIdent
  , wkHeadCase :: MstgExpr
  , wkStep :: MstgExpr
  }

decomposeWorker :: MstgBind -> Maybe Worker
decomposeWorker (MstgBind _ (MClosure _ _ _ [_xsB, accB0] wBody _ _)) = do
  (exitId, accId, hdB, consBody) <- case wBody of
    MCase _ _ _
      [ MstgAlt _ [] (MApp ex [MVarArg a])
      , MstgAlt _ [hd, _tl] cb ] -> Just (ex, a, hd, cb)
    _ -> Nothing
  if accId == binderIdent accB0 then pure () else Nothing
  (headCase, headId, step) <- case consBody of
    MCase _ _ _
      [ MstgAlt _ [_aB] hc@(MCase (MVar hid) _ _
          [MstgAlt _ [_xB] st]) ] -> Just (hc, hid, st)
    _ -> Nothing
  if headId == binderIdent hdB then pure () else Nothing
  -- The head case is nested inside the cons arm's accumulator
  -- case, never the worker body root itself.
  if headCase `elem` drop 1 (allExprs wBody) then pure () else Nothing
  pure Worker { wkExit = exitId, wkAcc = accId
              , wkHeadCase = headCase, wkStep = step }
decomposeWorker _ = Nothing

isPlusPrimop :: MstgExpr -> Bool
isPlusPrimop (MOp (MPrimOp "+#") _ _ _) = True
isPlusPrimop _ = False

-- | First @+#@ primop node in a step expression, if any.
findPlusOp :: MstgExpr -> Maybe MstgExpr
findPlusOp step = case [e | e <- allExprs step, isPlusPrimop e] of
  (e : _) -> Just e
  [] -> Nothing

swapPlusToMinus :: MstgExpr -> MstgExpr
swapPlusToMinus expr = case expr of
  MOp (MPrimOp "+#") args reps ret -> MOp (MPrimOp "-#") args reps ret
  _ -> expr

varArgIdent :: MstgArg -> Maybe MstgIdent
varArgIdent (MVarArg ident) = Just ident
varArgIdent _ = Nothing

-- Mutations of the lifted pair

data Fixture = Fixture
  { fxMods :: [MstgModule]
  , fxConsumerIdx :: Int
  , fxConsumer :: Consumer
  , fxWorkerBind :: MstgBind
  , fxWorker :: Worker
  }

editConsumer :: Fixture -> MstgExpr -> [MstgModule]
editConsumer fx newWhole =
  editModule (fxConsumerIdx fx)
    (replaceExprModule (cnsWhole (fxConsumer fx)) newWhole)
    (fxMods fx)

editWorker :: Fixture -> MstgBind -> Maybe [MstgModule]
editWorker fx newBind =
  replaceTopBind (fxWorkerBind fx) newBind (fxMods fx)

-- | Fresh identity: new name suffix and ordinal offset, so the
-- renamed binder cannot collide with any existing identity.
freshIdent :: MstgIdent -> MstgIdent
freshIdent old = old { miName = miName old ++ "$dfcFresh"
                     , miOrdinal = fmap (+ 1000000) (miOrdinal old) }

renameFresh :: MstgIdent -> MstgIdent -> MstgIdent -> MstgIdent
renameFresh resId nId ident
  | ident == resId || ident == nId = freshIdent ident
  | otherwise = ident

-- | (+) Alpha-rename the result binder and the integer variable
-- to fresh identities.
mutAlpha :: Fixture -> Maybe [MstgModule]
mutAlpha fx = case varArgIdent (cnsN c) of
  Just nId -> Just (editModule (fxConsumerIdx fx)
    (mapIdentsModule (renameFresh (cnsRes c) nId)) (fxMods fx))
  Nothing -> Nothing
  where
    c = fxConsumer fx

-- | (+) A different literal precedence still fires.
mutPrec :: Fixture -> Maybe [MstgModule]
mutPrec fx = case cnsPrec c of
  MLitArg (NumberLit "int" _) ->
    Just (editConsumer fx (consumerCase c prec' (cnsTail c) foldArgs))
  _ -> Nothing
  where
    c = fxConsumer fx
    prec' = MLitArg (NumberLit "int" "11")
    foldArgs = [MVarArg (cnsRes c), cnsSeed c]

-- | (-) Producer tail is no longer the empty list.
mutTail :: Fixture -> Maybe [MstgModule]
mutTail fx = case varArgIdent (cnsSeed c) of
  Just _ -> Just (editConsumer fx
    (consumerCase c (cnsPrec c) (cnsSeed c) foldArgs))
  Nothing -> Nothing
  where
    c = fxConsumer fx
    foldArgs = [MVarArg (cnsRes c), cnsSeed c]

-- | (-) The fold consumes the seed where the producer result
-- use belongs.
mutUse :: Fixture -> Maybe [MstgModule]
mutUse fx = case varArgIdent (cnsSeed c) of
  Just _ -> Just (editConsumer fx
    (consumerCase c (cnsPrec c) (cnsTail c) [cnsSeed c, cnsSeed c]))
  Nothing -> Nothing
  where
    c = fxConsumer fx

-- | (-) The case binder itself as seed.  The seed lane is
-- resolved in the enclosing environment, before this binder
-- is bound, so the binder identity is neither a local slot
-- nor a static top-level @I#@ seed, however its name may
-- coincide with live enclosing locals.
mutBinderSeed :: Fixture -> Maybe [MstgModule]
mutBinderSeed fx = Just (editConsumer fx
  (consumerCase c (cnsPrec c) (cnsTail c) foldArgs))
  where
    c = fxConsumer fx
    foldArgs = [MVarArg (cnsRes c), MVarArg (cnsRes c)]

-- | (-) Alternate seed: the fold worker itself (a top-level
-- closure, not a static @I#@ and not a local reference lane).
mutSeed :: Fixture -> Maybe [MstgModule]
mutSeed fx = Just (editConsumer fx
  (consumerCase c (cnsPrec c) (cnsTail c) foldArgs))
  where
    c = fxConsumer fx
    foldArgs = [MVarArg (cnsRes c), MVarArg (cnsFold c)]

-- | (+) General alternate pure step: @+#@ becomes @-#@.
mutAltStep :: Fixture -> Maybe [MstgModule]
mutAltStep fx = case findPlusOp (wkStep (fxWorker fx)) of
  Just oldOp -> editWorker fx
    (replaceBindExpr oldOp (swapPlusToMinus oldOp) (fxWorkerBind fx))
  Nothing -> Nothing

-- | (-) Applied step: the step returns through the exit worker
-- (an application), so no pure scalar step exists to fuse.
mutStepEffect :: Fixture -> Maybe [MstgModule]
mutStepEffect fx = editWorker fx
  (replaceBindExpr (wkStep wk) (MApp (wkExit wk) [MVarArg (wkAcc wk)])
                     (fxWorkerBind fx))
  where
    wk = fxWorker fx

-- | (-) Head scrutinee is the accumulator, not the element.
mutHead :: Fixture -> Maybe [MstgModule]
mutHead fx = case wkHeadCase wk of
  MCase _ hb ht alts ->
    editWorker fx (replaceBindExpr (wkHeadCase wk)
                     (MCase (MVar (wkAcc wk)) hb ht alts)
                     (fxWorkerBind fx))
  _ -> Nothing
  where
    wk = fxWorker fx

runMut :: [L.Manifest] -> [MstgModule] -> String -> Bool
       -> Maybe [MstgModule] -> IO ()
runMut archive lifted label expectFast mutated = case mutated of
  Nothing -> failCheck (label ++ ": mutation pattern not found in real input")
  Just mods -> do
    unless (mods /= lifted)
      (failCheck (label ++ ": mutation left the AST unchanged"))
    runLeg archive label expectFast mods

liftModule :: FilePath -> IO MstgModule
liftModule path = do
  raw <- BS.readFile path
  mm <- must path (thawText raw)
  pure (lambdaLift mm)

runAll :: FilePath -> FilePath -> FilePath -> IO ()
runAll manDir harnessPath mainPath = do
  archive <- forM [0 .. 207 :: Int] $ \i -> do
    raw <- BS.readFile (manDir </> show i)
    must ("manifest " ++ show i)
      (L.decodeManifest (T.unpack (TE.decodeUtf8 raw)))
  liftedHarness <- liftModule harnessPath
  liftedMain <- liftModule mainPath
  let lifted = [liftedHarness, liftedMain]
  (cIdx, consumer) <- must "find-consumer" (findUniqueConsumer lifted)
  (_wIdx, workerBind) <-
    must "find-worker" (findUniqueTopBind lifted (cnsFold consumer))
  worker <- case decomposeWorker workerBind of
    Just wk -> pure wk
    Nothing -> failCheck "decompose-worker refused: fold worker shape not recognised"
  let fx = Fixture { fxMods = lifted, fxConsumerIdx = cIdx
                   , fxConsumer = consumer, fxWorkerBind = workerBind
                   , fxWorker = worker }
  runLeg archive "regression-unmodified" True lifted
  runMut archive lifted "positive-alpha-rename" True (mutAlpha fx)
  runMut archive lifted "positive-alternate-step" True (mutAltStep fx)
  runMut archive lifted "positive-prec-literal" True (mutPrec fx)
  runMut archive lifted "negative-tail-nonempty" False (mutTail fx)
  runMut archive lifted "negative-consumer-use" False (mutUse fx)
  runMut archive lifted "negative-binder-seed" False (mutBinderSeed fx)
  runMut archive lifted "negative-consumer-head" False (mutHead fx)
  runMut archive lifted "negative-step-effect" False (mutStepEffect fx)
  runMut archive lifted "negative-alternate-seed" False (mutSeed fx)
  putStrLn "JvmDecimalFoldCheck: ok"

main :: IO ()
main = do
  args <- getArgs
  case args of
    [manDir, harnessPath, mainPath] -> runAll manDir harnessPath mainPath
    _ -> failCheck
      "usage: JvmDecimalFoldCheck <manifest-dir> <Harness.mstg> <Main.mstg>"
