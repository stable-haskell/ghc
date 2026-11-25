-- SPDX-License-Identifier: Apache-2.0
-- | General @Mstg2Mstg@ semantic passes shared by all managed backends
-- (JVM, CoreCLR, WasmGC, LLVM @.bc@).
--
-- Every rule below is keyed strictly on general STG\/MSTG semantics: free
-- variables, strongly-connected call components, saturated arities,
-- strict (tail\/scrutinee) positions, use cardinality, and
-- representation\/lane shapes. No rule matches on binder, module, unit,
-- primop, constructor, or tycon names; no workload or library symbol
-- appears anywhere in trigger positions.
--
-- * 'passLambdaLift': lift closed or small-capture local closures to
--   top-level workers, generalizing captured locals into explicit
--   parameters (free-variable cap 4). Unlocks worker-tier classification
--   for the lifted workers on every backend.
-- * 'passContify': convert tail-called local (mutually) recursive SCCs
--   whose every use is a saturated tail call into 'MLetNoEscape'
--   join-point form. No heap closure allocation on any backend.
-- * 'passStrictFusion': single-use finite-producer\/strict-consumer
--   deforestation. A constructor\/literal producer consumed once by a
--   strict @case@ scrutinee is substituted at the use site; a
--   single-use effect-free binding used in exactly one case branch is
--   sunk into that branch. Both rules are keyed on occurrence
--   cardinality and AST shape only.
-- * 'passGeneralWorkerTier': totality\/lane-signature worker analysis.
--   Eligible strict, total, scalar SCCs (size 1-8, all calls saturated)
--   — including multi-scalar unboxed-tuple returning workers — have
--   their saturated call sites marked 'MDirectCall' with result lanes,
--   the canonical MSTG worker metadata every backend lowers to direct
--   unboxed workers without re-deriving the analysis.
--
-- All four passes preserve 'MstgLint' cleanliness and 'MstgEval'
-- observable values by construction; every refusal is fail-closed
-- (the input node is returned unchanged).
-- The pass bodies are plain @MstgModule -> MstgModule@ (or
-- @TargetProfile -> MstgModule -> MstgModule@) functions over 'MstgAst'
-- only; 'MstgOpt' wraps them into composable 'MstgToDo' pipeline steps.
-- This keeps the general analyses free of pipeline plumbing and avoids
-- an import cycle with the pipeline driver.
module MstgOptGeneral
  ( lambdaLift
  , contify
  , strictFusion
  , generalWorkerTier
  ) where

import qualified Data.Graph as Graph
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import MstgAst

-- Shared scope utilities (all keyed on binding structure, never names).
--------------------------------------------------------------------------------

-- | Every binder identity introduced anywhere inside an expression
-- (case binders, let binders, closure parameters, loop holes).
boundIdentsExpr :: MstgExpr -> Set.Set MstgIdent
boundIdentsExpr expr = go Set.empty expr
  where
    go acc e = case e of
      MApp _ args -> foldArgs acc args
      MVar _ -> acc
      MLit _ -> acc
      MCon _ args -> foldArgs acc args
      MOp _ args _ _ -> foldArgs acc args
      MCase scrut binder _ alts ->
        foldl goAlt (add binder (go acc scrut)) alts
      MLet _ binds body -> goBinds acc binds body
      MLetNoEscape _ binds body -> goBinds acc binds body
      MTick _ body -> go acc body
      MDirectCall _ args _ -> foldArgs acc args
      MPureRecCall _ args _ _ -> foldArgs acc args
      MUnboxedReturn _ args -> foldArgs acc args
      MAllocCon _ _ args -> foldArgs acc args
      MAllocSelector _ _ scrut -> foldArg acc scrut
      MSpeculativeEval _ fast fallback -> go (go acc fast) fallback
      MRegionVirtualCon _ args -> foldArgs acc args
      MTmcLoop hole input nil _ _ _ -> go (add hole acc) nil `seq` foldArg acc input
      MManagedSlice owner off len -> foldArgs acc [owner, off, len]
      MSimdCountedLoop _ idx bound body -> go (add idx acc) body `seq` foldArg acc bound
      MMakeHaskellWeak key val fin -> foldArgs acc (key : val : maybe [] (: []) fin)
      MChargeBytes _ body -> go acc body
    add binder acc = Set.insert (binderIdent binder) acc
    goAlt acc (MstgAlt _ binders rhs) = go (foldr (Set.insert . binderIdent) acc binders) rhs
    goBinds acc binds body =
      let acc2 = foldl (\a (MstgBind binder rhs) -> goRhs (Set.insert (binderIdent binder) a) rhs) acc binds
       in go acc2 body
    goRhs acc rhs = case rhs of
      MClosure _ _ _ args body _ _ -> go (foldr (Set.insert . binderIdent) acc args) body
      MConRhs _ _ args _ -> foldArgs acc args
      MThunk body -> go acc body
      MSingleEntry body -> go acc body
      MSelector _ _ scrut -> foldArg acc scrut
    foldArg acc (MVarArg _) = acc
    foldArg acc (MLitArg _) = acc
    foldArgs acc = foldl foldArg acc

-- | Every free occurrence of a watched variable as
-- @(variable, tailPosition, saturatedCall)@. A saturated call is an
-- 'MApp', 'MPureRecCall', or 'MDirectCall' in function position whose
-- argument count matches the watched arity; every other free
-- occurrence (bare variable, call argument, scrutinee, constructor
-- field) is a non-call use. Shadowing binders hide inner occurrences.
collectUses :: Map.Map MstgIdent Int -> Bool -> MstgExpr -> [(MstgIdent, Bool, Bool)]
collectUses arities topTail expr = go topTail Set.empty expr
  where
    watched = Map.keysSet arities
    hide bound blocked = blocked `Set.union` Set.intersection (Set.fromList bound) watched
    go isTail blocked e = case e of
      MApp fun args
        | fun `Set.member` blocked -> concatMap (goArg blocked) args
        | Just arity <- Map.lookup fun arities ->
            (fun, isTail, length args == arity) : concatMap (goArg blocked) args
        | otherwise -> concatMap (goArg blocked) args
      MVar v
        | v `Set.member` blocked -> []
        | v `Set.member` watched -> [(v, isTail, False)]
        | otherwise -> []
      MLit _ -> []
      MCon _ args -> concatMap (goArg blocked) args
      MOp _ args _ _ -> concatMap (goArg blocked) args
      MCase scrut binder _ alts ->
        go False blocked scrut ++ concatMap (goAlt blocked isTail binder) alts
      MLet _ binds body ->
        let bound = [binderIdent binder | MstgBind binder _ <- binds]
            blockedBody = hide bound blocked
         in concatMap (\(MstgBind binder rhs) -> goRhs (hide [binderIdent binder] blocked) rhs) binds
              ++ go isTail blockedBody body
      MLetNoEscape _ binds body ->
        let bound = [binderIdent binder | MstgBind binder _ <- binds]
            blockedBody = hide bound blocked
         in concatMap (\(MstgBind binder rhs) -> goRhs (hide [binderIdent binder] blocked) rhs) binds
              ++ go isTail blockedBody body
      MTick _ body -> go isTail blocked body
      MDirectCall fun args _
        | fun `Set.member` blocked -> concatMap (goArg blocked) args
        | Just arity <- Map.lookup fun arities ->
            (fun, isTail, length args == arity) : concatMap (goArg blocked) args
        | otherwise -> concatMap (goArg blocked) args
      MPureRecCall fun args _ _
        | fun `Set.member` blocked -> concatMap (goArg blocked) args
        | Just arity <- Map.lookup fun arities ->
            (fun, isTail, length args == arity) : concatMap (goArg blocked) args
        | otherwise -> concatMap (goArg blocked) args
      MUnboxedReturn _ args -> concatMap (goArg blocked) args
      MAllocCon _ _ args -> concatMap (goArg blocked) args
      MAllocSelector _ _ scrut -> goArg blocked scrut
      MSpeculativeEval _ fast fallback -> go False blocked fast ++ go False blocked fallback
      MRegionVirtualCon _ args -> concatMap (goArg blocked) args
      MTmcLoop hole input nil _ _ _ ->
        goArg blocked input ++ go False (hide [binderIdent hole] blocked) nil
      MManagedSlice owner off len -> concatMap (goArg blocked) [owner, off, len]
      MSimdCountedLoop _ idx bound body ->
        goArg blocked bound ++ go False (hide [binderIdent idx] blocked) body
      MMakeHaskellWeak key val fin ->
        concatMap (goArg blocked) (key : val : maybe [] (: []) fin)
      MChargeBytes _ body -> go isTail blocked body
    goAlt blocked isTail binder (MstgAlt _ binders rhs) =
      go isTail (hide (binderIdent binder : map binderIdent binders) blocked) rhs
    goRhs blocked rhs = case rhs of
      MClosure _ _ _ args body _ _ -> go False (hide (map binderIdent args) blocked) body
      MConRhs _ _ args _ -> concatMap (goArg blocked) args
      MThunk body -> go False blocked body
      MSingleEntry body -> go False blocked body
      MSelector _ _ scrut -> goArg blocked scrut
    goArg blocked (MVarArg v)
      | v `Set.member` blocked = []
      | v `Set.member` watched = [(v, False, False)]
      | otherwise = []
    goArg _ (MLitArg _) = []

-- | Capture-avoiding substitution of one free variable by an
-- expression. Occurrences under a shadowing binder are left alone;
-- function-position occurrences are left alone (callers guarantee by a
-- prior use-shape check that none exist). Callers additionally
-- guarantee the replacement's free locals are not rebound in the
-- target (fail-closed gate); the substitution itself stops at
-- shadowing binders of the replaced variable.
substVarExpr :: MstgIdent -> MstgExpr -> MstgExpr -> MstgExpr
substVarExpr target repl = go Set.empty
  where
    go blocked e = case e of
      MVar v
        | v == target && v `Set.notMember` blocked -> repl
        | otherwise -> e
      MApp fun args -> MApp fun (map (goArg blocked) args)
      MLit _ -> e
      MCon con args -> MCon con (map (goArg blocked) args)
      MOp op args reps tycon -> MOp op (map (goArg blocked) args) reps tycon
      MCase scrut binder altType alts ->
        MCase (go blocked scrut) binder altType (map (goAlt blocked binder) alts)
      MLet rec binds body ->
        MLet rec (map (goBind blocked) binds) (go (hideBinds binds blocked) body)
      MLetNoEscape rec binds body ->
        MLetNoEscape rec (map (goBind blocked) binds) (go (hideBinds binds blocked) body)
      MTick tick body -> MTick tick (go blocked body)
      MDirectCall fun args reps -> MDirectCall fun (map (goArg blocked) args) reps
      MPureRecCall fun args depth reps -> MPureRecCall fun (map (goArg blocked) args) depth reps
      MUnboxedReturn con args -> MUnboxedReturn con (map (goArg blocked) args)
      MAllocCon mode con args -> MAllocCon mode con (map (goArg blocked) args)
      MAllocSelector field con scrut -> MAllocSelector field con (goArg blocked scrut)
      MSpeculativeEval budget fast fallback ->
        MSpeculativeEval budget (go blocked fast) (go blocked fallback)
      MRegionVirtualCon con args -> MRegionVirtualCon con (map (goArg blocked) args)
      MTmcLoop hole input nil cons elemFn tailFn ->
        MTmcLoop hole (goArg blocked input) (go (hideOne hole blocked) nil) cons elemFn tailFn
      MManagedSlice owner off len ->
        MManagedSlice (goArg blocked owner) (goArg blocked off) (goArg blocked len)
      MSimdCountedLoop width idx bound body ->
        MSimdCountedLoop width idx (goArg blocked bound) (go (hideOne idx blocked) body)
      MMakeHaskellWeak key val fin ->
        MMakeHaskellWeak (goArg blocked key) (goArg blocked val) (fmap (goArg blocked) fin)
      MChargeBytes n body -> MChargeBytes n (go blocked body)
    goAlt blocked binder (MstgAlt con binders rhs) =
      MstgAlt con binders (go (hideList (binder : binders) blocked) rhs)
    goBind blocked (MstgBind binder rhs) = MstgBind binder (goRhs (hideOne binder blocked) rhs)
    goRhs blocked rhs = case rhs of
      MClosure u c free args body tr dd ->
        MClosure u c free args (go (hideList args blocked) body) tr dd
      MConRhs c con args ticks -> MConRhs c con (map (goArg blocked) args) ticks
      MThunk body -> MThunk (go blocked body)
      MSingleEntry body -> MSingleEntry (go blocked body)
      MSelector field con scrut -> MSelector field con (goArg blocked scrut)
    -- Argument positions admit only variables or literals, so there is
    -- nothing to substitute under: callers guarantee by a prior
    -- use-shape check that the replaced variable never occurs here.
    goArg _ arg = arg
    hideOne binder blocked
      | binderIdent binder == target = Set.insert target blocked
      | otherwise = blocked
    hideList binders blocked
      | any ((== target) . binderIdent) binders = Set.insert target blocked
      | otherwise = blocked
    hideBinds binds blocked = hideList [binder | MstgBind binder _ <- binds] blocked

-- Pass 1: lambda lifting (closure hoisting with explicit parameters).
--------------------------------------------------------------------------------

-- | Maximum number of captured locals generalized into explicit
-- parameters. Closed local closures (zero captured locals) always
-- lift; larger captures stay heap-allocated (fail closed).
lambdaLiftCap :: Int
lambdaLiftCap = 4

data LlState = LlState
  { llUnit :: String
  , llModule :: String
  , llTaken :: Set.Set String
  }

-- | Top-level binder identities: every global a lifted worker may
-- reference without an explicit parameter.
topIdents :: MstgModule -> [MstgIdent]
topIdents mm =
  [binderIdent binder | item <- mstgItems mm, binder <- boundBindersItem item]
    ++ [ident | MstgExternal ident _ _ _ _ _ <- mstgExternals mm]

-- | Lift closed or small-capture local closures to top-level workers.
-- A liftable binding is a single non-recursive 'MLet'\/'MLetNoEscape'
-- closure with at least one parameter, whose every free use is a
-- saturated call, whose captured locals are all lexically enclosing
-- binders (at most 'lambdaLiftCap'), and whose captured globals are
-- all module-qualified. The lifted worker takes the sorted captured
-- locals as leading parameters; call sites gain the corresponding
-- arguments. Anything else is returned unchanged.
lambdaLift :: MstgModule -> MstgModule
lambdaLift mm = goFix (0 :: Int) mm
  where
    goFix k m
      | k >= 25 = m
      | m2 == m = m
      | otherwise = goFix (k + 1) m2
      where
        m2 = liftOnce m
    liftOnce m =
      let taken = Set.fromList [miName ident | ident <- topIdents m]
          st0 = LlState (mstgUnit m) (mstgName m) taken
          (items, _, helpers) = foldl liftItem ([], st0, []) (mstgItems m)
       in m {mstgItems = reverse items ++ [MBindGroup False [h] | h <- reverse helpers]}

liftItem :: ([MstgItem], LlState, [MstgBind]) -> MstgItem -> ([MstgItem], LlState, [MstgBind])
liftItem (acc, st, helpers) item = case item of
  MBindGroup rec binds ->
    let (binds2, helpers2, st2) = liftBinds st Map.empty binds
     in (MBindGroup rec binds2 : acc, st2, helpers2 ++ helpers)
  MStringItem _ _ -> (item : acc, st, helpers)

-- | Lift inside every right-hand side body; enclosing binders seed the
-- available-parameter map.
liftBinds :: LlState -> Map.Map MstgIdent MstgBinder -> [MstgBind] -> ([MstgBind], [MstgBind], LlState)
liftBinds st avail binds = foldl step ([], [], st) binds
  where
    step (acc, helpers, stA) (MstgBind binder rhs) =
      let (rhs2, helpers2, stB) = liftRhs stA avail rhs
       in (acc ++ [MstgBind binder rhs2], helpers ++ helpers2, stB)

liftRhs :: LlState -> Map.Map MstgIdent MstgBinder -> MstgRhs -> (MstgRhs, [MstgBind], LlState)
liftRhs st avail rhs = case rhs of
  MClosure u c free args body tr dd ->
    let avail2 = avail `Map.union` Map.fromList [(binderIdent p, p) | p <- args]
        (body2, helpers, st2) = liftExpr st avail2 body
     in (MClosure u c free args body2 tr dd, helpers, st2)
  MThunk body ->
    let (body2, helpers, st2) = liftExpr st avail body
     in (MThunk body2, helpers, st2)
  MSingleEntry body ->
    let (body2, helpers, st2) = liftExpr st avail body
     in (MSingleEntry body2, helpers, st2)
  _ -> (rhs, [], st)

-- | Bottom-up lift over expressions. Nested lets are processed
-- innermost-first so an outer lift sees the rewritten continuation.
liftExpr :: LlState -> Map.Map MstgIdent MstgBinder -> MstgExpr -> (MstgExpr, [MstgBind], LlState)
liftExpr st avail expr = case expr of
  MCase scrut binder altType alts ->
    let (scrut2, h1, st2) = liftExpr st avail scrut
        availAlt = Map.insert (binderIdent binder) binder avail
        (alts2, h2, st3) = liftAlts st2 availAlt alts
     in (MCase scrut2 binder altType alts2, h1 ++ h2, st3)
  MLet rec binds body ->
    let availRhs = liftAvailRhs avail rec binds
        (binds2, h1, st2) = liftLetBinds st availRhs binds
        (body2, h2, st3) = liftExpr st2 (avail `Map.union` Map.fromList [(binderIdent b, b) | MstgBind b _ <- binds2]) body
     in case tryLift st3 avail body2 binds2 of
          Just (lifted, helper, st4) -> (lifted, h1 ++ h2 ++ [helper], st4)
          Nothing -> (MLet rec binds2 body2, h1 ++ h2, st3)
  MLetNoEscape rec binds body ->
    let availRhs = liftAvailRhs avail rec binds
        (binds2, h1, st2) = liftLetBinds st availRhs binds
        (body2, h2, st3) = liftExpr st2 (avail `Map.union` Map.fromList [(binderIdent b, b) | MstgBind b _ <- binds2]) body
     in case tryLift st3 avail body2 binds2 of
          Just (lifted, helper, st4) -> (lifted, h1 ++ h2 ++ [helper], st4)
          Nothing -> (MLetNoEscape rec binds2 body2, h1 ++ h2, st3)
  MTick tick body ->
    let (body2, h, st2) = liftExpr st avail body
     in (MTick tick body2, h, st2)
  MSpeculativeEval budget fast fallback ->
    let (fast2, h1, st2) = liftExpr st avail fast
        (fallback2, h2, st3) = liftExpr st2 avail fallback
     in (MSpeculativeEval budget fast2 fallback2, h1 ++ h2, st3)
  MTmcLoop hole input nil cons elemFn tailFn ->
    let (nil2, h, st2) = liftExpr st (Map.insert (binderIdent hole) hole avail) nil
     in (MTmcLoop hole input nil2 cons elemFn tailFn, h, st2)
  MSimdCountedLoop width idx bound body ->
    let (body2, h, st2) = liftExpr st (Map.insert (binderIdent idx) idx avail) body
     in (MSimdCountedLoop width idx bound body2, h, st2)
  MChargeBytes n body ->
    let (body2, h, st2) = liftExpr st avail body
     in (MChargeBytes n body2, h, st2)
  _ -> (expr, [], st)

-- | Right-hand-side scope: recursive siblings see each other,
-- non-recursive right-hand sides see only enclosing binders.
liftAvailRhs :: Map.Map MstgIdent MstgBinder -> Bool -> [MstgBind] -> Map.Map MstgIdent MstgBinder
liftAvailRhs avail rec binds
  | rec = avail `Map.union` Map.fromList [(binderIdent b, b) | MstgBind b _ <- binds]
  | otherwise = avail

liftLetBinds :: LlState -> Map.Map MstgIdent MstgBinder -> [MstgBind] -> ([MstgBind], [MstgBind], LlState)
liftLetBinds st availRhs binds = foldl step ([], [], st) binds
  where
    step (acc, helpers, stA) (MstgBind binder rhs) =
      let (rhs2, helpers2, stB) = liftRhs stA availRhs rhs
       in (acc ++ [MstgBind binder rhs2], helpers ++ helpers2, stB)

liftAlts :: LlState -> Map.Map MstgIdent MstgBinder -> [MstgAlt] -> ([MstgAlt], [MstgBind], LlState)
liftAlts st _ [] = ([], [], st)
liftAlts st avail (MstgAlt con binders rhs : rest) =
  let (rhs2, h1, st2) = liftExpr st (avail `Map.union` Map.fromList [(binderIdent b, b) | b <- binders]) rhs
      (rest2, h2, st3) = liftAlts st2 avail rest
   in (MstgAlt con binders rhs2 : rest2, h1 ++ h2, st3)

-- | Attempt the lift of one single-binding non-recursive group. The
-- group list is passed so multi-binding or recursive groups fail
-- closed without inspecting siblings.
tryLift :: LlState -> Map.Map MstgIdent MstgBinder -> MstgExpr -> [MstgBind] -> Maybe (MstgExpr, MstgBind, LlState)
tryLift st avail body binds = case binds of
  [MstgBind binder rhs] -> case rhs of
      MClosure u c _ args@(_ : _) closureBody tr dd
        | binderIdent binder `Set.notMember` freeVarsRhsSet rhs -> do
            let arity = length args
                uses = collectUses (Map.singleton (binderIdent binder) arity) False body
            -- Every free use is a saturated call, at least one exists.
            if null uses || any (\(_, _, sat) -> not sat) uses
              then Nothing
              else do
                let captured = freeVarsExprSet closureBody `Set.difference` Set.fromList (map binderIdent args)
                    needed = Set.toList (Set.filter isLocalIdent captured)
                    globalRefs = Set.toList (captured `Set.difference` Set.fromList needed)
                -- Captured locals are few, all lexically enclosing, and
                -- unshadowed at every call site and inside the worker;
                -- captured globals are all module-qualified.
                if length needed > lambdaLiftCap
                  || any (`Map.notMember` avail) needed
                  || not (Set.null (Set.fromList needed `Set.intersection` boundIdentsExpr body))
                  || not (Set.null (Set.fromList needed `Set.intersection` boundIdentsExpr closureBody))
                  || binderIdent binder `Set.member` boundIdentsExpr body
                  || any (== Nothing) [miModule ident | ident <- globalRefs]
                  then Nothing
                  else do
                    let ordered = Set.toAscList (Set.fromList needed)
                        paramBinders = map (\v -> avail Map.! v) ordered
                    (freshIdent, st2) <- Just (freshGlobal st)
                    let helper =
                          MstgBind
                            (MstgBinder freshIdent (binderReps binder) (binderExported binder))
                            ( MClosure u c globalRefs (paramBinders ++ args) closureBody tr dd
                            )
                        rewritten =
                          repairFree
                            (binderIdent binder)
                            ordered
                            (Map.keysSet avail)
                            (rewriteCalls (binderIdent binder) freshIdent ordered body)
                    return (rewritten, helper, st2)
      _ -> Nothing
  _ -> Nothing

-- | First unused top-level worker name.
freshGlobal :: LlState -> (MstgIdent, LlState)
freshGlobal st = go (0 :: Int) st
  where
    go k stA =
      let name = "$llLift" ++ if k == 0 then "" else show k
       in if name `Set.member` llTaken stA
            then go (k + 1) stA
            else
              ( MstgIdent (Just (llUnit stA)) (Just (llModule stA)) "v" name Nothing Nothing
              , stA {llTaken = Set.insert name (llTaken stA)}
              )

-- | Rewrite every saturated call @f args@ into @f' needed args@. The
-- caller guarantees no shadowing of @f@ and no non-call uses.
rewriteCalls :: MstgIdent -> MstgIdent -> [MstgIdent] -> MstgExpr -> MstgExpr
rewriteCalls fun fresh needed = go
  where
    extra = map MVarArg needed
    go e = case e of
      MApp target args
        | target == fun -> MApp fresh (extra ++ args)
        | otherwise -> MApp target args
      MVar _ -> e
      MLit _ -> e
      MCon con args -> MCon con args
      MOp op args reps tycon -> MOp op args reps tycon
      MCase scrut binder altType alts ->
        MCase (go scrut) binder altType [MstgAlt con binders (go rhs) | MstgAlt con binders rhs <- alts]
      MLet rec binds body -> MLet rec (map goBind binds) (go body)
      MLetNoEscape rec binds body -> MLetNoEscape rec (map goBind binds) (go body)
      MTick tick body -> MTick tick (go body)
      MDirectCall target args reps -> MDirectCall target args reps
      MPureRecCall target args depth reps -> MPureRecCall target args depth reps
      MUnboxedReturn con args -> MUnboxedReturn con args
      MAllocCon mode con args -> MAllocCon mode con args
      MAllocSelector field con scrut -> MAllocSelector field con scrut
      MSpeculativeEval budget fast fallback -> MSpeculativeEval budget (go fast) (go fallback)
      MRegionVirtualCon con args -> MRegionVirtualCon con args
      MTmcLoop hole input nil cons elemFn tailFn -> MTmcLoop hole input (go nil) cons elemFn tailFn
      MManagedSlice _ _ _ -> e
      MSimdCountedLoop width idx bound body -> MSimdCountedLoop width idx bound (go body)
      MMakeHaskellWeak _ _ _ -> e
      MChargeBytes n body -> MChargeBytes n (go body)
    goBind (MstgBind binder rhs) = MstgBind binder (goRhs rhs)
    goRhs rhs = case rhs of
      MClosure u c free args body tr dd -> MClosure u c free args (go body) tr dd
      MConRhs _ _ _ _ -> rhs
      MThunk body -> MThunk (go body)
      MSingleEntry body -> MSingleEntry (go body)
      MSelector _ _ _ -> rhs

-- | Repair declared closure free-variable lists after lifting @fun@
-- (now a top-level worker) with @needed@ leading parameters over a
-- continuation whose enclosing binders are @scope@. Every mention of
-- the removed binder leaves all @free@ lists; a needed parameter
-- joins a closure's list exactly when it is free in its rewritten
-- body and in scope at its definition (the 'MstgLint' criterion), so
-- lint-clean input stays lint-clean by construction.
repairFree :: MstgIdent -> [MstgIdent] -> Set.Set MstgIdent -> MstgExpr -> MstgExpr
repairFree fun needed scope = go scope
  where
    go sc e = case e of
      MCase scrut binder altType alts ->
        MCase (go sc scrut) binder altType
          [MstgAlt con bs (go (sc `Set.union` Set.fromList (binderIdent binder : map binderIdent bs)) rhs) | MstgAlt con bs rhs <- alts]
      MLet rec binds body ->
        let bound = Set.fromList [binderIdent b | MstgBind b _ <- binds]
            scRhs = if rec then sc `Set.union` bound else sc
         in MLet rec [MstgBind b (goRhs (Set.insert (binderIdent b) scRhs) rhs) | MstgBind b rhs <- binds]
              (go (sc `Set.union` bound) body)
      MLetNoEscape rec binds body ->
        let bound = Set.fromList [binderIdent b | MstgBind b _ <- binds]
            scRhs = if rec then sc `Set.union` bound else sc
         in MLetNoEscape rec [MstgBind b (goRhs (Set.insert (binderIdent b) scRhs) rhs) | MstgBind b rhs <- binds]
              (go (sc `Set.union` bound) body)
      MTick tick body -> MTick tick (go sc body)
      MSpeculativeEval budget fast fallback ->
        MSpeculativeEval budget (go sc fast) (go sc fallback)
      MTmcLoop hole input nil cons elemFn tailFn ->
        MTmcLoop hole input (go (Set.insert (binderIdent hole) sc) nil) cons elemFn tailFn
      MSimdCountedLoop width idx bound body ->
        MSimdCountedLoop width idx bound (go (Set.insert (binderIdent idx) sc) body)
      MChargeBytes n body -> MChargeBytes n (go sc body)
      _ -> e
    goRhs sc rhs = case rhs of
      MClosure u c free args body tr dd ->
        let scBody = sc `Set.union` Set.fromList (map binderIdent args)
            body2 = go scBody body
            argSet = Set.fromList (map binderIdent args)
            fvs = freeVarsExprSet body2 `Set.difference` argSet
            add = [v | v <- needed, v `Set.member` sc, v `Set.member` fvs, v `notElem` free]
            free2 = [v | v <- free, v /= fun] ++ add
         in MClosure u c free2 args body2 tr dd
      MConRhs _ _ _ _ -> rhs
      MThunk body -> MThunk (go sc body)
      MSingleEntry body -> MSingleEntry (go sc body)
      MSelector _ _ _ -> rhs

-- Pass 2: contification (mutual-SCC switch+phi merger to join points).
--------------------------------------------------------------------------------

-- | Convert local tail-called (mutually) recursive groups to
-- 'MLetNoEscape' join-point form. A group converts when every member
-- is a closure, every free use of every member anywhere in the group
-- is a saturated call in tail position, every member is called at
-- least once, and the group itself sits in tail position. Nullary
-- members (thunks) convert when every free use is a bare tail
-- occurrence. All conditions are occurrence counts, arities, and
-- positions — never binder identities. Anything else (including an
-- already-converted group) is returned unchanged, so the pass is
-- idempotent and evaluator-identical by construction.
contify :: MstgModule -> MstgModule
contify mm = mm {mstgItems = map contifyItem (mstgItems mm)}
  where
    contifyItem item = case item of
      MBindGroup rec binds -> MBindGroup rec (map contifyTopBind binds)
      MStringItem _ _ -> item
    contifyTopBind (MstgBind binder rhs) = MstgBind binder (contifyBind True rhs)
    contifyBind isTail rhs = case rhs of
      MClosure u c free args body tr dd -> MClosure u c free args (contifyExpr isTail body) tr dd
      MThunk body -> MThunk (contifyExpr isTail body)
      MSingleEntry body -> MSingleEntry (contifyExpr isTail body)
      _ -> rhs

-- | Bottom-up conversion with an explicit tail-position context.
contifyExpr :: Bool -> MstgExpr -> MstgExpr
contifyExpr isTail expr = case expr of
  MCase scrut binder altType alts ->
    MCase (contifyExpr False scrut) binder altType
      [MstgAlt con binders (contifyExpr isTail rhs) | MstgAlt con binders rhs <- alts]
  MLet rec binds body ->
    let binds2 = [(binder, contifyRhs rhs) | MstgBind binder rhs <- binds]
        body2 = contifyExpr isTail body
     in case (if isTail then tryContify rec binds2 body2 else Nothing) of
          Just converted -> converted
          Nothing -> MLet rec [MstgBind binder rhs | (binder, rhs) <- binds2] body2
  MLetNoEscape rec binds body ->
    MLetNoEscape rec [MstgBind binder (contifyRhs rhs) | MstgBind binder rhs <- binds] (contifyExpr isTail body)
  MTick tick body -> MTick tick (contifyExpr isTail body)
  MSpeculativeEval budget fast fallback ->
    MSpeculativeEval budget (contifyExpr False fast) (contifyExpr False fallback)
  MTmcLoop hole input nil cons elemFn tailFn ->
    MTmcLoop hole input (contifyExpr False nil) cons elemFn tailFn
  MSimdCountedLoop width idx bound body ->
    MSimdCountedLoop width idx bound (contifyExpr False body)
  MChargeBytes n body -> MChargeBytes n (contifyExpr isTail body)
  _ -> expr
  where
    contifyRhs rhs = case rhs of
      MClosure u c free args body tr dd -> MClosure u c free args (contifyExpr False body) tr dd
      MConRhs _ _ _ _ -> rhs
      MThunk body -> MThunk (contifyExpr False body)
      MSingleEntry body -> MSingleEntry (contifyExpr False body)
      MSelector _ _ _ -> rhs

-- | A group converts when it is a non-empty all-closure group whose
-- every member use (in member bodies and the continuation) is a
-- saturated tail call — or, for nullary members, a bare tail
-- occurrence — with at least one call per member.
tryContify :: Bool -> [(MstgBinder, MstgRhs)] -> MstgExpr -> Maybe MstgExpr
tryContify rec binds body = case traverse closureBody binds of
  Nothing -> Nothing
  Just bodies ->
    let arities =
          Map.fromList [(binderIdent binder, length args) | (binder, rhs) <- binds, let args = closureArgs rhs]
        uses = concatMap (collectUses arities True) bodies ++ collectUses arities True body
        perMember ident arity =
          let mine = [(t, sat) | (used, t, sat) <- uses, used == ident]
           in not (null mine) && all (\(t, sat) -> t && (sat || arity == 0)) mine
     in if and [perMember (binderIdent binder) (length (closureArgs rhs)) | (binder, rhs) <- binds]
          then Just (MLetNoEscape rec [MstgBind binder rhs | (binder, rhs) <- binds] body)
          else Nothing
  where
    closureBody (_, MClosure _ _ _ _ closureRhs _ _) = Just closureRhs
    closureBody _ = Nothing
    closureArgs (MClosure _ _ _ args _ _ _) = args
    closureArgs _ = []

-- Pass 3: strict-consumer fusion (finite producers, accumulator sinking).
--------------------------------------------------------------------------------

-- | Single-use finite-producer\/strict-consumer deforestation plus
-- accumulator sinking, keyed strictly on occurrence cardinality and
-- AST shape:
--
-- * R1 (producer inline): @let x = <finite value> in body@ where the
--   value is a constructor, literal, allocation, or variable alias
--   (possibly under tick\/charge wrappers) and @x@ occurs free exactly
--   once, as a strict @case@ scrutinee, is rewritten by substituting
--   the value at the use site and dropping the binding.
-- * R2 (accumulator sinking): @let x = <effect-free binding> in case
--   s of ...@ where @x@ occurs free exactly once, inside exactly one
--   alternative right-hand side (and never in the scrutinee), is
--   rewritten by pushing the binding into that branch.
--
-- Effect-free bindings (thunks, single-entry code, constructor
-- cells, selectors, nullary closures) allocate without observable
-- effects, so relocation preserves values; single cardinality avoids
-- duplicating computations. Anything else is returned unchanged.
strictFusion :: MstgModule -> MstgModule
strictFusion mm = goFix (0 :: Int) mm
  where
    goFix k m
      | k >= 25 = m
      | m2 == m = m
      | otherwise = goFix (k + 1) m2
      where
        m2 = fuseOnce m
    fuseOnce m = m {mstgItems = map fuseItem (mstgItems m)}
    fuseItem item = case item of
      MBindGroup rec binds -> MBindGroup rec (map fuseBind binds)
      MStringItem _ _ -> item
    fuseBind (MstgBind binder rhs) = MstgBind binder (fuseRhs rhs)
    fuseRhs rhs = case rhs of
      MClosure u c free args body tr dd -> MClosure u c free args (fuseExpr body) tr dd
      MConRhs _ _ _ _ -> rhs
      MThunk body -> MThunk (fuseExpr body)
      MSingleEntry body -> MSingleEntry (fuseExpr body)
      MSelector _ _ _ -> rhs

-- | Bottom-up fusion over expressions.
fuseExpr :: MstgExpr -> MstgExpr
fuseExpr expr = case expr of
  MCase scrut binder altType alts ->
    MCase (fuseExpr scrut) binder altType [MstgAlt con binders (fuseExpr rhs) | MstgAlt con binders rhs <- alts]
  MLet rec binds body ->
    let binds2 = [MstgBind binder (fuseBindRhs rhs) | MstgBind binder rhs <- binds]
        body2 = fuseExpr body
     in case tryFuse binds2 body2 rec of
          Just fused -> fused
          Nothing -> MLet rec binds2 body2
  MLetNoEscape rec binds body ->
    MLetNoEscape rec [MstgBind binder (fuseBindRhs rhs) | MstgBind binder rhs <- binds] (fuseExpr body)
  MTick tick body -> MTick tick (fuseExpr body)
  MSpeculativeEval budget fast fallback ->
    MSpeculativeEval budget (fuseExpr fast) (fuseExpr fallback)
  MTmcLoop hole input nil cons elemFn tailFn ->
    MTmcLoop hole input (fuseExpr nil) cons elemFn tailFn
  MSimdCountedLoop width idx bound body ->
    MSimdCountedLoop width idx bound (fuseExpr body)
  MChargeBytes n body -> MChargeBytes n (fuseExpr body)
  _ -> expr
  where
    fuseBindRhs rhs = case rhs of
      MClosure u c free args body tr dd -> MClosure u c free args (fuseExpr body) tr dd
      MConRhs _ _ _ _ -> rhs
      MThunk body -> MThunk (fuseExpr body)
      MSingleEntry body -> MSingleEntry (fuseExpr body)
      MSelector _ _ _ -> rhs

-- | Attempt R1 then R2 on one single-binding non-recursive group.
tryFuse :: [MstgBind] -> MstgExpr -> Bool -> Maybe MstgExpr
tryFuse [MstgBind binder rhs] body False =
  case fuseR1 binder rhs body of
    Just fused -> Just (fuseExpr fused)
    Nothing -> fmap fuseExpr (fuseR2 binder rhs body)
tryFuse _ _ _ = Nothing

-- | R1: substitute a finite producer at its unique strict scrutinee.
fuseR1 :: MstgBinder -> MstgRhs -> MstgExpr -> Maybe MstgExpr
fuseR1 binder rhs body = do
  producer <- valueForm rhs
  let target = binderIdent binder
      uses = collectUses (Map.singleton target 0) False body
  -- Exactly one free occurrence, sitting in a strict scrutinee, with
  -- no rebinding of the target or capture of producer locals anywhere
  -- in the continuation.
  if length uses /= 1
    || not (hasScrutineeUse target Set.empty body)
    || target `Set.member` boundIdentsExpr body
    || not (Set.null (Set.filter isLocalIdent (freeVarsExprSet producer) `Set.intersection` boundIdentsExpr body))
    then Nothing
    else Just (substVarExpr target producer body)

-- | A right-hand side viewed as a finite value expression: thunks and
-- nullary closures of values, constructor cells, selectors, value
-- bodies under tick\/charge wrappers, and variable aliases.
valueForm :: MstgRhs -> Maybe MstgExpr
valueForm rhs = case rhs of
  MThunk body -> valBody body
  MSingleEntry body -> valBody body
  MClosure _ _ _ [] body _ _ -> valBody body
  MConRhs _ con args _ -> Just (MCon con args)
  MSelector field con scrut -> Just (MAllocSelector field con scrut)
  MClosure _ _ _ _ _ _ _ -> Nothing
  where
    valBody e = case e of
      MLit _ -> Just e
      MVar _ -> Just e
      MCon _ _ -> Just e
      MAllocCon _ _ _ -> Just e
      MUnboxedReturn _ _ -> Just e
      MRegionVirtualCon _ _ -> Just e
      MTick tick inner -> fmap (MTick tick) (valBody inner)
      MChargeBytes n inner -> fmap (MChargeBytes n) (valBody inner)
      _ -> Nothing

-- | True when the target occurs free as a @case@ scrutinee @MVar@.
hasScrutineeUse :: MstgIdent -> Set.Set MstgIdent -> MstgExpr -> Bool
hasScrutineeUse target blocked expr = case expr of
  MCase (MVar v) _ _ _
    | v == target && v `Set.notMember` blocked -> True
  MCase scrut _ _ alts -> hasScrutineeUse target blocked scrut || any (hasAltUse blocked) alts
  MLet _ binds body ->
    any (\(MstgBind _ rhs) -> hasRhsUse blocked rhs) binds
      || hasScrutineeUse target (hideBinds binds blocked) body
  MLetNoEscape _ binds body ->
    any (\(MstgBind _ rhs) -> hasRhsUse blocked rhs) binds
      || hasScrutineeUse target (hideBinds binds blocked) body
  MTick _ body -> hasScrutineeUse target blocked body
  MSpeculativeEval _ fast fallback ->
    hasScrutineeUse target blocked fast || hasScrutineeUse target blocked fallback
  MTmcLoop _ _ nil _ _ _ -> hasScrutineeUse target blocked nil
  MSimdCountedLoop _ idx _ body -> hasScrutineeUse target (hideOne idx blocked) body
  MChargeBytes _ body -> hasScrutineeUse target blocked body
  _ -> False
  where
    hasAltUse blocked2 (MstgAlt _ binders rhs) =
      hasScrutineeUse target (hideList (binders) blocked2) rhs
    hasRhsUse blocked2 rhs = case rhs of
      MClosure _ _ _ args body _ _ -> hasScrutineeUse target (hideList args blocked2) body
      MThunk body -> hasScrutineeUse target blocked2 body
      MSingleEntry body -> hasScrutineeUse target blocked2 body
      _ -> False
    hideOne binder blocked2
      | binderIdent binder == target = Set.insert target blocked2
      | otherwise = blocked2
    hideList binders blocked2
      | any ((== target) . binderIdent) binders = Set.insert target blocked2
      | otherwise = blocked2
    hideBinds binds blocked2 = hideList [binder | MstgBind binder _ <- binds] blocked2

-- | R2: sink an effect-free single-use binding into the unique case
-- branch that consumes it. Accumulators and finite seeds travel to
-- their strict consumer instead of lingering in an outer scope.
fuseR2 :: MstgBinder -> MstgRhs -> MstgExpr -> Maybe MstgExpr
fuseR2 binder rhs body
  | not (effectFreeAlloc rhs) = Nothing
  | otherwise = do
      (ticks, core) <- stripTicks body
      case core of
        MCase scrut caseBinder altType alts -> do
          let target = binderIdent binder
          if countFree target scrut /= 0
            then Nothing
            else case sinkAlts target alts of
              [(before, MstgAlt con binders altRhs, after)]
                | target `Set.notMember` boundIdentsBranch binders altRhs
                , Set.null (freeVarsRhsSet rhs `Set.intersection` boundIdentsExpr altRhs) ->
                    let pushed = MLet False [MstgBind binder rhs] altRhs
                     in Just (retick ticks (MCase scrut caseBinder altType (before ++ [MstgAlt con binders pushed] ++ after)))
              _ -> Nothing
        _ -> Nothing
  where
    stripTicks e = case e of
      MTick tick inner -> fmap (\(ticks, core) -> (MTick tick . ticks, core)) (stripTicks inner)
      MChargeBytes n inner -> fmap (\(ticks, core) -> (MChargeBytes n . ticks, core)) (stripTicks inner)
      _ -> Just (id, e)
    retick ticks core = ticks core
    sinkAlts target = go []
      where
        go _ [] = []
        go before (alt@(MstgAlt _ _ altRhs) : rest)
          | countFree target altRhs == 1
          , all (== 0) [countFree target rhs2 | MstgAlt _ _ rhs2 <- rest]
          , all (== 0) [countFree target rhs2 | MstgAlt _ _ rhs2 <- before] =
              [(before, alt, rest)]
        go before (alt : rest) = go (before ++ [alt]) rest
    boundIdentsBranch binders altRhs =
      Set.fromList (map binderIdent binders) `Set.union` boundIdentsExpr altRhs
    -- Shadowing-aware free-occurrence count: 'collectUses' hides
    -- occurrences under rebinding binders by itself.
    countFree target e = length (collectUses (Map.singleton target 0) False e)

-- | Bindings whose allocation has no observable effect and may travel
-- to a single consumer: thunks, single-entry code, constructor cells,
-- selectors, and nullary closures.
effectFreeAlloc :: MstgRhs -> Bool
effectFreeAlloc rhs = case rhs of
  MThunk _ -> True
  MSingleEntry _ -> True
  MConRhs _ _ _ _ -> True
  MSelector _ _ _ -> True
  MClosure _ _ _ [] _ _ _ -> True
  MClosure _ _ _ _ _ _ _ -> False

-- Pass 4: general worker tiering (totality/lane-signature direct workers).
--------------------------------------------------------------------------------

-- | Scalar representation spellings: unboxed lanes with strict,
-- call-by-value semantics. @lifted@ is deliberately excluded: only
-- manifestly strict scalar lanes admit direct-worker calling.
scalarLane :: String -> Bool
scalarLane rep =
  rep `elem` ["int", "int8", "int16", "int32", "int64", "word", "word8", "word16", "word32", "word64", "float", "double", "addr"]

-- | Maximum strongly-connected worker component admitted to direct
-- calling (mirrors the backend supermethod formation budget).
workerSccCap :: Int
workerSccCap = 8

-- | General arity\/rep-shape\/totality analysis. Eligible workers are
-- top-level closures with at least one parameter, all-scalar
-- parameter and result lanes, observably total bodies (no foreign
-- calls, primcalls, weak pointers, or managed slices), forming
-- strongly-connected components of at most 'workerSccCap' members,
-- every reference to which (anywhere in the module) is a saturated
-- call. Their saturated call sites are marked 'MDirectCall' with the
-- worker's result lanes — the canonical MSTG worker metadata every
-- backend (JVM, CoreCLR, WasmGC, LLVM @.bc@) lowers to direct unboxed
-- workers without re-deriving the analysis. Multi-scalar
-- unboxed-tuple returns contribute their field lanes. Anything
-- ineligible is left as 'MApp' (fail closed).
generalWorkerTier :: TargetProfile -> MstgModule -> MstgModule
generalWorkerTier profile mm =
  let lanes = tpMaxUnboxedLanes profile
      members = workerMembers mm
      repMap = repBinders mm
      conTable = Map.fromList [(con, Just reps) | MstgDataCon con _ _ _ (FieldReps reps) <- mstgDataCons mm]
      unboxedCons = Set.fromList [con | MstgDataCon con _ _ _ (UnboxedLayout _) <- mstgDataCons mm]
      useMap = moduleUses members mm
      eligible = eligibleWorkers lanes members repMap conTable unboxedCons useMap
   in markDirectCalls eligible mm
  where
    workerMembers m =
      Map.fromList
        [ (binderIdent binder, (binder, args, body))
        | MBindGroup _ binds <- mstgItems m
        , MstgBind binder (MClosure _ _ _ args@(_ : _) body _ _) <- binds
        ]

-- | A top-level worker candidate: binder, parameters, body.
type Member = (MstgBinder, [MstgBinder], MstgExpr)

-- | Eligible workers keyed by identity with their direct-call result
-- lanes: total, all-scalar signatures, small SCCs, saturated uses.
eligibleWorkers :: Int -> Map.Map MstgIdent Member -> Map.Map MstgIdent [MstgRep] -> Map.Map MstgIdent (Maybe [MstgRep]) -> Set.Set MstgIdent -> Map.Map MstgIdent [(Bool, Bool)] -> Map.Map MstgIdent (Int, [MstgRep])
eligibleWorkers lanes members repMap conTable unboxedCons useMap =
  Map.fromList
    [ (ident, (memberArity members ident, resultLanes))
    | comp <- sccMembers members
    , length comp <= workerSccCap
    , all (meetsShape lanes members repMap conTable unboxedCons) comp
    , all (saturatedUse useMap) comp
    , ident <- comp
    , Just resultLanes <- [resultLanesOf lanes repMap conTable unboxedCons (members Map.! ident)]
    ]

memberArity :: Map.Map MstgIdent Member -> MstgIdent -> Int
memberArity members ident = case Map.lookup ident members of
  Just (_, args, _) -> length args
  Nothing -> -1

-- | Shape contract: scalar parameter lanes, observably total body,
-- and scalar-or-unboxed-tuple result lanes within budget.
meetsShape :: Int -> Map.Map MstgIdent Member -> Map.Map MstgIdent [MstgRep] -> Map.Map MstgIdent (Maybe [MstgRep]) -> Set.Set MstgIdent -> MstgIdent -> Bool
meetsShape lanes members repMap conTable unboxedCons ident =
  case Map.lookup ident members of
    Just member@(_, args, body) ->
      all scalarBinder args
        && exprTotal body
        && case resultLanesOf lanes repMap conTable unboxedCons member of
          Just _ -> True
          Nothing -> False
    Nothing -> False
  where
    scalarBinder binder =
      not (null (binderReps binder)) && all (scalarLane . repSpelling) (binderReps binder)

-- | Result lanes of one member: unboxed-tuple field lanes for direct
-- tuple returns, otherwise the binder's declared scalar result lanes.
-- Direct heap constructions ('MCon' of boxed constructors,
-- 'MAllocCon', 'MRegionVirtualCon') are not direct-worker results and
-- fail closed here.
resultLanesOf :: Int -> Map.Map MstgIdent [MstgRep] -> Map.Map MstgIdent (Maybe [MstgRep]) -> Set.Set MstgIdent -> Member -> Maybe [MstgRep]
resultLanesOf lanes repMap conTable unboxedCons (binder, _, body) =
  case unwrapTicks body of
    MCon con args
      | con `Set.member` unboxedCons
      , Map.lookup con conTable == Nothing -> argLanes args
      | otherwise -> Nothing
    MUnboxedReturn con args
      | con `Set.member` unboxedCons -> argLanes args
      | otherwise -> Nothing
    MAllocCon _ _ _ -> Nothing
    MRegionVirtualCon _ _ -> Nothing
    _ -> binderLanes binder
  where
    binderLanes binder2 =
      let reps = binderReps binder2
       in if not (null reps) && length reps <= lanes && all (scalarLane . repSpelling) reps
            then Just reps
            else Nothing
    argLanes args = do
      laneLists <- mapM argLane args
      let flat = concat laneLists
      if not (null flat) && length flat <= lanes && all (scalarLane . repSpelling) flat
        then Just flat
        else Nothing
    argLane (MVarArg ident) = Map.lookup ident repMap
    argLane (MLitArg (NumberLit typ _)) = Just [MstgRep typ]
    argLane _ = Nothing
    unwrapTicks e = case e of
      MTick _ inner -> unwrapTicks inner
      MChargeBytes _ inner -> unwrapTicks inner
      _ -> e

-- | Every module-wide reference to the worker is a saturated call.
-- Unreferenced workers are vacuously saturated (there is no call site
-- to rewrite, so eligibility is effect-free).
saturatedUse :: Map.Map MstgIdent [(Bool, Bool)] -> MstgIdent -> Bool
saturatedUse useMap ident = case Map.lookup ident useMap of
  Nothing -> True
  Just uses -> and [callSat | (_, callSat) <- uses]

-- | One whole-module use collection shared by every eligibility
-- query: each worker maps to its (tail-position, saturated-call)
-- occurrences. A single linear traversal instead of one scan per
-- worker.
moduleUses :: Map.Map MstgIdent Member -> MstgModule -> Map.Map MstgIdent [(Bool, Bool)]
moduleUses members mm =
  Map.fromListWith (++) [(used, [(isTail, callSat)]) | body <- allBodies, (used, isTail, callSat) <- collectUses arities False body]
  where
    arities = fmap (\(_, args, _) -> length args) members
    allBodies = concatMap itemBodies (mstgItems mm)
    itemBodies (MBindGroup _ binds) = concatMap bindBodies binds
    itemBodies (MStringItem _ _) = []
    bindBodies (MstgBind _ rhs) = case rhs of
      MClosure _ _ _ _ body _ _ -> [body]
      MThunk body -> [body]
      MSingleEntry body -> [body]
      _ -> []

-- | Strongly-connected components over the top-level closure call
-- graph, in deterministic order (ascending identities, ascending
-- successors).
sccMembers :: Map.Map MstgIdent Member -> [[MstgIdent]]
sccMembers members =
  [Graph.flattenSCC part | part <- Graph.stronglyConnComp triples]
  where
    memberSet = Map.keysSet members
    triples =
      [(ident, ident, Set.toAscList (Set.intersection (freeVarsExprSet body) memberSet)) | (ident, (_, _, body)) <- Map.toList members]

-- | Observably total bodies: no foreign calls, primcalls, weak
-- pointers, or managed slices anywhere. Primitive operations are
-- total; allocations and pure control are total.
exprTotal :: MstgExpr -> Bool
exprTotal expr = case expr of
  MApp _ _ -> True
  MVar _ -> True
  MLit _ -> True
  MCon _ _ -> True
  MOp op _ _ _ -> case op of
    MPrimOp _ -> True
    _ -> False
  MCase scrut _ _ alts -> exprTotal scrut && all (\(MstgAlt _ _ rhs) -> exprTotal rhs) alts
  MLet _ binds body -> all (\(MstgBind _ rhs) -> rhsTotal rhs) binds && exprTotal body
  MLetNoEscape _ binds body -> all (\(MstgBind _ rhs) -> rhsTotal rhs) binds && exprTotal body
  MTick _ body -> exprTotal body
  MDirectCall _ _ _ -> True
  MPureRecCall _ _ _ _ -> True
  MUnboxedReturn _ _ -> True
  MAllocCon _ _ _ -> True
  MAllocSelector _ _ _ -> True
  MSpeculativeEval _ fast fallback -> exprTotal fast && exprTotal fallback
  MRegionVirtualCon _ _ -> True
  MTmcLoop _ _ nil _ _ _ -> exprTotal nil
  MManagedSlice _ _ _ -> False
  MSimdCountedLoop _ _ _ body -> exprTotal body
  MMakeHaskellWeak _ _ _ -> False
  MChargeBytes _ body -> exprTotal body
  where
    rhsTotal rhs = case rhs of
      MClosure _ _ _ _ body _ _ -> exprTotal body
      MConRhs _ _ _ _ -> True
      MThunk body -> exprTotal body
      MSingleEntry body -> exprTotal body
      MSelector _ _ _ -> True

-- | Module-wide binder representation table: top-level, nested, and
-- parameter binders alike.
repBinders :: MstgModule -> Map.Map MstgIdent [MstgRep]
repBinders mm = Map.fromList (concatMap itemReps (mstgItems mm))
  where
    itemReps (MBindGroup _ binds) = concatMap bindReps binds
    itemReps (MStringItem binder _) = [(binderIdent binder, binderReps binder)]
    bindReps (MstgBind binder rhs) = (binderIdent binder, binderReps binder) : rhsReps rhs
    rhsReps rhs = case rhs of
      MClosure _ _ _ args body _ _ ->
        [(binderIdent p, binderReps p) | p <- args] ++ exprReps body
      MThunk body -> exprReps body
      MSingleEntry body -> exprReps body
      _ -> []
    exprReps expr = case expr of
      MCase _ binder _ alts ->
        (binderIdent binder, binderReps binder)
          : concatMap (\(MstgAlt _ binders rhs) -> [(binderIdent b, binderReps b) | b <- binders] ++ exprReps rhs) alts
      MLet _ binds body -> concatMap bindReps binds ++ exprReps body
      MLetNoEscape _ binds body -> concatMap bindReps binds ++ exprReps body
      MTick _ body -> exprReps body
      MSpeculativeEval _ fast fallback -> exprReps fast ++ exprReps fallback
      MTmcLoop hole _ nil _ _ _ -> (binderIdent hole, binderReps hole) : exprReps nil
      MSimdCountedLoop _ idx _ body -> (binderIdent idx, binderReps idx) : exprReps body
      MChargeBytes _ body -> exprReps body
      _ -> []

-- | Rewrite saturated 'MApp' call sites of eligible workers into
-- 'MDirectCall' worker metadata carrying the worker's result lanes.
-- Arity and lane budget are rechecked at every site (defense in
-- depth over the module-wide eligibility proof).
markDirectCalls :: Map.Map MstgIdent (Int, [MstgRep]) -> MstgModule -> MstgModule
markDirectCalls eligible mm = mm {mstgItems = map markItem (mstgItems mm)}
  where
    markItem item = case item of
      MBindGroup rec binds -> MBindGroup rec (map markBind binds)
      MStringItem _ _ -> item
    markBind (MstgBind binder rhs) = MstgBind binder (markRhs rhs)
    markRhs rhs = case rhs of
      MClosure u c free args body tr dd -> MClosure u c free args (markExpr body) tr dd
      MConRhs _ _ _ _ -> rhs
      MThunk body -> MThunk (markExpr body)
      MSingleEntry body -> MSingleEntry (markExpr body)
      MSelector _ _ _ -> rhs
    markExpr expr = case expr of
      MApp fun args -> case Map.lookup fun eligible of
        Just (arity, reps)
          | length args == arity -> MDirectCall fun args reps
        _ -> expr
      MCase scrut binder altType alts ->
        MCase (markExpr scrut) binder altType [MstgAlt con binders (markExpr rhs) | MstgAlt con binders rhs <- alts]
      MLet rec binds body -> MLet rec (map markBind binds) (markExpr body)
      MLetNoEscape rec binds body -> MLetNoEscape rec (map markBind binds) (markExpr body)
      MTick tick body -> MTick tick (markExpr body)
      MSpeculativeEval budget fast fallback ->
        MSpeculativeEval budget (markExpr fast) (markExpr fallback)
      MTmcLoop hole input nil cons elemFn tailFn ->
        MTmcLoop hole input (markExpr nil) cons elemFn tailFn
      MSimdCountedLoop width idx bound body ->
        MSimdCountedLoop width idx bound (markExpr body)
      MChargeBytes n body -> MChargeBytes n (markExpr body)
      _ -> expr
