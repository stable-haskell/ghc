-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | $O(N)$ structural + type/representation verifiers at every seam.
--
-- Every resumed input and every @IR -> IR@ pass boundary runs through
-- these checks, so malformed or fuzzed inputs fail closed with a
-- source-spanned diagnostic instead of panicking downstream codegen:
-- 'coreLint' (coercion source/target types, 'Case' coverage and arity),
-- 'stgLint' (closure capture completeness, representation arity),
-- 'ustgLint' ('unarise' post-condition: no multi-slot tuple binders),
-- and 'cmmLint' (block-target completeness, 'MachOp' widths).
module PhaseLinter
  ( LintError (..)
  , coreLint, stgLint, ustgLint, cmmLint
  , formatLint
  , stgFreeVars
  ) where

import Data.List (isPrefixOf, isSuffixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import PhaseIrs

data LintError = LintError
  { lePhase :: String, leWhere :: String, leMsg :: String }
  deriving (Eq, Show)

formatLint :: LintError -> String
formatLint e = lePhase e ++ ":" ++ leWhere e ++ ": " ++ leMsg e

-- ------------------------------------------------------------ Core

coreLint :: CoreModule -> [LintError]
coreLint m =
  concatMap (lintTyCon "core") (cmodTyCons m)
  ++ concatMap (lintCoreBind (cmodTyCons m) topScope) (cmodBinds m)
  ++ dupUniqueCore m
  where
    -- Module scope: declared externals plus every top-level binder,
    -- so a sibling reference resolves and only a truly unbound
    -- 'CVar' is dangling.
    topScope = Set.fromList
      (map cidName (cmodExtIds m) ++ concatMap bindNamesOf (cmodBinds m))
    bindNamesOf (CNonRec b _) = [cidName b]
    bindNamesOf (CRec pairs) = map (cidName . fst) pairs

lintTyCon :: String -> TyCon -> [LintError]
lintTyCon phase tc =
  [ LintError phase ("tycon " ++ tcName tc) "negative datacon tag"
  | dc <- tcCons tc, dcTag dc < 0 ]
  ++ [ LintError phase ("tycon " ++ tcName tc) "duplicate datacon tag"
     | let tags = map dcTag (tcCons tc)
     , length tags /= Set.size (Set.fromList tags) ]
  ++ concatMap (lintDataCon phase) (tcCons tc)

lintDataCon :: String -> DataCon -> [LintError]
lintDataCon phase dc =
  [ LintError phase ("datacon " ++ dcName dc)
      "arg types/reps length mismatch"
  | length (dcArgTys dc) /= length (dcArgReps dc) ]

dupUniqueCore :: CoreModule -> [LintError]
dupUniqueCore m =
  [ LintError "core" ("binder " ++ n) "duplicate unique in scope"
  | (n, k) <- Map.toList counts, k > 1 ]
  where
    counts :: Map.Map String Int
    counts = Map.fromListWith (+)
      [(cidName b ++ "#" ++ uniqNs (cidUnique b) ++ ":" ++ show (uniqId (cidUnique b)), 1)
      | b <- allCoreBinders (cmodBinds m)]
    allCoreBinders :: [CoreBind] -> [CoreId]
    allCoreBinders [] = []
    allCoreBinders (CNonRec b _ : rest) = b : allCoreBinders rest
    allCoreBinders (CRec pairs : rest) =
      map fst pairs ++ allCoreBinders rest

lintCoreBind :: [TyCon] -> Set.Set String -> CoreBind -> [LintError]
lintCoreBind tcs scope (CNonRec b e) =
  lintCoreIdArity b e
  ++ lintCoreExpr tcs (Set.insert (cidName b) scope) e
lintCoreBind tcs scope (CRec pairs) =
  concatMap (\(b, e) -> lintCoreIdArity b e
    ++ lintCoreExpr tcs scope2 e) pairs
  where
    scope2 = Set.union scope (Set.fromList (map (cidName . fst) pairs))

lintCoreIdArity :: CoreId -> CoreExpr -> [LintError]
lintCoreIdArity b e =
  [ LintError "core" ("binder " ++ cidName b)
      ("arity " ++ show (iiArity (cidInfo b))
        ++ " exceeds manifest lambdas " ++ show (coreManifestLams e))
  | iiArity (cidInfo b) > coreManifestLams e ]

lintCoreExpr :: [TyCon] -> Set.Set String -> CoreExpr -> [LintError]
lintCoreExpr _ scope (CVar v)
  | cidName v `Set.member` scope = []
  | otherwise =
      [ LintError "core" ("binder " ++ cidName v) "dangling binder" ]
lintCoreExpr _ _ (CLit _) = []
lintCoreExpr tcs scope (CApp f a) =
  lintCoreExpr tcs scope f ++ lintCoreExpr tcs scope a
lintCoreExpr tcs scope (CLam b e) =
  lintCoreExpr tcs (Set.insert (cidName b) scope) e
lintCoreExpr tcs scope (CLet b e) =
  lintCoreBind tcs scope b
  ++ lintCoreExpr tcs (bindersOf scope b) e
  where
    bindersOf :: Set.Set String -> CoreBind -> Set.Set String
    bindersOf s (CNonRec x _) = Set.insert (cidName x) s
    bindersOf s (CRec pairs) =
      Set.union s (Set.fromList (map (cidName . fst) pairs))
lintCoreExpr tcs scope (CCase s b t alts) =
  lintCoreExpr tcs scope s
  ++ [ LintError "core" ("case binder " ++ cidName b)
        "case result type differs from alternative result"
     | alt <- alts, Just rt <- [coreExprType (altBody alt)]
     , not (coreTypeEq rt t) ]
  ++ exhaustErr
  ++ concatMap (lintCoreAlt tcs (Set.insert (cidName b) scope)) alts
  where
    exhaustErr = case coreExprType s of
      Just (TyConApp tc _)
        | Just known <- lookupTyCon tcs (tcName tc)
        , not (hasDefault alts)
        , covered alts /= Set.fromList (map dcName (tcCons known)) ->
            [LintError "core" ("case on " ++ tcName tc)
              "non-exhaustive case alternatives"]
      _ -> []
    lookupTyCon :: [TyCon] -> String -> Maybe TyCon
    lookupTyCon [] _ = Nothing
    lookupTyCon (x : xs) n
      | tcName x == n = Just x
      | otherwise = lookupTyCon xs n
    hasDefault :: [CoreAlt] -> Bool
    hasDefault = any (\(CoreAlt c _ _) -> c == DefaultAltCon)
    covered :: [CoreAlt] -> Set.Set String
    covered [] = Set.empty
    covered (CoreAlt (DataAltCon dc) _ _ : rest) =
      Set.insert (dcName dc) (covered rest)
    covered (_ : rest) = covered rest
    altBody :: CoreAlt -> CoreExpr
    altBody (CoreAlt _ _ e) = e
lintCoreExpr tcs scope (CCast e c) =
  lintCoreExpr tcs scope e
  ++ [ LintError "core" "cast" "UnsafeCo evidence is not checkable"
     | hasUnsafe c ]
  ++ case coreExprType e of
       Nothing -> [LintError "core" "cast" "untypable scrutinee"]
       Just t
         | coreTypeEq t (coSource c) -> []
         | otherwise -> [LintError "core" "cast"
             "coercion source does not match scrutinee type"]
lintCoreExpr tcs scope (CTick _ e) = lintCoreExpr tcs scope e
lintCoreExpr _ _ (CType _) = []

hasUnsafe :: Coercion -> Bool
hasUnsafe (UnsafeCo _ _) = True
hasUnsafe (SymCo c) = hasUnsafe c
hasUnsafe (TransCo a b) = hasUnsafe a || hasUnsafe b
hasUnsafe (NewtypeCo _ _ c) = hasUnsafe c
hasUnsafe (InstCo _ cs) = any hasUnsafe cs
hasUnsafe (ReflCo _) = False

coreTypeEq :: CoreType -> CoreType -> Bool
coreTypeEq = (==)

lintCoreAlt :: [TyCon] -> Set.Set String -> CoreAlt -> [LintError]
lintCoreAlt tcs scope (CoreAlt c bs e) =
  conArityErr ++ lintCoreExpr tcs scope2 e
  where
    scope2 = Set.union scope (Set.fromList (map cidName bs))
    conArityErr = case c of
      DataAltCon dc
        | length bs /= length (dcArgTys dc) ->
            [LintError "core" ("alt " ++ dcName dc)
              "binder count differs from datacon arity"]
        | otherwise -> []
      LitAltCon _ -> []
      DefaultAltCon -> []

-- ------------------------------------------------------------ STG

stgLint :: StgModule -> [LintError]
stgLint m =
  concatMap (lintTyCon "stg") (smodTyCons m)
  ++ concatMap (lintStgBind topScope) (smodBinds m)
  where
    -- Module scope for constructor-RHS resolvability: a @StgCon@
    -- carries no capture list, so its variable arguments must
    -- resolve to a top-level or enclosing let binder.
    topScope = Set.fromList (concatMap bindNamesOf (smodBinds m))
    bindNamesOf (StgNonRec b _) = [sidName b]
    bindNamesOf (StgRec pairs) = map (sidName . fst) pairs

lintStgBind :: Set.Set String -> StgBind -> [LintError]
lintStgBind scope (StgNonRec b r) = lintStgRhs scope (sidName b) b r
lintStgBind scope (StgRec pairs) =
  let scope2 = Set.union scope (Set.fromList (map (sidName . fst) pairs))
   in concatMap (\(b, r) -> lintStgRhs scope2 (sidName b) b r) pairs

lintStgRhs :: Set.Set String -> String -> StgId -> StgRhs -> [LintError]
lintStgRhs scope ctx _ (StgCon dc args) =
  [ LintError "stg" ctx "con arg count differs from datacon arity"
  | length args /= length (dcArgTys dc) ]
  ++ [ LintError "stg" ctx "con rep list differs from datacon reps"
     | map argRep args /= dcArgReps dc ]
  ++ [ LintError "stg" ctx ("dangling binder " ++ sidName v ++ " in con arg")
     | StgVarArg v <- args, sidName v `Set.notMember` scope ]
lintStgRhs scope ctx _ (StgThunk ci e) =
  captureErr ctx ci (stgFreeVars e)
  ++ repArityErr ctx (ciReps ci) e
  ++ lintStgExpr scope e
lintStgRhs scope ctx self (StgFun ci args e) =
  -- B3: one prebuilt set for the shadowed names instead of a
  -- per-variable 'notElem' scan (identical result; see Note
  -- [B3 Mstg Driver Perf] in 'MstgAst').
  let shadowed = Set.fromList (sidName self : map sidName args)
   in captureErr ctx ci
        (filter (`Set.notMember` shadowed) (stgFreeVars e))
        ++ lintStgExpr scope e

captureErr :: String -> ClosureInfo -> [String] -> [LintError]
captureErr ctx ci fvs =
  -- B3: one prebuilt set for the capture rows instead of a
  -- per-variable 'notElem' scan (identical result, multiplicity
  -- preserved; see Note [B3 Mstg Driver Perf] in 'MstgAst').
  let captured = Set.fromList (map sidName (ciCaptures ci))
   in [ LintError "stg" ctx ("uncaptured free var " ++ v)
      | v <- fvs, v `Set.notMember` captured
      ]

repArityErr :: String -> [PrimRep] -> StgExpr -> [LintError]
repArityErr ctx reps _ =
  [ LintError "stg" ctx "empty rep list on thunk closure"
  | null reps ]

argRep :: StgArg -> PrimRep
argRep (StgVarArg v) = case sidReps v of
  (r : _) -> r
  [] -> LiftedRep
argRep (StgLitArg l) = litRep l

litRep :: Literal -> PrimRep
litRep (MachInt _ r) = r
litRep (MachWord _ r) = r
litRep (MachDouble _) = DoubleRep
litRep (MachFloat _) = FloatRep
litRep (MachChar _) = IntRep
litRep (MachStr _) = AddrRep
litRep NullAddr = AddrRep

-- B3: single-pass free-variable collection in @O(N log N)@ (see
-- Note [B3 Mstg Driver Perf] in 'MstgAst'). The worker threads the
-- lexically bound name set downward and drops bound leaves by
-- membership, accumulating through a difference-list tail so no level
-- recopies its children's lists. Name-based filtering makes this
-- exactly the old per-level @filter@ formulation: a name the outer
-- level used to filter is now excluded at the leaf instead, capture
-- rows are filtered against the ambient bound set exactly as the old
-- outer @filter@ did, and every occurrence is still emitted once in
-- traversal order (multiplicity preserved for 'captureErr').
stgFreeVars :: StgExpr -> [String]
stgFreeVars e = goExpr Set.empty e []
  where
    goExpr :: Set.Set String -> StgExpr -> [String] -> [String]
    goExpr bound expr acc = case expr of
      SVar v -> keepBound bound (sidName v) acc
      SLit _ -> acc
      SApp f args -> keepBound bound (sidName f) (goArgs bound args acc)
      SCon _ args -> goArgs bound args acc
      SOp _ args -> goArgs bound args acc
      SLet (StgNonRec b r) body ->
        let bound1 = Set.insert (sidName b) bound
         in goRhs bound1 r (goExpr bound1 body acc)
      SLet (StgRec pairs) body ->
        let bound1 = Set.union bound (Set.fromList (map (sidName . fst) pairs))
         in foldr (goRhs bound1 . snd) (goExpr bound1 body acc) pairs
      SCase s b alts ->
        let bound1 = Set.insert (sidName b) bound
         in goExpr bound1 s (foldr (goAlt bound1) acc alts)
      STick _ body -> goExpr bound body acc
    goArgs :: Set.Set String -> [StgArg] -> [String] -> [String]
    goArgs bound args acc = foldr (goArg bound) acc args
    goArg :: Set.Set String -> StgArg -> [String] -> [String]
    goArg bound arg acc = case arg of
      StgVarArg v -> keepBound bound (sidName v) acc
      StgLitArg _ -> acc
    goRhs :: Set.Set String -> StgRhs -> [String] -> [String]
    goRhs bound rhs acc = case rhs of
      StgCon _ args -> goArgs bound args acc
      StgThunk ci body ->
        goExpr bound body (keepBounds bound (map sidName (ciCaptures ci)) acc)
      StgFun ci args body ->
        let bound1 = Set.union bound (Set.fromList (map sidName args))
         in goExpr bound1 body (keepBounds bound (map sidName (ciCaptures ci)) acc)
    goAlt :: Set.Set String -> StgAlt -> [String] -> [String]
    goAlt bound (StgAlt _ bs body) acc =
      goExpr (Set.union bound (Set.fromList (map sidName bs))) body acc
    keepBound :: Set.Set String -> String -> [String] -> [String]
    keepBound bound name acc
      | name `Set.member` bound = acc
      | otherwise = name : acc
    keepBounds :: Set.Set String -> [String] -> [String] -> [String]
    keepBounds bound names acc =
      foldr (keepBound bound) acc names

-- | Structural traversal of nested expressions (capture discipline
-- is checked at each 'StgRhs' by 'lintStgRhs').
lintStgExpr :: Set.Set String -> StgExpr -> [LintError]
lintStgExpr _ (SVar _) = []
lintStgExpr _ (SLit _) = []
lintStgExpr _ (SApp _ _) = []
lintStgExpr _ (SCon _ _) = []
lintStgExpr _ (SOp _ _) = []
lintStgExpr scope (SLet b e) =
  lintStgBind scope b ++ lintStgExpr (Set.union scope (bindNamesOf b)) e
  where
    bindNamesOf (StgNonRec x _) = Set.singleton (sidName x)
    bindNamesOf (StgRec pairs) =
      Set.fromList (map (sidName . fst) pairs)
lintStgExpr scope (SCase s _ alts) =
  lintStgExpr scope s ++ concatMap goAlt alts
  where
    goAlt (StgAlt _ bs e) =
      lintStgExpr (Set.union scope (Set.fromList (map sidName bs))) e
lintStgExpr scope (STick _ e) = lintStgExpr scope e

-- ------------------------------------------------------------ USTG

-- | The 'unarise' post-condition: no binder, argument, or constructor
-- field may carry a 'TupleRep' of any arity (including the empty and
-- single-slot forms, matching @unarise@'s @isSingleRep@ refusal), and
-- no tuple tycon may appear in any binder type.
--
-- Unlike 'Core' (a closed module with explicit 'cmodExtIds') and
-- 'Stg' (closure captures are declarations of every free variable),
-- 'UstgModule' is an open IR with no externals field: a body may
-- apply a cross-module global or the @void\\#@ placeholder that is
-- declared nowhere in-module (real boot-archive modules lifted
-- through JSTG do). A closed-scope dangling check here would
-- therefore refuse well-formed modules, so USTG lint enforces the
-- representation post-condition only; dangling binders are refused
-- at the closed 'Core' seam before lowering.
ustgLint :: UstgModule -> [LintError]
ustgLint m =
  concatMap (lintTyCon "ustg") (umodTyCons m)
  ++ concatMap lintUstgBind (umodBinds m)

lintUstgBind :: UstgBind -> [LintError]
lintUstgBind (UstgNonRec b r) = lintUstgId b ++ lintUstgRhs b r
lintUstgBind (UstgRec pairs) =
  concatMap (\(b, r) -> lintUstgId b ++ lintUstgRhs b r) pairs

lintUstgId :: UstgId -> [LintError]
lintUstgId b =
  [ LintError "ustg" ("binder " ++ uidName b)
      "tuple rep on unarised binder"
  | isTupleRep (uidRep b) ]
  ++ [ LintError "ustg" ("binder " ++ uidName b)
         "tuple tycon in unarised binder type"
     | hasTupleTyCon (uidType b) ]

lintUstgRhs :: UstgId -> UstgRhs -> [LintError]
lintUstgRhs _ (UstgCon dc args) =
  [ LintError "ustg" ("con " ++ dcName dc)
      "tuple datacon survives unarise"
  | isTupleTyConName (dcTyCon dc) ]
  ++ [ LintError "ustg" ("con " ++ dcName dc)
         "tuple rep in con arg"
     | any isTupleRep (map argRepOf args) ]
  ++ concatMap lintUstgArg args
  where
    argRepOf (UstgVarArg v) = uidRep v
    argRepOf (UstgLitArg _) = LiftedRep
lintUstgRhs _ (UstgThunk uc e) =
  concatMap lintUstgId (ucCaptures uc) ++ lintUstgExpr e
lintUstgRhs _ (UstgFun uc args e) =
  concatMap lintUstgId (ucCaptures uc ++ args) ++ lintUstgExpr e

lintUstgArg :: UstgArg -> [LintError]
lintUstgArg (UstgVarArg v) = lintUstgId v
lintUstgArg (UstgLitArg _) = []

lintUstgExpr :: UstgExpr -> [LintError]
lintUstgExpr (UVar v) = lintUstgId v
lintUstgExpr (ULit _) = []
lintUstgExpr (UApp f args) =
  lintUstgId f ++ concatMap lintUstgArg args
lintUstgExpr (UCon dc args) =
  [ LintError "ustg" ("con " ++ dcName dc)
      "tuple datacon survives unarise"
  | isTupleTyConName (dcTyCon dc) ]
  ++ concatMap lintUstgArg args
lintUstgExpr (UOp _ args) = concatMap lintUstgArg args
lintUstgExpr (ULet (UstgNonRec b r) e) =
  lintUstgId b ++ lintUstgRhs b r ++ lintUstgExpr e
lintUstgExpr (ULet (UstgRec pairs) e) =
  concatMap (\(b, r) -> lintUstgId b ++ lintUstgRhs b r) pairs
  ++ lintUstgExpr e
lintUstgExpr (UCase s b alts) =
  lintUstgExpr s ++ lintUstgId b ++ concatMap lintUstgAlt alts
lintUstgExpr (UTick _ e) = lintUstgExpr e

lintUstgAlt :: UstgAlt -> [LintError]
lintUstgAlt (UstgAlt _ bs e) =
  concatMap lintUstgId bs ++ lintUstgExpr e

isTupleRep :: PrimRep -> Bool
isTupleRep (TupleRep _) = True
isTupleRep _ = False

hasTupleTyCon :: CoreType -> Bool
hasTupleTyCon (TyConApp tc args) =
  isTupleTyConName (tcName tc) || any hasTupleTyCon args
hasTupleTyCon (FunTy a b) = hasTupleTyCon a || hasTupleTyCon b
hasTupleTyCon (ForAllTy _ t) = hasTupleTyCon t
hasTupleTyCon _ = False

isTupleTyConName :: String -> Bool
isTupleTyConName nm = nm `elem`
    ["Tuple", "(# #)", "(#,)", "(#,#)", "(#,,#)", "Unit#", "Solo#"]
  -- Any arity, by shape: unboxed tuple names are @(#...#)@ and boxed
  -- tuple names are @(,,...,)@ (commas only between the brackets), so
  -- arities past the enumerated spellings (e.g. @(#,,,#)@, @(,,)@)
  -- cannot slip a surviving tuple past the seam on a corrupt datacon.
  || isUnboxedTupleName nm || isBoxedTupleName nm
  where
    isUnboxedTupleName s =
      length s >= 4 && "(#" `isPrefixOf` s && "#)" `isSuffixOf` s
    isBoxedTupleName s =
      length s >= 3 && "(," `isPrefixOf` s && ",)" `isSuffixOf` s
        && all (== ',') (drop 2 (take (length s - 2) s))

-- ------------------------------------------------------------ Cmm

cmmLint :: CmmModule -> [LintError]
cmmLint m = concatMap lintCmmProc (cmmodProcs m)

lintCmmProc :: CmmProc -> [LintError]
lintCmmProc p =
  entryErr ++ dupErr ++ targetErrs ++ concatMap lintCmmBlock (cpBlocks p)
  where
    ids = map cbId (cpBlocks p)
    idSet = Set.fromList ids
    entryErr =
      [ LintError "cmm" ("proc " ++ cpName p) "entry block missing"
      | cpEntry p `Set.notMember` idSet ]
    dupErr =
      [ LintError "cmm" ("proc " ++ cpName p) "duplicate block id"
      | length ids /= Set.size idSet ]
    targetErrs = concatMap (lintExitTargets (cpName p) idSet) (cpBlocks p)

lintExitTargets :: String -> Set.Set BlockId -> CmmBlock -> [LintError]
lintExitTargets proc ids b = case cbExit b of
  CJump t -> checkTarget t
  CCondJump _ t e -> checkTarget t ++ checkTarget e
  CReturn _ -> []
  CUnreachable -> []
  where
    checkTarget :: BlockId -> [LintError]
    checkTarget t =
      [ LintError "cmm" ("proc " ++ proc) "jump to unknown block"
      | t `Set.notMember` ids ]

lintCmmBlock :: CmmBlock -> [LintError]
lintCmmBlock b =
  concatMap (lintCmmStmt (show (cbId b))) (cbStmts b)
  ++ lintCmmExit (show (cbId b)) (cbExit b)

lintCmmStmt :: String -> CmmStmt -> [LintError]
lintCmmStmt ctx (CAssign r e) =
  [ LintError "cmm" ctx "assign width mismatch"
  | regWidth r /= exprWidth e, exprWidth e /= Nothing ]
  where
    regWidth :: CmmReg -> Maybe MachWidth
    regWidth (CmmReg _ w) = Just w
lintCmmStmt ctx (CStore w a e) =
  [ LintError "cmm" ctx "store address width mismatch"
  | exprWidth a /= Just W64, exprWidth a /= Nothing ]
  ++ [ LintError "cmm" ctx "store value width mismatch"
     | exprWidth e /= Just w, exprWidth e /= Nothing ]

lintCmmExit :: String -> CmmExit -> [LintError]
lintCmmExit ctx (CCondJump c _ _) =
  [ LintError "cmm" ctx "cond-jump on non-word condition"
  | exprWidth c /= Just W64, exprWidth c /= Nothing ]
lintCmmExit _ _ = []

-- | Width of an expression when it is syntactically manifest.
exprWidth :: CmmExpr -> Maybe MachWidth
exprWidth (CReg (CmmReg _ w)) = Just w
exprWidth (CLitI _ w) = Just w
exprWidth (CLitF _ w) = Just w
exprWidth (CMachOp op _) = Just (opWidth op)
exprWidth CSp = Just W64
exprWidth CHp = Just W64
exprWidth (CLoad w _) = Just w

opWidth :: MachOp -> MachWidth
opWidth (MoAdd w) = w
opWidth (MoSub w) = w
opWidth (MoMul w) = w
opWidth (MoAnd w) = w
opWidth (MoOr w) = w
opWidth (MoXor w) = w
opWidth (MoShl w) = w
opWidth (MoShrU w) = w
opWidth (MoShrS w) = w
opWidth (MoEq w) = w
opWidth (MoNe w) = w
opWidth (MoLtU w) = w
opWidth (MoLtS w) = w
opWidth (MoLeU w) = w
opWidth (MoLeS w) = w
opWidth (MoNeg w) = w
opWidth (MoNot w) = w
