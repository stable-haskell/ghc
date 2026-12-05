-- SPDX-License-Identifier: Apache-2.0
-- | Hard automated LLVM IR-quality gate ('auditModuleQuality').
--
-- Inspects an 'LlvmModule' (and, via the external proof in
-- 'LlvmProtoCheck', its disassembled text) for the three upstream
-- @GHC.CmmToLlvm@ pathologies:
--
-- 1. __Prototype agreement__: every direct 'ICall' (@ValGlobal@
--    callee) must use @callTy == TyFun (funRet target) (funParams
--    target) (funVarArgs target)@ with a matching 'CallConv', and no
--    symbol may appear more than once in @modFuncs@.
-- 2. __Zero pointer\/integer laundering__: 'CPtrToInt', 'CIntToPtr',
--    'ConstPtrToInt', 'ConstIntToPtr' and redundant @TyPtr -> TyPtr@
--    'CBitCast's must number zero. Explicit exemptions exist only
--    for named user FFI\/raw-address primops (e.g. @addr2Int#@\/
--    @int2Addr#@ lowering helpers): 'auditModuleQualityWith'.
-- 3. __Pointer-arithmetic provenance__: @inttoptr (add (...))@
--    patterns that must be @getelementptr@ are refused.
--
-- 'auditModuleQuality' is the no-exemptions gate used by
-- 'canonicalizeModule'\/'eliminateCastSoup' output.
module LlvmIrQualityAudit
  ( QualityIssue (..)
  , AuditExemptions (..)
  , noExemptions
  , exemptNames
  , auditModuleQuality
  , auditModuleQualityWith
  , prototypeAgreement
  , spuriousCastCount
  , ModuleQualityMetrics (..)
  , moduleQualityMetrics
  ) where

import LlvmBitcodeAst
import LlvmCastEliminator (constTypeOf, instResultTypeOf, producesResult)

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set

-- ---------------------------------------------------------------------------
-- * Issues and exemptions
-- ---------------------------------------------------------------------------

-- | One quality-gate violation.
data QualityIssue
  = DuplicateSymbol !String
    -- ^ symbol appears more than once in @modFuncs@
  | CallPrototypeMismatch !String !String
    -- ^ caller function, detail (@callee: expected ... got ...@)
  | SpuriousCast !String !String
    -- ^ function (or "@global:name") holding it, detail
  | PtrProvenanceBreak !String !String
    -- ^ function holding it, detail (@inttoptr (add ...)@)
  deriving (Eq, Show)

-- | Exemption set: function names whose bodies may legitimately
-- launder pointers (named user FFI\/raw-address primops such as
-- @addr2Int#@\/@int2Addr#@ lowering helpers). Nothing else is
-- exempt: duplicate symbols, prototype mismatches and provenance
-- breaks are always reported.
newtype AuditExemptions = AuditExemptions { exemptSet :: Set String }
  deriving (Eq, Show)

-- | No exemptions: the hard gate.
noExemptions :: AuditExemptions
noExemptions = AuditExemptions Set.empty

-- | Exempt exactly the named functions.
exemptNames :: [String] -> AuditExemptions
exemptNames = AuditExemptions . Set.fromList

-- ---------------------------------------------------------------------------
-- * Queries
-- ---------------------------------------------------------------------------

-- | @(agreeing, total)@ direct-call sites: how many 'ICall's with a
-- 'ValGlobal' callee match their target's prototype and convention.
--
-- Note [B3 single pass]: the fold counts agreeing and total sites in
-- one traversal instead of filtering the site list twice.
prototypeAgreement :: LlvmModule -> (Int, Int)
prototypeAgreement m = foldl' count (0, 0) sites
  where
    fns = Map.fromList [(funName f, f) | f <- modFuncs m]
    sites =
      [ (cc, ty, name)
      | f <- modFuncs m, Just blocks <- [funBody f]
      , blk <- blocks
      , ICall _ cc ty (ValGlobal name) _ _ <- blockInsts blk
      ]
    count (agree, total) (cc, ty, name)
      | checkCall cc ty name = (agree + 1, total + 1)
      | otherwise = (agree, total + 1)
    checkCall cc ty name = case Map.lookup name fns of
      Just target -> cc == funCallConv target
        && ty == TyFun (funRetType target)
                       (map fst (funParams target))
                       False
      Nothing -> True

-- | Count of spurious pointer\/integer laundering casts, honouring
-- exemptions (function bodies named in the set are skipped).
spuriousCastCount :: AuditExemptions -> LlvmModule -> Int
spuriousCastCount ex m =
  sum [countFunc f | f <- modFuncs m, not (isExemptFunc f)] +
  sum [countConstInit g | g <- modGlobals m]
  where
    isExemptFunc f = Set.member (funName f) (exemptSet ex)
    fnNames = Map.fromList [(funName g, ()) | g <- modFuncs m]
    countFunc f = case funBody f of
      Just blocks ->
        let (atys, itys) = funcTypeEnv fnNames f
        in sum [countInst atys itys i
               | blk <- blocks, i <- blockInsts blk]
      Nothing -> 0
    countConstInit g = case globInit g of
      Just c -> countConst c
      Nothing -> 0

-- ---------------------------------------------------------------------------
-- * Quality metrics
-- ---------------------------------------------------------------------------

-- | Deterministic size and quality counts for one module, backing the
-- B3 check's threshold legs (zero spurious casts, full prototype
-- agreement). Pure and total.
data ModuleQualityMetrics = ModuleQualityMetrics
  { mqmFuncs :: !Int
    -- ^ functions (definitions and declarations)
  , mqmDefined :: !Int
    -- ^ functions with bodies
  , mqmBlocks :: !Int
    -- ^ basic blocks across all bodies
  , mqmInsts :: !Int
    -- ^ instructions across all bodies
  , mqmSpuriousCasts :: !Int
    -- ^ 'spuriousCastCount' under the same exemptions
  , mqmProtoAgree :: !Int
    -- ^ agreeing direct-call sites
  , mqmProtoTotal :: !Int
    -- ^ all direct-call sites
  } deriving (Eq, Show)

-- | Measure a module. Shares the gate's own queries, so a metric and
-- the corresponding gate verdict can never disagree.
moduleQualityMetrics :: AuditExemptions -> LlvmModule
                     -> ModuleQualityMetrics
moduleQualityMetrics ex m = ModuleQualityMetrics
  { mqmFuncs = length (modFuncs m)
  , mqmDefined = length [f | f <- modFuncs m, funBody f /= Nothing]
  , mqmBlocks = sum [length blocks | f <- modFuncs m, Just blocks <- [funBody f]]
  , mqmInsts = sum [ length (blockInsts blk)
                   | f <- modFuncs m, Just blocks <- [funBody f]
                   , blk <- blocks ]
  , mqmSpuriousCasts = spuriousCastCount ex m
  , mqmProtoAgree = agree
  , mqmProtoTotal = total
  }
  where
    (agree, total) = prototypeAgreement m

-- ---------------------------------------------------------------------------
-- * Internal counters
-- ---------------------------------------------------------------------------

-- | Best-known value types inside one function: argument types plus
-- result types of earlier instructions (best-effort, mirroring the
-- writer's assignment, so redundant casts on temporaries are caught).
funcTypeEnv :: Map String () -> LlvmFunc
            -> (Map Int LlvmType, Map Int LlvmType)
funcTypeEnv funcNames f = (args, insts)
  where
    args = Map.fromList (zip [0 ..] (map fst (funParams f)))
    insts = case funBody f of
      Just blocks -> go Map.empty 0 (concatMap blockInsts blocks)
      Nothing -> Map.empty
    -- Note [B3 single pass]: the old code rebuilt the result map on
    -- the way out of the recursion (inserting into both the threaded
    -- environment and a fresh result). Threading one map is the same
    -- left-to-right accumulation in a single pass.
    go :: Map Int LlvmType -> Int -> [LlvmInst] -> Map Int LlvmType
    go env _ [] = env
    go env k (i : is) =
      let r (ValArg n) = Map.lookup n args
          r (ValTmp j) = Map.lookup j env
          r (ValConst c) = constTypeOf c
          r (ValConstTy t _) = Just t
          r (ValGlobal g)
            | Map.member g funcNames = Just TyPtr
            | otherwise = Nothing
      in case instResultTypeOf r i of
        Just t -> go (Map.insert k t env) (k + 1) is
        -- Unknown resolutions stay unknown: never a dummy type, so
        -- the gate cannot misfire on them.
        Nothing -> go env (k + 1) is

-- | Count spurious casts in one instruction.
countInst :: Map Int LlvmType -> Map Int LlvmType -> LlvmInst -> Int
countInst atys itys i = case i of
  ICast CPtrToInt _ _ -> 1
  ICast CIntToPtr _ _ -> 1
  ICast CBitCast v TyPtr
    | isPtrOperand v -> 1
  ICast CBitCast v (TyPtrAddr _)
    | isPtrOperand v -> 1
  ICall _ _ _ c args _ ->
    countVal c + sum (map countVal args)
  IBinop _ _ _ a b -> countVal a + countVal b
  IFNeg _ a -> countVal a
  ICast _ a _ -> countVal a
  ICmp _ _ a b -> countVal a + countVal b
  FCmp _ _ a b -> countVal a + countVal b
  ISelect _ c t e -> countVal c + countVal t + countVal e
  IAlloca _ n _ -> countVal n
  IGetElementPtr _ _ b idxs -> countVal b + sum (map countVal idxs)
  ILoad _ p _ _ -> countVal p
  IStore v p _ _ -> countVal v + countVal p
  ILoadAtomic _ p _ _ _ -> countVal p
  IStoreAtomic v p _ _ _ -> countVal v + countVal p
  ICmpXchg _ p c n _ _ _ _ -> countVal p + countVal c + countVal n
  IAtomicRMW _ p v _ _ _ _ -> countVal p + countVal v
  IPhi _ arms -> sum (map (countVal . fst) arms)
  IExtractValue a _ -> countVal a
  IInsertValue a v _ -> countVal a + countVal v
  IExtractElement v ix -> countVal v + countVal ix
  IInsertElement v e ix -> countVal v + countVal e + countVal ix
  IShuffleVector a b ms -> countVal a + countVal b + countVal ms
  IRet (Just (_, v)) -> countVal v
  IRet Nothing -> 0
  ICondBr c _ _ -> countVal c
  ISwitch _ c _ _ -> countVal c
  IBr _ -> 0
  IUnreachable -> 0
  IFence _ _ -> 0
  where
    isPtrOperand (ValArg n) = case Map.lookup n atys of
      Just TyPtr -> True
      Just (TyPtrAddr _) -> True
      _ -> False
    isPtrOperand (ValTmp k) = case Map.lookup k itys of
      Just TyPtr -> True
      Just (TyPtrAddr _) -> True
      _ -> False
    isPtrOperand (ValConst (ConstGlobalAddr _)) = True
    isPtrOperand _ = False
    countVal (ValConst c) = countConst c
    countVal (ValConstTy _ c) = countConst c
    countVal _ = 0

-- | Count laundering casts inside a constant.
countConst :: LlvmConst -> Int
countConst c = case c of
  ConstPtrToInt _ _ -> 1
  ConstIntToPtr _ _ -> 1
  ConstBitCast TyPtr (ConstGlobalAddr _) -> 1
  ConstBitCast _ inner -> countConst inner
  ConstArray cs -> sum (map countConst cs)
  ConstVector cs -> sum (map countConst cs)
  ConstStruct cs -> sum (map countConst cs)
  ConstGep _ _ b idxs -> countConst b + sum (map countConst idxs)
  ConstAdd a b -> countConst a + countConst b
  ConstSub a b -> countConst a + countConst b
  ConstTrunc _ x -> countConst x
  _ -> 0

-- ---------------------------------------------------------------------------
-- * The gate
-- ---------------------------------------------------------------------------

-- | Run the hard gate with explicit exemptions.
auditModuleQualityWith :: AuditExemptions -> LlvmModule
                       -> Either [QualityIssue] ()
auditModuleQualityWith ex m
  | null issues = Right ()
  | otherwise = Left issues
  where
    issues = dupIssues ++ protoIssues ++ castIssues ++ provIssues
    fns = modFuncs m
    fnMap = Map.fromList [(funName f, f) | f <- fns]
    names = map funName fns
    dupIssues =
      [DuplicateSymbol n | n <- Set.toList dupSet]
      where
        counts = Map.fromListWith (+) [(n, 1 :: Int) | n <- names]
        dupSet = Map.keysSet (Map.filter (> 1) counts)
    protoIssues = concatMap checkFunc fns
    checkFunc f = case funBody f of
      Just blocks -> concatMap (checkBlock (funName f)) blocks
      Nothing -> []
    checkBlock caller blk =
      [ CallPrototypeMismatch caller detail
      | ICall _ cc ty (ValGlobal name) _ _ <- blockInsts blk
      , detail <- checkCall name cc ty
      ]
    checkCall name cc ty = case Map.lookup name fnMap of
      Just target
        | cc /= funCallConv target ->
            ["callee " ++ name ++ ": callconv "
              ++ show cc ++ " /= " ++ show (funCallConv target)]
        | ty /= TyFun (funRetType target)
                      (map fst (funParams target)) False ->
            ["callee " ++ name ++ ": call type "
              ++ show ty ++ " /= "
              ++ show (TyFun (funRetType target)
                             (map fst (funParams target)) False)]
        | otherwise -> []
      -- Calls to undeclared symbols are resolved against the
      -- interface manifest at canonicalization time; the gate only
      -- demands agreement with known targets.
      Nothing -> []
    castIssues = concatMap checkCasts fns ++ checkGlobalConsts
    fnNames = Map.fromList [(funName g, ()) | g <- fns]
    checkCasts f
      | Set.member (funName f) (exemptSet ex) = []
      | Just blocks <- funBody f =
          let (atys, itys) = funcTypeEnv fnNames f
          in [ SpuriousCast (funName f) ("cast in: " ++ show i)
             | blk <- blocks, i <- blockInsts blk
             , countInst atys itys i > 0
             ]
      | otherwise = []
    checkGlobalConsts =
      [ SpuriousCast ("@global:" ++ globName g) "laundering constant"
      | g <- modGlobals m
      , Just c <- [globInit g]
      , countConst c > 0
      ]
    provIssues = concatMap checkProv fns
    checkProv f
      | Set.member (funName f) (exemptSet ex) = []
      | Just blocks <- funBody f =
          let flat = concatMap blockInsts blocks
              -- Keyed by result index (stores and branches consume
              -- none), matching 'ValTmp' numbering.
              im = Map.fromList (ridPairs 0 flat)
          in [ PtrProvenanceBreak (funName f) ("inttoptr(add) in: " ++ show i)
             | i@(ICast CIntToPtr v _) <- flat
             , isAddTree im v
             ]
      | otherwise = []
    ridPairs _ [] = []
    ridPairs k (i : is)
      | producesResult i = (k, i) : ridPairs (k + 1) is
      | otherwise = ridPairs k is
    -- 'inttoptr' over integer arithmetic (an 'add' instruction, or a
    -- constant 'add' laundering a pointer) must be a
    -- 'getelementptr' instead.
    isAddTree :: Map Int LlvmInst -> LlvmValue -> Bool
    isAddTree im (ValTmp j) = case Map.lookup j im of
      Just (IBinop BAdd _ _ _ _) -> True
      Just (ICast _ inner _) -> isAddTree im inner
      _ -> False
    isAddTree _ (ValConst c) = constArithLaunders c
    isAddTree _ _ = False
    -- A constant launders a pointer anywhere in its subtree.
    constLaunders :: LlvmConst -> Bool
    constLaunders (ConstPtrToInt _ _) = True
    constLaunders (ConstIntToPtr _ x) = constLaunders x
    constLaunders (ConstBitCast _ x) = constLaunders x
    constLaunders (ConstAdd a b) = constLaunders a || constLaunders b
    constLaunders (ConstSub a b) = constLaunders a || constLaunders b
    constLaunders (ConstGep _ _ b idxs) =
      constLaunders b || any constLaunders idxs
    constLaunders (ConstArray cs) = any constLaunders cs
    constLaunders (ConstVector cs) = any constLaunders cs
    constLaunders (ConstStruct cs) = any constLaunders cs
    constLaunders (ConstTrunc _ x) = constLaunders x
    constLaunders _ = False
    -- A constant performs integer arithmetic over a laundered
    -- pointer (the constant-level shape that must be a GEP).
    constArithLaunders :: LlvmConst -> Bool
    constArithLaunders c@(ConstAdd a b) =
      constLaunders c || constArithLaunders a || constArithLaunders b
    constArithLaunders c@(ConstSub a b) =
      constLaunders c || constArithLaunders a || constArithLaunders b
    constArithLaunders (ConstIntToPtr _ x) = constArithLaunders x
    constArithLaunders (ConstBitCast _ x) = constArithLaunders x
    constArithLaunders (ConstTrunc _ x) = constArithLaunders x
    constArithLaunders (ConstGep _ _ b idxs) =
      constArithLaunders b || any constArithLaunders idxs
    constArithLaunders (ConstArray cs) = any constArithLaunders cs
    constArithLaunders (ConstVector cs) = any constArithLaunders cs
    constArithLaunders (ConstStruct cs) = any constArithLaunders cs
    constArithLaunders _ = False

-- | The hard gate: no exemptions.
auditModuleQuality :: LlvmModule -> Either [QualityIssue] ()
auditModuleQuality = auditModuleQualityWith noExemptions
