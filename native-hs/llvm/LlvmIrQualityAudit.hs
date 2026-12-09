-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE BangPatterns #-}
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
-- 4. __Calling-convention support__: every function convention must
--    have a writer encoding (See Note [W185-09 Audit Refusals]).
-- 5. __Alignment validity__: every global\/function alignment must
--    be a power of two in the writer's range.
-- 6. __Field-offset validity__: every @getelementptr@ struct step
--    must address a field of its element type.
-- 7. __Tag\/payload validity__: every constructor-shaped global must
--    carry an unsigned 64-bit tag and a matching payload arity.
--
-- Legs 4-7 fail closed on malformed shapes the old gate passed
-- through silently; the external proof stays in 'LlvmProtoCheck'
-- plus @llvm-bcanalyzer@ \/ @opt -passes=verify@ over emitted @.bc@.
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
  , auditSupportedCallConv
  , validAlignBytes
  , gepStepsOk
  , conTagPayloadOk
  ) where

import LlvmBitcodeAst
import LlvmCastEliminator (constTypeOf, instResultTypeOf, producesResult)

import Data.Bits ((.&.))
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
  | BadCallConv !String !String
    -- ^ function, detail: convention without a writer encoding
    -- (See Note [W185-09 Audit Refusals])
  | BadAlign !String !String
    -- ^ holder (function or "@global:name"), detail: alignment that
    -- is not a power of two in the writer's range
  | BadFieldOffset !String !String
    -- ^ function holding it, detail: @getelementptr@ struct step
    -- outside the element type
  | BadTagPayload !String !String
    -- ^ "@global:name", detail: constructor tag outside the
    -- unsigned 64-bit range or payload arity mismatch
  deriving (Eq, Show)

-- | Exemption set: function names whose bodies may legitimately
-- launder pointers (named user FFI\/raw-address primops such as
-- @addr2Int#@\/@int2Addr#@ lowering helpers). Nothing else is
-- exempt: duplicate symbols, prototype mismatches, provenance
-- breaks, bad calling conventions, bad alignments, bad field
-- offsets and bad tag payloads are always reported.
newtype AuditExemptions = AuditExemptions { exemptSet :: Set String }
  deriving (Eq, Show)

-- | No exemptions: the hard gate.
noExemptions :: AuditExemptions
noExemptions = AuditExemptions Set.empty

-- | Exempt exactly the named functions.
exemptNames :: [String] -> AuditExemptions
exemptNames = AuditExemptions . Set.fromList

-- ---------------------------------------------------------------------------
-- * Layout predicates (legs 4-7)
-- ---------------------------------------------------------------------------

-- Note [W185-09 Audit Refusals]:
-- legs 4-7 refuse malformed shapes the old gate passed through
-- silently. The calling-convention allowlist mirrors
-- 'CmmLlvmToBitcode.supportedCallConv' clause for clause so
-- lowering and audit agree exactly; the alignment bound mirrors
-- 'LlvmTypedClosureBuilder.checkAlignBytes'; the field-offset walk
-- mirrors 'LlvmTypedClosureBuilder.checkFieldIndex' lifted to whole
-- @getelementptr@ index lists (struct steps must be constant and in
-- range; array steps stay unrestricted, as in the builder). The
-- tag\/payload check recognizes constructor-shaped globals (a
-- @TyStruct@ headed by @TyInt 64@ with a @ConstStruct@ initializer)
-- and refuses out-of-range tags and arity mismatches; every other
-- global shape is out of scope and passes.
--
-- All four legs are unconditionally reported: like duplicate
-- symbols, prototype mismatches and provenance breaks, they never
-- consult the exemption set (See Note [W185-09 Refusal Wiring]).

-- | Whether a convention has a writer encoding in this lane: @ccc@,
-- @fastcc@, @ghccc@, @tailcc@, @coldcc@ (9) and @x86_stdcc@ (64).
-- Mirrors 'CmmLlvmToBitcode.supportedCallConv'.
auditSupportedCallConv :: CallConv -> Bool
auditSupportedCallConv CCC = True
auditSupportedCallConv CCFast = True
auditSupportedCallConv CCGhc = True
auditSupportedCallConv CCTail = True
auditSupportedCallConv (CCOther n) = n == 9 || n == 64

-- | Whether an alignment is admissible: unspecified is fine,
-- otherwise a power of two within the writer's range.
validAlignBytes :: Maybe Int -> Bool
validAlignBytes Nothing = True
validAlignBytes (Just a) = a >= 1 && a <= 4096 && (a .&. (a - 1)) == 0

-- | Whether @getelementptr@ index steps stay inside their element
-- type. The pointer step must be an integer value; each subsequent
-- step walks one level: a struct step must be a constant integer
-- addressing a field (any width; the value selects the field), an
-- array\/vector step must be an integer value (any index is
-- addressible), and stepping past a scalar is refused. An empty
-- index list is the identity and passes.
gepStepsOk :: LlvmType -> [LlvmValue] -> Bool
gepStepsOk _ [] = True
gepStepsOk sty (ptrStep : steps)
  | isIntValue ptrStep = walk sty steps
  | otherwise = False
  where
    walk _ [] = True
    walk (TyStruct _ fields) (s : rest) = case structStep s of
      Just k -> case indexList fields k of
        Just field -> walk field rest
        Nothing -> False
      Nothing -> False
    walk (TyArray _ elTy) (s : rest)
      | isIntValue s = walk elTy rest
      | otherwise = False
    walk (TyVector _ elTy) (s : rest)
      | isIntValue s = walk elTy rest
      | otherwise = False
    walk _ (_ : _) = False
    structStep (ValConst (ConstInt (TyInt _) k)) = Just (fromIntegral k)
    structStep _ = Nothing
    isIntValue (ValConst (ConstInt (TyInt _) _)) = True
    isIntValue (ValConstTy (TyInt _) _) = True
    isIntValue (ValArg _) = True
    isIntValue (ValTmp _) = True
    isIntValue _ = False

-- | Whether a global passes the constructor tag\/payload check:
-- 'True' for every non-constructor-shaped global, and for
-- constructor-shaped ones exactly when the tag is an unsigned
-- 64-bit value and the payload arity matches the struct.
conTagPayloadOk :: LlvmGlobal -> Bool
conTagPayloadOk g = case (globType g, globInit g) of
  (TyStruct _ (TyInt 64 : fields), Just (ConstStruct (tagC : payload)))
    | ConstInt (TyInt 64) tag <- tagC ->
        tag >= 0 && tag < 2 ^ (64 :: Int)
          && length payload == length fields
  (TyStruct _ (TyInt 64 : _), Nothing) -> True
  (TyStruct _ (TyInt 64 : _), _) -> False
  _ -> True

-- ---------------------------------------------------------------------------
-- * Queries
-- ---------------------------------------------------------------------------

-- | Whether one direct call agrees with its target's prototype and
-- convention. Calls to undeclared symbols agree: the gate only
-- demands agreement with known targets. Shared by
-- 'prototypeAgreement' and 'moduleQualityMetrics' so the metric and
-- the gate verdict can never disagree on a site.
callAgrees :: Map String LlvmFunc -> CallConv -> LlvmType -> String -> Bool
callAgrees fnMap cc ty name = case Map.lookup name fnMap of
  Just target -> cc == funCallConv target
    && ty == TyFun (funRetType target)
                   (map fst (funParams target))
                   False
  Nothing -> True

-- | @(agreeing, total)@ direct-call sites: how many 'ICall's with a
-- 'ValGlobal' callee match their target's prototype and convention.
--
-- Note [B3 single pass]: the single-pass walk counts agreeing and
-- total sites in one traversal instead of filtering the site list
-- twice.
prototypeAgreement :: LlvmModule -> (Int, Int)
prototypeAgreement m = goSites (0, 0) sites
  where
    -- Total strict site walk replacing the former 'Data.List.foldl''
    -- site; identical left-to-right order and counts.
    goSites :: (Int, Int) -> [(CallConv, LlvmType, String)] -> (Int, Int)
    goSites (!agree, !total) [] = (agree, total)
    goSites (!agree, !total) (site : rest) =
      let acc' = count (agree, total) site
      in acc' `seq` goSites acc' rest
    fns = Map.fromList [(funName f, f) | f <- modFuncs m]
    sites =
      [ (cc, ty, name)
      | f <- modFuncs m, Just blocks <- [funBody f]
      , blk <- blocks
      , ICall _ cc ty (ValGlobal name) _ _ <- blockInsts blk
      ]
    count (agree, total) (cc, ty, name)
      | callAgrees fns cc ty name = (agree + 1, total + 1)
      | otherwise = (agree, total + 1)

-- | Spurious casts in one function (exempt functions count zero).
-- Shared by 'spuriousCastCount' and 'moduleQualityMetrics' so the
-- metric and the gate verdict can never disagree on a function.
funcSpuriousCasts :: Set String -> Map String () -> LlvmFunc -> Int
funcSpuriousCasts exempt fnNames f
  | Set.member (funName f) exempt = 0
  | Just blocks <- funBody f =
      let (atys, itys) = funcTypeEnv fnNames f
          -- Total strict block/instruction walks replacing the former
          -- nested 'Data.List.foldl'' sites; identical left-to-right
          -- order and counts.
          goBlocks :: Int -> [LlvmBlock] -> Int
          goBlocks !n [] = n
          goBlocks !n (blk : rest) =
            let n' = goInsts n (blockInsts blk)
            in n' `seq` goBlocks n' rest
          goInsts :: Int -> [LlvmInst] -> Int
          goInsts !n [] = n
          goInsts !n (i : is) =
            let n' = n + countInst atys itys i
            in n' `seq` goInsts n' is
      in goBlocks 0 blocks
  | otherwise = 0

-- | Count of spurious pointer\/integer laundering casts, honouring
-- exemptions (function bodies named in the set are skipped).
--
-- Note [B7 fused counting]: strict recursions count each function
-- and global with no intermediate lists (see 'funcSpuriousCasts').
-- The old nested @sum@ comprehensions allocated a list per block
-- plus one per module; the counts are unchanged.
spuriousCastCount :: AuditExemptions -> LlvmModule -> Int
spuriousCastCount ex m =
  goFuncs 0 (modFuncs m) + goConsts 0 (modGlobals m)
  where
    -- Total strict walks replacing the former 'Data.List.foldl''
    -- sites; identical left-to-right order and counts.
    goFuncs :: Int -> [LlvmFunc] -> Int
    goFuncs !n [] = n
    goFuncs !n (f : rest) =
      let n' = n + funcSpuriousCasts (exemptSet ex) fnNames f
      in n' `seq` goFuncs n' rest
    goConsts :: Int -> [LlvmGlobal] -> Int
    goConsts !n [] = n
    goConsts !n (g : rest) =
      let n' = countOneConst n g
      in n' `seq` goConsts n' rest
    fnNames = Map.fromList [(funName g, ()) | g <- modFuncs m]
    countOneConst n g = case globInit g of
      Just c -> n + countConst c
      Nothing -> n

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
--
-- Note [B7 fused metrics]: one total strict recursion over the
-- functions measures every count. The old code traversed the
-- function list once per record field plus full extra traversals
-- inside 'spuriousCastCount' and 'prototypeAgreement'; each leg
-- reuses the gate's own per-function queries ('funcSpuriousCasts',
-- 'callAgrees'), so values agree exactly.
moduleQualityMetrics :: AuditExemptions -> LlvmModule
                     -> ModuleQualityMetrics
moduleQualityMetrics ex m = finalize (goSteps (0, 0, 0, 0, 0, 0, 0) fns)
  where
    fns = modFuncs m
    fnMap = Map.fromList [(funName f, f) | f <- fns]
    fnNames = Map.fromList [(funName g, ()) | g <- fns]
    exempt = exemptSet ex
    finalize (nf, nd, nb, ni, nc, ag, to) =
      ModuleQualityMetrics nf nd nb ni nc ag to
    -- Total strict walks replacing the former nested
    -- 'Data.List.foldl'' sites; identical counts and order.
    goSteps :: (Int, Int, Int, Int, Int, Int, Int) -> [LlvmFunc]
            -> (Int, Int, Int, Int, Int, Int, Int)
    goSteps !acc [] = acc
    goSteps !acc (f : rest) =
      let acc' = step acc f
      in acc' `seq` goSteps acc' rest
    step (!nf, !nd, !nb, !ni, !nc, !ag, !to) f =
      ( nf + 1, nd + defined1, nb + nBlocks, ni + nInsts
      , nc + funcSpuriousCasts exempt fnNames f, ag + sAgree, to + sTotal
      )
      where
        body = funBody f
        defined1 = case body of
          Just _ -> 1
          Nothing -> 0
        blocks = case body of
          Just bs -> bs
          Nothing -> []
        nBlocks = length blocks
        nInsts = goCount 0 blocks
        goCount :: Int -> [LlvmBlock] -> Int
        goCount !n [] = n
        goCount !n (blk : blks) =
          let n' = n + length (blockInsts blk)
          in n' `seq` goCount n' blks
        (sAgree, sTotal) = goOver (0, 0) blocks
        goOver :: (Int, Int) -> [LlvmBlock] -> (Int, Int)
        goOver !acc [] = acc
        goOver !acc (blk : blks) =
          let acc' = goInst acc (blockInsts blk)
          in acc' `seq` goOver acc' blks
        goInst :: (Int, Int) -> [LlvmInst] -> (Int, Int)
        goInst !acc [] = acc
        goInst !acc (inst : is) =
          let acc' = overInst acc inst
          in acc' `seq` goInst acc' is
        overInst (!a, !t) inst = case inst of
          ICall _ cc ty (ValGlobal name) _ _ ->
            (if callAgrees fnMap cc ty name then a + 1 else a, t + 1)
          _ -> (a, t)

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
    --
    -- Note [B7 strict environment]: the accumulator and the index
    -- are forced at every step, so a long function cannot stack
    -- suspended 'Map.insert' and @(k + 1)@ thunks behind the walk.
    go :: Map Int LlvmType -> Int -> [LlvmInst] -> Map Int LlvmType
    go !env !_ [] = env
    go !env !k (i : is) =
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

-- Note [W185-09 Refusal Wiring]:
-- legs 4-7 below report unconditionally (never consulting @ex@),
-- exactly like duplicate symbols, prototype mismatches and
-- provenance breaks (See Note [W185-09 Audit Refusals]): a malformed
-- convention, alignment, field step or tag payload is never a
-- legitimate FFI shape.

-- | Run the hard gate with explicit exemptions.
auditModuleQualityWith :: AuditExemptions -> LlvmModule
                       -> Either [QualityIssue] ()
auditModuleQualityWith ex m
  | null issues = Right ()
  | otherwise = Left issues
  where
    issues = dupIssues ++ protoIssues ++ castIssues ++ provIssues
      ++ ccIssues ++ alignIssues ++ gepIssues ++ tagIssues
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
      Just blocks -> concatMap (checkBlock f) blocks
      Nothing -> []
    -- Note [W265-08 Call Argument Skew]: the prototype check compares
    -- the call's declared type against the target, but a call whose
    -- @callTy@ agrees can still pass a value of the wrong scalar type
    -- (e.g. an @i32@ constant to an @i64@ parameter), which only the
    -- external verifier used to catch. Compare each known-typed
    -- argument against scalar (@TyInt@/@TyFloat@/@TyDouble@)
    -- parameters; unknown value types stay unknown and pass, exactly
    -- as in 'funcTypeEnv', so the leg cannot misfire on unresolvable
    -- temporaries.
    checkBlock f blk =
      [ CallPrototypeMismatch (funName f) detail
      | ICall _ cc ty (ValGlobal name) args _ <- blockInsts blk
      , detail <- checkCall name cc ty ++ checkArgSkew f name args
      ]
    checkArgSkew f name args = case Map.lookup name fnMap of
      Just target ->
        let (atys, _) = funcTypeEnv fnNames f
            -- Note [W266-03 Tmp Numbering]: 'ValTmp' indices count
            -- only result-producing instructions ('producesResult',
            -- mirroring the writer), so this leg builds its own
            -- environment with that numbering; 'funcTypeEnv' counts
            -- every instruction and would misresolve temporaries
            -- after any store/branch.
            insts = case funBody f of
              Just blocks -> concatMap blockInsts blocks
              Nothing -> []
            itys = buildTy Map.empty 0 insts
            buildTy env _ [] = env
            buildTy env k (i : is) =
              let r (ValArg n) = Map.lookup n atys
                  r (ValTmp j) = Map.lookup j env
                  r (ValConst c) = constTypeOf c
                  r (ValConstTy t _) = Just t
                  r (ValGlobal g)
                    | Map.member g fnNames = Just TyPtr
                    | otherwise = Nothing
                  k' = if producesResult i then k + 1 else k
              in case instResultTypeOf r i of
                   Just t | producesResult i ->
                     buildTy (Map.insert k t env) k' is
                   _ -> buildTy env k' is
            valTy (ValArg n) = Map.lookup n atys
            valTy (ValTmp j) = Map.lookup j itys
            valTy (ValConst c) = constTypeOf c
            valTy (ValConstTy t _) = Just t
            valTy _ = Nothing
            isScalar (TyInt _) = True
            isScalar TyFloat = True
            isScalar TyDouble = True
            isScalar _ = False
            skewed (pty, arg) = isScalar pty
              && case valTy arg of
                   Just aty -> aty /= pty
                   Nothing -> False
        in [ "callee " ++ name ++ ": arg " ++ show k
               ++ " type skew: " ++ show (valTy arg)
               ++ " /= param " ++ show pty
           | (k, pty, arg) <- zip3 ([0 ..] :: [Int]) (map fst (funParams target)) args
           , skewed (pty, arg)
           ]
      Nothing -> []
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
    ccIssues =
      [ BadCallConv (funName f)
          ("unsupported convention: " ++ show (funCallConv f))
      | f <- fns, not (auditSupportedCallConv (funCallConv f)) ]
    alignIssues =
      [ BadAlign (funName f)
          ("bad function alignment: " ++ show (funAlign f))
      | f <- fns, not (validAlignBytes (funAlign f)) ]
      ++ [ BadAlign ("@global:" ++ globName g)
               ("bad global alignment: " ++ show (globAlign g))
           | g <- modGlobals m, not (validAlignBytes (globAlign g)) ]
      ++ concatMap checkAccessAlign fns
    checkAccessAlign f = case funBody f of
      Just blocks ->
        [ BadAlign (funName f) ("bad access alignment in: " ++ show i)
        | blk <- blocks, i <- blockInsts blk
        , not (accessAlignOk i) ]
      Nothing -> []
    accessAlignOk (ILoad _ _ al _) = validAlignBytes al
    accessAlignOk (IStore _ _ al _) = validAlignBytes al
    accessAlignOk (ILoadAtomic _ _ al _ _) = validAlignBytes (Just al)
    accessAlignOk (IStoreAtomic _ _ al _ _) = validAlignBytes (Just al)
    accessAlignOk _ = True
    gepIssues = concatMap checkGep fns
    checkGep f = case funBody f of
      Just blocks ->
        [ BadFieldOffset (funName f) ("bad getelementptr in: " ++ show i)
        | blk <- blocks, i@(IGetElementPtr _ sty _ idxs) <- blockInsts blk
        , not (gepStepsOk sty idxs) ]
      Nothing -> []
    tagIssues =
      [ BadTagPayload ("@global:" ++ globName g)
          "bad constructor tag or payload arity"
      | g <- modGlobals m, not (conTagPayloadOk g) ]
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
