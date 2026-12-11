-- SPDX-License-Identifier: Apache-2.0
-- | Small lint-preserving 'LlvmModule' optimization pipeline.
--
-- Four passes, each @LlvmModule -> (LlvmModule, Int)@ returning the
-- rewritten module plus a progress counter, composed by
-- 'runBitcodePipeline':
--
-- * 'bcConstProp': folds integer @add@\/@sub@\/@mul@\/@and@\/@or@\/@xor@\/
--   @shl@\/@lshr@\/@ashr@ and, with a nonzero divisor guard,
--   @udiv@\/@sdiv@\/@urem@\/@srem@ over 'ConstInt' operands (modular by
--   operand type width; @sdiv INT_MIN, -1@ is poison and never folded),
--   folds integer @trunc@\/@zext@\/@sext@ over 'ConstInt', folds
--   constant @icmp@ (plus same-operand @icmp@, mirroring LLVM
--   @instsimplify@), folds @select@ over a constant @i1@ condition or
--   identical arms when the surviving arm is constant, rewrites
--   constant @condbr@ and @switch@ to direct branches, simplifies
--   @condbr@ with identical targets and caseless @switch@ to direct
--   branches, and propagates known integer constants into later
--   operands to a fixpoint. Instructions are rewritten in place:
--   nothing is removed and no 'ValTmp' index is renumbered.
-- * 'bcTrivialDce': drops unused pure SSA instructions to a fixpoint
--   (never calls, loads, stores, atomics or terminators; the one
--   @alloca@ exception is an unused static-count @alloca@, which
--   reserves stack no observer can reach and which LLVM @die@ drops as
--   well) and renumbers 'ValTmp' references across the function after
--   removal. Dynamic-count @alloca@s are kept: their extent is a
--   runtime effect.
-- * 'bcGotDevirt': rewrites GOT-indirect calls into direct 'ValGlobal'
--   calls at matching prototypes. Constant-slot sites (a
--   @getelementptr@ into a constant address-taken array global plus a
--   load feeding an indirect call in the same function) are rewritten
--   in place and the then-dead @getelementptr@\/load pair is dropped
--   internally. Single-block dispatch trampolines (a constant GOT array
--   indexed by one @ValArg@, loaded and indirectly called while
--   forwarding the remaining arguments) are devirtualized at every call
--   site passing a constant index — the index argument is dropped and
--   the call retargeted — and a trampoline left with no uses is dropped
--   (internal linkage only). The GOT global itself is always kept.
-- * 'bcDeadSymbolElim': drops unreachable 'LInternal'\/'LPrivate'
--   functions and unreferenced internal globals. Roots are @main@,
--   @__ghc_entry_got@, @__ghc_info_table@, every 'LExternal' symbol, and
--   the transitive closure over 'ValGlobal'\/'ConstGlobalAddr' (plus
--   alias-target and prefix-data) references.
-- * 'bcCanonicalClean': folds identity @getelementptr@s (every index
--   a constant zero, plain or typed-integer-null; W282) to their base
--   pointer, folds opaque-pointer identity @bitcast@s over syntactic
--   pointer sources (W282), forwards single-arm
--   @phi@s and same-value @phi@s over non-SSA values, forwards
--   identical-arm @select@s, and sweeps the orphaned pure producers
--   with 'bcTrivialDce'. Every replacement value is an operand of
--   the folded instruction (or dominates everywhere), so the
--   substitution preserves definition dominance; only lint-clean
--   input stays lint-clean, and malformed input never hangs the
--   pass (all resolution is fuel-bounded). Opt-in B3 pass: the
--   @all@ expansion is the frozen b2 contract and is unchanged.
--
-- Every pass preserves lint-cleanliness ('BitcodeLinter'): substitutions
-- only replace uses by constants or retarget calls at matching
-- prototypes, terminator rewrites keep existing labels, and every
-- removal is followed by dense 'ValTmp' renumbering. Tail markers,
-- calling conventions, call attributes and alignments travel
-- unchanged through every rewrite (the trampoline bypass keeps the
-- call-site convention and refuses on drift); no pass invents,
-- drops, or renames an attribute.
--
-- Remote build (GHC 9.14; execute on the remote host, never locally here):
--
-- @
-- GHC=/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc
-- $GHC -O1 -Wall -Werror -inative-hs/llvm \
--   -c native-hs/llvm/BitcodeOpt.hs \
--   -outputdir /tmp/wt-llvm-bc-pipe-build
-- @
--
-- The @-inative-hs/llvm@ include supplies 'LlvmCastEliminator',
-- whose 'producesResult' numbering discipline (and @layout@\/@rebuild@
-- patterns, mirrored here as 'layoutFunc'\/'rebuildDrop') this pipeline
-- reuses so renumbering agrees with the writer.
module BitcodeOpt
  ( OptStats (..)
  , bcConstProp
  , bcTrivialDce
  , bcGotDevirt
  , bcDeadSymbolElim
  , bcCanonicalClean
  , bcTier5Fold
  , bcDeadStoreAlloc
  , bcTier5Clean
  , runBitcodePipeline
  , optSupportedCallConv
  , checkCallConvs
  , checkSsaOperands
  , checkPipelinePasses
  , runBitcodePipelineChecked
  ) where

import LlvmBitcodeAst
import LlvmCastEliminator (pruneNarrowingCasts, producesResult)
import LlvmProtoTable (canonicalizeModule, emptyInterface, pruneDeadProtos)

import Data.Bits ((.&.), (.|.), shiftL, xor)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set

-- ---------------------------------------------------------------------------
-- * Statistics and pipeline
-- ---------------------------------------------------------------------------

-- | Per-pass progress counters for one pipeline run.
data OptStats = OptStats
  { optConstFolded :: !Int
    -- ^ instructions folded or constant-propagated by 'bcConstProp'
  , optDceRemoved :: !Int
    -- ^ instructions dropped by 'bcTrivialDce'
  , optDevirtCount :: !Int
    -- ^ indirect calls devirtualized by 'bcGotDevirt'
  , optPrunedDead :: !Int
    -- ^ functions plus globals dropped by 'bcDeadSymbolElim'
  } deriving (Eq, Show)

-- | Zero counters.
emptyStats :: OptStats
emptyStats = OptStats 0 0 0 0

-- | Run named passes left to right. @all@ expands to
-- @const,dce,got-devirt,global-dce@ in that order (fold first so more
-- GOT indices become constant, global pruning last). Unknown names are
-- a 'Left' error.
runBitcodePipeline :: [String] -> LlvmModule
                   -> Either String (LlvmModule, OptStats)
runBitcodePipeline names m = case checkPipelinePasses names of
  Left err -> Left err
  Right groups -> Right (foldPasses (m, emptyStats) groups)
  where
    -- Total strict left fold over pass names (explicit recursion
    -- replacing 'Data.List.foldl'' so no list import is needed on
    -- either GHC 9.8.4 or GHC 9.14).
    foldPasses :: (LlvmModule, OptStats) -> [String] -> (LlvmModule, OptStats)
    foldPasses acc [] = acc
    foldPasses acc (g : gs) =
      let !accNext = applyPass acc g in foldPasses accNext gs

-- | Expand one pass name (@all@ becomes the four passes in order).
expandPass :: String -> Either String [String]
expandPass p = case p of
  "const" -> Right ["const"]
  "dce" -> Right ["dce"]
  "got-devirt" -> Right ["got-devirt"]
  "global-dce" -> Right ["global-dce"]
  "all" -> Right ["const", "dce", "got-devirt", "global-dce"]
  _ -> Left ("unknown pass: " ++ p)

-- | Apply one (already expanded) pass, accumulating its counter.
applyPass :: (LlvmModule, OptStats) -> String -> (LlvmModule, OptStats)
applyPass (modul, st) p = case p of
  "const" ->
    let (modulNext, n) = bcConstProp modul
    in (modulNext, st { optConstFolded = optConstFolded st + n })
  "dce" ->
    let (modulNext, n) = bcTrivialDce modul
    in (modulNext, st { optDceRemoved = optDceRemoved st + n })
  "got-devirt" ->
    let (modulNext, n) = bcGotDevirt modul
    in (modulNext, st { optDevirtCount = optDevirtCount st + n })
  "global-dce" ->
    let (modulNext, n) = bcDeadSymbolElim modul
    in (modulNext, st { optPrunedDead = optPrunedDead st + n })
  -- Unreachable: 'expandPass' rejects unknown names before any pass
  -- runs. Returns the module unchanged for totality.
  _ -> (modul, st)

-- ---------------------------------------------------------------------------
-- * Checked pipeline and module validators
-- ---------------------------------------------------------------------------

-- Note [W194-08 Fail-Closed Opt Boundaries]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The rewrite passes above are total over malformed input by
-- construction (fuel-bounded fixpoints, 'Nothing' on out-of-range
-- indices, no folds on absurd widths), which keeps them from hanging
-- or crashing -- but totality alone cannot tell a caller that the
-- OUTPUT is trustworthy: a stale 'ValTmp' surviving renumbering, a
-- convention rewritten by a future pass, or an unknown pass name
-- would all flow downstream silently. The validators below close
-- that gap without touching the frozen pass contracts:
--
-- * 'optSupportedCallConv' mirrors
--   'CmmLlvmToBitcode.supportedCallConv' exactly (the two predicates
--   must agree; the triad probe asserts agreement over the supported
--   set plus exotic ids, so drift fails the suite, not the user);
-- * 'checkCallConvs' refuses unsupported conventions on any function
--   and convention drift at resolved direct call sites;
-- * 'checkSsaOperands' refuses dangling 'ValTmp'\/'ValArg' indices,
--   dangling block labels and dangling global references;
-- * 'checkPipelinePasses' expands pass names ('runBitcodePipeline'
--   is reimplemented over it, unchanged);
-- * 'runBitcodePipelineChecked' runs the pipeline and refuses
--   corrupted output (or malformed input) with a 'Left' error
--   instead of emitting it.
--
-- Every validator is one 'Map'\/'Set' build plus one zipped walk per
-- function body: no per-element 'indexList' scans (see Note [B3
-- linear inst map]).

-- | Whether a lowered convention has a writer encoding in this lane.
-- Must agree with 'CmmLlvmToBitcode.supportedCallConv' exactly (see
-- Note [W194-08 Fail-Closed Opt Boundaries]).
optSupportedCallConv :: CallConv -> Bool
optSupportedCallConv CCC = True
optSupportedCallConv CCFast = True
optSupportedCallConv CCGhc = True
optSupportedCallConv CCTail = True
optSupportedCallConv (CCOther n) = n == 9 || n == 64

-- | Refuse unsupported calling conventions on any function and
-- convention drift at resolved direct call sites. Indirect calls
-- (through 'ValTmp') carry no static target and are left to the
-- linter.
checkCallConvs :: LlvmModule -> Either String ()
checkCallConvs m = do
  mapM_ checkDecl (modFuncs m)
  mapM_ checkCalls (modFuncs m)
  where
    fnMap :: Map String LlvmFunc
    fnMap = Map.fromList [(funName f, f) | f <- modFuncs m]
    checkDecl :: LlvmFunc -> Either String ()
    checkDecl f
      | optSupportedCallConv (funCallConv f) = Right ()
      | otherwise = Left ("unsupported calling convention on function "
                          ++ funName f ++ ": " ++ show (funCallConv f))
    checkCalls :: LlvmFunc -> Either String ()
    checkCalls f = case funBody f of
      Nothing -> Right ()
      Just blocks ->
        mapM_ (checkSite (funName f)) (concatMap blockInsts blocks)
    -- Only direct calls resolve to a declaration; every other shape
    -- is accepted here (see Note [W194-08 Fail-Closed Opt
    -- Boundaries]).
    checkSite :: String -> LlvmInst -> Either String ()
    checkSite fname i = case i of
      ICall _ cc _ (ValGlobal g) _ _ -> case Map.lookup g fnMap of
        Nothing -> Left (fname ++ ": direct call to undeclared function " ++ g)
        Just target
          | funCallConv target == cc -> Right ()
          | otherwise -> Left (fname ++ ": call-site convention drift calling "
                               ++ g ++ " (site " ++ show cc
                               ++ ", target " ++ show (funCallConv target) ++ ")")
      _ -> Right ()

-- | Refuse dangling SSA\/argument indices, dangling block labels and
-- dangling global references. Result and argument indices are
-- function-local; labels likewise; globals may resolve to any module
-- symbol (function, global or alias). Definition dominance is the
-- linter's job; only resolution is checked here.
checkSsaOperands :: LlvmModule -> Either String ()
checkSsaOperands m = do
  mapM_ (checkFunc syms) (modFuncs m)
  mapM_ (checkGlob syms) (modGlobals m)
  mapM_ (checkAlias syms) (modAliases m)
  where
    syms :: Set String
    syms = Set.fromList
      ([funName f | f <- modFuncs m]
        ++ [globName g | g <- modGlobals m]
        ++ [aliasName a | a <- modAliases m])
    checkFunc :: Set String -> LlvmFunc -> Either String ()
    checkFunc ss f = case funBody f of
      Nothing -> Right ()
      Just blocks -> do
        let flat = concatMap blockInsts blocks
            (_, ridOf, _) = layoutFunc blocks
            nResults = Map.size ridOf
            nParams = length (funParams f)
            labels = Set.fromList (map blockName blocks)
        mapM_ (checkInst ss (funName f) nResults nParams labels) flat
    checkInst :: Set String -> String -> Int -> Int -> Set String
              -> LlvmInst -> Either String ()
    checkInst ss fname nRes nPar labels i = do
      mapM_ (checkVal ss fname nRes nPar) (operandsOf i)
      case i of
        IBr d -> checkLabel fname labels d
        ICondBr _ t e -> mapM_ (checkLabel fname labels) [t, e]
        ISwitch _ _ d cases ->
          mapM_ (checkLabel fname labels) (d : map snd cases)
        IPhi _ arms -> case dupPhiPred arms of
          -- W284: LLVM admits at most one incoming arm per
          -- predecessor block (mirrors the linter gate).
          Just lab -> Left (fname ++ ": duplicate phi predecessor " ++ lab)
          Nothing -> mapM_ (checkLabel fname labels . snd) arms
        -- Non-branching shapes carry no labels (see Note [W194-08
        -- Fail-Closed Opt Boundaries]).
        _ -> Right ()
    checkVal :: Set String -> String -> Int -> Int
             -> LlvmValue -> Either String ()
    checkVal ss fname nRes nPar v = case v of
      -- Every 'LlvmValue' constructor is classified explicitly (no
      -- wildcard) so a future constructor fails the '-Wall -Werror'
      -- gate until it is classified here.
      ValTmp k
        | k < 0 || k >= nRes -> Left (fname ++ ": dangling SSA reference ValTmp "
                                      ++ show k ++ " (" ++ show nRes
                                      ++ " results)")
        | otherwise -> Right ()
      ValArg a
        | a < 0 || a >= nPar -> Left (fname ++ ": dangling argument ValArg "
                                      ++ show a ++ " (" ++ show nPar
                                      ++ " params)")
        | otherwise -> Right ()
      ValGlobal g
        | Set.member g ss -> Right ()
        | otherwise -> Left (fname ++ ": dangling global reference " ++ g)
      ValConst _ -> Right ()
      ValConstTy _ _ -> Right ()
    checkGlob :: Set String -> LlvmGlobal -> Either String ()
    checkGlob ss g = case globInit g of
      Nothing -> Right ()
      Just c -> case [r | r <- refsInConst c, not (Set.member r ss)] of
        [] -> Right ()
        (r : _) -> Left ("dangling global reference " ++ r
                        ++ " in initializer of " ++ globName g)
    checkAlias :: Set String -> LlvmAlias -> Either String ()
    checkAlias ss a
      | Set.member (aliasTarget a) ss = Right ()
      | otherwise = Left ("dangling alias target " ++ aliasTarget a
                          ++ " (alias " ++ aliasName a ++ ")")

-- | First duplicated phi predecessor label, if any (single pass).
dupPhiPred :: [(LlvmValue, String)] -> Maybe String
dupPhiPred arms = go Set.empty (map snd arms)
  where
    go :: Set String -> [String] -> Maybe String
    go _ [] = Nothing
    go seen (x : xs)
      | Set.member x seen = Just x
      | otherwise = go (Set.insert x seen) xs

-- | Label resolution for one branch target.
checkLabel :: String -> Set String -> String -> Either String ()
checkLabel fname labels l
  | Set.member l labels = Right ()
  | otherwise = Left (fname ++ ": branch to unknown block " ++ l)

-- | Expand pipeline pass names, refusing unknown names. The @all@
-- expansion is the frozen b2 contract, unchanged.
checkPipelinePasses :: [String] -> Either String [String]
checkPipelinePasses names = case traverse expandPass names of
  Left err -> Left err
  Right groups -> Right (concat groups)

-- | Run the pipeline and refuse corrupted output (or malformed input)
-- with a 'Left' error instead of emitting it. The contracts of the
-- individual passes are unchanged; this wrapper only adds the
-- tripwire (see Note [W194-08 Fail-Closed Opt Boundaries]).
runBitcodePipelineChecked :: [String] -> LlvmModule
                          -> Either String (LlvmModule, OptStats)
runBitcodePipelineChecked names m = do
  groups <- checkPipelinePasses names
  case checkSsaOperands m of
    Left err -> Left ("pipeline input malformed: " ++ err)
    Right () -> case checkCallConvs m of
      Left err -> Left ("pipeline input malformed: " ++ err)
      Right () ->
        let (mNext, st) = foldPasses (m, emptyStats) groups
        in case checkSsaOperands mNext of
          Left err -> Left ("pipeline corrupted module: " ++ err)
          Right () -> case checkCallConvs mNext of
            Left err -> Left ("pipeline corrupted module: " ++ err)
            Right () -> Right (mNext, st)
  where
    -- Total strict left fold over pass names (explicit recursion
    -- replacing 'Data.List.foldl'').
    foldPasses :: (LlvmModule, OptStats) -> [String] -> (LlvmModule, OptStats)
    foldPasses acc [] = acc
    foldPasses acc (g : gs) =
      let !accNext = applyPass acc g in foldPasses accNext gs

-- ---------------------------------------------------------------------------
-- * Constant propagation
-- ---------------------------------------------------------------------------

-- | Fold integer arithmetic\/comparisons over 'ConstInt', propagate known
-- integer constants into later operands, and simplify constant
-- @condbr@\/@switch@ terminators. In-place only: no instruction is
-- removed and no index is renumbered, so use sites stay valid by
-- construction.
bcConstProp :: LlvmModule -> (LlvmModule, Int)
bcConstProp m = (m { modFuncs = fns }, total)
  where
    results :: [(LlvmFunc, Int)]
    results = map constPropFunc (modFuncs m)
    fns :: [LlvmFunc]
    fns = map fst results
    total :: Int
    total = sum (map snd results)

-- | Propagate constants through one function to a fixpoint (bounded;
-- one round either makes progress or the pass is done).
constPropFunc :: LlvmFunc -> (LlvmFunc, Int)
constPropFunc f = case funBody f of
  Nothing -> (f, 0)
  Just blocks ->
    let (blocksNext, n) = propFix 16 blocks Map.empty 0
    in (f { funBody = Just blocksNext }, n)

-- | Fixpoint driver: one emission-order sweep per round, threading the
-- known-constant environment forward.
propFix :: Int -> [LlvmBlock] -> Map Int (LlvmType, Integer) -> Int
        -> ([LlvmBlock], Int)
propFix 0 blocks _ acc = (blocks, acc)
propFix fuel blocks env acc =
  let flat = concatMap blockInsts blocks
      (flatNext, envNext, cnt, changed) = propPass env flat 0
      blocksNext = splitBlocks blocks flatNext
  in if changed
       then propFix (fuel - 1) blocksNext envNext (acc + cnt)
       else (blocksNext, acc + cnt)

-- | One emission-order sweep. The environment maps result indices to
-- known @(type, value)@ pairs; substitution only replaces a 'ValTmp' by
-- a constant of the producer's own type.
propPass :: Map Int (LlvmType, Integer) -> [LlvmInst] -> Int
         -> ([LlvmInst], Map Int (LlvmType, Integer), Int, Bool)
propPass env [] _ = ([], env, 0, False)
propPass env (i : is) rid =
  let sub :: LlvmValue -> LlvmValue
      sub v = case v of
        ValTmp k -> case Map.lookup k env of
          Just (ty, n) -> ValConst (ConstInt ty n)
          Nothing -> v
        _ -> v
      iSub = substInst sub i
      (iNext, envNext, progress) = foldOne rid iSub env
      changed = iNext /= i || progress
      ridNext = if producesResult i then rid + 1 else rid
      (rest, envFinal, cntRest, chgRest) = propPass envNext is ridNext
      cntHere = if changed then 1 else 0
  in (iNext : rest, envFinal, cntHere + cntRest, changed || chgRest)

-- | Fold or simplify one (already substituted) instruction. Returns the
-- rewritten instruction, the extended environment, and whether a fresh
-- constant fact was learned (which counts as progress even when the
-- instruction text is unchanged, e.g. @mul 6 7@).
foldOne :: Int -> LlvmInst -> Map Int (LlvmType, Integer)
        -> (LlvmInst, Map Int (LlvmType, Integer), Bool)
foldOne rid i env = case i of
  IBinop op _ ty@(TyInt w) (ValConst (ConstInt _ a)) (ValConst (ConstInt _ b)) ->
    case foldBinop op w a b of
      Just r -> record ty r
      Nothing -> (i, env, False)
  ICmp pr (TyInt w) (ValConst (ConstInt _ a)) (ValConst (ConstInt _ b)) ->
    case foldIcmp pr w a b of
      Just r -> record (TyInt 1) r
      Nothing -> (i, env, False)
  -- Same-operand comparison: @icmp@ never traps, so the outcome is
  -- fixed by the predicate alone (LLVM @instsimplify@ folds these).
  ICmp pr _ a b
    | a == b -> case foldSameIcmp pr of
        Just r -> record (TyInt 1) r
        Nothing -> (i, env, False)
  ICast op (ValConst (ConstInt (TyInt w) a)) dt@(TyInt w2) ->
    case foldIntCast op w a w2 of
      Just r -> record dt r
      Nothing -> (i, env, False)
  -- B3-W183: only an @i1@ condition folds here. A wider constant
  -- condition is malformed input (LLVM @select@ conditions are @i1@
  -- or a vector of @i1@); folding it would hide the malformed shape.
  ISelect _ (ValConst (ConstInt (TyInt 1) n)) t e ->
    case (if n /= 0 then t else e) of
      ValConst (ConstInt ty k) -> record ty k
      _ -> (i, env, False)
  ICondBr (ValConst (ConstInt _ n)) t e ->
    (IBr (if n /= 0 then t else e), env, True)
  -- A conditional branch with identical targets is unconditional.
  ICondBr _ t e
    | t == e -> (IBr t, env, True)
  ISwitch _ (ValConst (ConstInt _ n)) dflt cases ->
    (IBr (switchTarget n dflt cases), env, True)
  -- A switch with no cases always takes the default.
  ISwitch _ _ dflt [] ->
    (IBr dflt, env, True)
  _ -> (i, env, False)
  where
    record :: LlvmType -> Integer
           -> (LlvmInst, Map Int (LlvmType, Integer), Bool)
    record ty r
      | producesResult i =
          let envNext = Map.insert rid (ty, r) env
          in (i, envNext, Map.lookup rid env /= Just (ty, r))
      | otherwise = (i, env, False)

-- | Largest integer width the constant folder reasons about. Real
-- lanes emit at most 128-bit integers; widths past this bound are
-- malformed input (or adversary plants) whose @2 ^ w@ denominators
-- would exhaust memory. Such instructions are left unfolded for the
-- linter instead of folded (see Note [W194-08 Fail-Closed Opt
-- Boundaries]).
maxFoldWidth :: Int
maxFoldWidth = 65536

-- | Fold one integer binary operation, modular by width @w@. Shift
-- amounts at or above the width are poison in LLVM and never folded;
-- division\/remainder by zero is poison and never folded, and @sdiv
-- INT_MIN, -1@ overflows (poison) and is never folded; every other
-- constant quotient\/remainder matches the backend bit for bit
-- (Haskell 'quot' truncates toward zero like LLVM @sdiv@, and 'rem'
-- takes the dividend's sign like LLVM @srem@).
foldBinop :: Binop -> Int -> Integer -> Integer -> Maybe Integer
foldBinop op w a b
  | w < 1 || w > maxFoldWidth = Nothing
  | otherwise = case op of
      BAdd -> Just ((aVal + bVal) `mod` m)
      BSub -> Just ((aVal - bVal) `mod` m)
      BMul -> Just ((aVal * bVal) `mod` m)
      BUDiv
        | bVal /= 0 -> Just (aVal `div` bVal)
        | otherwise -> Nothing
      BSDiv
        | bVal /= 0 && not (sVal == negMin && sbVal == -1) ->
            Just ((sVal `quot` sbVal) `mod` m)
        | otherwise -> Nothing
      BURem
        | bVal /= 0 -> Just (aVal `mod` bVal)
        | otherwise -> Nothing
      BSRem
        | bVal /= 0 -> Just (((sVal `rem` sbVal) + m) `mod` m)
        | otherwise -> Nothing
      BAnd -> Just (aVal .&. bVal)
      BOr -> Just (aVal .|. bVal)
      BXor -> Just (xor aVal bVal)
      BShl
        | bVal < fromIntegral w ->
            Just ((aVal `shiftL` fromIntegral bVal) `mod` m)
        | otherwise -> Nothing
      BLShr
        | bVal < fromIntegral w -> Just (aVal `div` (2 ^ bVal))
        | otherwise -> Nothing
      BAShr
        | bVal < fromIntegral w -> Just ((sVal `div` (2 ^ bVal)) `mod` m)
        | otherwise -> Nothing
      _ -> Nothing
  where
    m :: Integer
    m = 2 ^ w
    aVal :: Integer
    aVal = a `mod` m
    bVal :: Integer
    bVal = b `mod` m
    sVal :: Integer
    sVal = if aVal >= 2 ^ (w - 1) then aVal - m else aVal
    sbVal :: Integer
    sbVal = if bVal >= 2 ^ (w - 1) then bVal - m else bVal
    negMin :: Integer
    negMin = -(2 ^ (w - 1))

-- | Fold one integer comparison over wrapped operands (unsigned
-- predicates compare wrapped values, signed predicates the sign
-- interpretation at width @w@).
-- | Fold one same-operand integer comparison. @icmp@ never traps,
-- so when both sides are the same value the predicate alone decides,
-- exactly as LLVM @instsimplify@ folds @icmp pred X, X@.
foldSameIcmp :: ICmpPred -> Maybe Integer
foldSameIcmp pr = Just (case pr of
  ICmpEq -> 1
  ICmpNe -> 0
  ICmpUgt -> 0
  ICmpUge -> 1
  ICmpUlt -> 0
  ICmpUle -> 1
  ICmpSgt -> 0
  ICmpSge -> 1
  ICmpSlt -> 0
  ICmpSle -> 1)

-- | Fold an integer width cast over a 'ConstInt': @trunc@ wraps,
-- @zext@ keeps the wrapped value, @sext@ sign-extends at the source
-- width and re-wraps at the destination width. Every other cast
-- operator over integers is left to the backend.
foldIntCast :: CastOp -> Int -> Integer -> Int -> Maybe Integer
foldIntCast op w a w2
  | w < 1 || w2 < 1 || w > maxFoldWidth || w2 > maxFoldWidth = Nothing
  | otherwise = case op of
      CTrunc -> Just ((a `mod` m) `mod` m2)
      CZExt -> Just (a `mod` m)
      CSExt -> Just (((sVal `mod` m2) + m2) `mod` m2)
      _ -> Nothing
  where
    m :: Integer
    m = 2 ^ w
    m2 :: Integer
    m2 = 2 ^ w2
    sVal :: Integer
    sVal = let v = a `mod` m in if v >= 2 ^ (w - 1) then v - m else v

foldIcmp :: ICmpPred -> Int -> Integer -> Integer -> Maybe Integer
foldIcmp pr w a b
  | w < 1 || w > maxFoldWidth = Nothing
  | otherwise = Just (if test then 1 else 0)
  where
    m :: Integer
    m = 2 ^ w
    ua :: Integer
    ua = a `mod` m
    ub :: Integer
    ub = b `mod` m
    sa :: Integer
    sa = if ua >= 2 ^ (w - 1) then ua - m else ua
    sb :: Integer
    sb = if ub >= 2 ^ (w - 1) then ub - m else ub
    test :: Bool
    test = case pr of
      ICmpEq -> ua == ub
      ICmpNe -> ua /= ub
      ICmpUgt -> ua > ub
      ICmpUge -> ua >= ub
      ICmpUlt -> ua < ub
      ICmpUle -> ua <= ub
      ICmpSgt -> sa > sb
      ICmpSge -> sa >= sb
      ICmpSlt -> sa < sb
      ICmpSle -> sa <= sb

-- | Resolve a constant @switch@ scrutinee to its taken label.
switchTarget :: Integer -> String -> [(LlvmConst, String)] -> String
switchTarget _ dflt [] = dflt
switchTarget n dflt ((ConstInt _ k, lab) : rest)
  | n == k = lab
  | otherwise = switchTarget n dflt rest
switchTarget n dflt (_ : rest) = switchTarget n dflt rest

-- | Re-split a flat instruction list into the block shapes it came
-- from (lengths always agree by construction). Linear: one 'splitAt'
-- per block instead of a 'take' plus 'drop' traversal each.
splitBlocks :: [LlvmBlock] -> [LlvmInst] -> [LlvmBlock]
splitBlocks [] _ = []
splitBlocks (blk : rest) insts =
  blk { blockInsts = here } : splitBlocks rest remaining
  where
    (here, remaining) = splitAt (length (blockInsts blk)) insts

-- ---------------------------------------------------------------------------
-- * Trivial dead-code elimination
-- ---------------------------------------------------------------------------

-- | Drop unused pure SSA instructions to a fixpoint and renumber 'ValTmp'
-- references across each function after removal. Calls, loads, stores,
-- atomics and terminators are never removed; an unused @alloca@ with a
-- constant (static) count is dead stack no observer can reach and is
-- dropped, while a dynamic-count @alloca@ is kept as a runtime effect.
bcTrivialDce :: LlvmModule -> (LlvmModule, Int)
bcTrivialDce m = (m { modFuncs = fns }, total)
  where
    results :: [(LlvmFunc, Int)]
    results = map dceFunc (modFuncs m)
    fns :: [LlvmFunc]
    fns = map fst results
    total :: Int
    total = sum (map snd results)

-- | Eliminate dead pure instructions in one function.
dceFunc :: LlvmFunc -> (LlvmFunc, Int)
dceFunc f = case funBody f of
  Nothing -> (f, 0)
  Just blocks ->
    let (blocksNext, n) = dceFix blocks 0
    in (f { funBody = Just blocksNext }, n)

-- | Fixpoint driver: each round drops every unused pure producer, then
-- renumbers; strictly fewer producers remain afterwards, so this
-- terminates without fuel.
dceFix :: [LlvmBlock] -> Int -> ([LlvmBlock], Int)
dceFix blocks acc =
  let flat = concatMap blockInsts blocks
      (_, ridOf, _) = layoutFunc blocks
      used :: Map Int Int
      used = Map.fromListWith (+)
        [(k, 1 :: Int) | i <- flat, k <- tmpUsesOf i]
      drops :: Set Int
      drops = Set.fromList
        -- See Note [Total Indexing] and Note [B3 linear inst map]:
        -- one zipped pass pairs positions with instructions
        -- directly instead of resolving every position with an O(i)
        -- 'indexList' scan.
        [ rid
        | (fi, inst) <- zip [0 ..] flat
        , Just rid <- [Map.lookup fi ridOf]
        , Map.findWithDefault 0 rid used == 0
        , producesResult inst
        , not (isEffectInst inst) || isDeadAlloca inst
        ]
  in if Set.null drops
       then (blocks, acc)
       else dceFix (rebuildDrop blocks drops) (acc + Set.size drops)

-- | True for an unused @alloca@ that dead-code elimination may drop:
-- a static (constant) element count reserves a fixed frame no observer
-- can reach, exactly what LLVM @die@ removes. A dynamic count stays an
-- effect (kept by 'isEffectInst').
isDeadAlloca :: LlvmInst -> Bool
isDeadAlloca i = case i of
  IAlloca _ (ValConst (ConstInt _ _)) _ -> True
  _ -> False

-- | True for instructions with observable effects (or control flow)
-- that dead-code elimination must never drop.
isEffectInst :: LlvmInst -> Bool
isEffectInst i = case i of
  -- Every effectful instruction enumerates 'True'; every pure
  -- instruction is an explicit 'False' (no wildcard) so a future
  -- 'LlvmInst' constructor fails the '-Wall -Werror' gate until it is
  -- classified here. Missing an effectful constructor would let DCE
  -- drop it, so this list must stay exhaustive.
  ICall _ _ _ _ _ _ -> True
  ILoad _ _ _ _ -> True
  ILoadAtomic _ _ _ _ _ -> True
  IStore _ _ _ _ -> True
  IStoreAtomic _ _ _ _ _ -> True
  ICmpXchg _ _ _ _ _ _ _ _ -> True
  IAtomicRMW _ _ _ _ _ _ _ -> True
  IFence _ _ -> True
  IAlloca _ _ _ -> True
  IRet _ -> True
  IBr _ -> True
  ICondBr _ _ _ -> True
  ISwitch _ _ _ _ -> True
  IUnreachable -> True
  IBinop {} -> False
  IFNeg {} -> False
  ICast {} -> False
  ICmp {} -> False
  FCmp {} -> False
  ISelect {} -> False
  IGetElementPtr {} -> False
  IPhi {} -> False
  IExtractValue {} -> False
  IInsertValue {} -> False
  IExtractElement {} -> False
  IInsertElement {} -> False
  IShuffleVector {} -> False

-- ---------------------------------------------------------------------------
-- * GOT devirtualization
-- ---------------------------------------------------------------------------

-- | Rewrite GOT-indirect calls with constant indices into direct
-- 'ValGlobal' calls. Two shapes are recognized. First, the emitter's
-- in-function dispatch sequence: @getelementptr@ into a constant array
-- global holding 'ConstGlobalAddr' entries, a (non-volatile) load of
-- the selected slot, and an indirect call through the loaded pointer;
-- the orphaned @getelementptr@\/load pair is dropped internally.
-- Second, single-block dispatch trampolines (such as @dispatch_got@ in
-- the GOT info-table demo module, in both emitted and thawed form)
-- that index the GOT by one @ValArg@ and indirectly call the loaded
-- slot while forwarding the remaining arguments: every call site
-- passing a constant index is retargeted to the resolved entry with
-- the index argument dropped, and a trampoline left with no uses is
-- dropped (internal linkage only). Every rewrite fires only when the
-- array maps the constant index to a module function whose 'TyFun'
-- and 'CallConv' match the call; the GOT global itself is always kept.
bcGotDevirt :: LlvmModule -> (LlvmModule, Int)
bcGotDevirt m = (mFinal, intraTotal + trampTotal)
  where
    gotInits :: Map String [LlvmConst]
    gotInits =
      Map.fromList (mapMaybe arrInit (modGlobals m))
    fnMap :: Map String LlvmFunc
    fnMap = Map.fromList [(funName f, f) | f <- modFuncs m]
    intraResults :: [(LlvmFunc, Int)]
    intraResults = map (devirtFunc gotInits fnMap) (modFuncs m)
    mIntra :: LlvmModule
    mIntra = m { modFuncs = map fst intraResults }
    intraTotal :: Int
    intraTotal = sum (map snd intraResults)
    (mFinal, trampTotal) = devirtTrampolines gotInits mIntra

-- | Array-global initializers eligible as dispatch tables.
arrInit :: LlvmGlobal -> Maybe (String, [LlvmConst])
arrInit g = case globInit g of
  Just (ConstArray cs) -> Just (globName g, cs)
  _ -> Nothing

-- | Resolve a GOT slot to its devirtualization target: the indexed
-- entry must be a 'ConstGlobalAddr' naming a module function whose
-- 'TyFun' and 'CallConv' match the call. The match is over semantic
-- fields only (no alignment, attribute, or linkage conditions), so it
-- fires identically on emitted and thawed modules.
resolveGotSlot :: Map String [LlvmConst] -> Map String LlvmFunc
               -> String -> Integer -> CallConv -> LlvmType -> Maybe String
resolveGotSlot gots fns got k cc fty = case Map.lookup got gots of
  -- See Note [W194-08 Fail-Closed Opt Boundaries]: the slot index
  -- arrives as an 'Integer' (constant-folded 'ConstInt' payloads are
  -- unbounded) while 'indexList' takes an 'Int', so a gigantic index
  -- would wrap around 'fromIntegral' and resolve to the WRONG slot --
  -- silently retargeting the call when prototypes happen to agree.
  -- The bounds check below stays in the 'Integer' domain (one table
  -- walk, the same complexity class as the lookup itself), refusing
  -- negatives and overruns before any conversion.
  Just cs
    | k >= 0 && k < fromIntegral (length cs) ->
        case indexList cs (fromIntegral k) of
          Just (ConstGlobalAddr t) -> case Map.lookup t fns of
            Just target
              | funCallConv target == cc
              , fty == TyFun (funRetType target)
                             (map fst (funParams target))
                             False -> Just t
            _ -> Nothing
          _ -> Nothing
    | otherwise -> Nothing
  Nothing -> Nothing

-- | True for opaque pointer types.
isPtrTy :: LlvmType -> Bool
isPtrTy TyPtr = True
isPtrTy (TyPtrAddr _) = True
-- Every other type is explicitly not a pointer (no wildcard) so a
-- future 'LlvmType' constructor fails the '-Wall -Werror' gate until
-- it is classified here.
isPtrTy TyVoid = False
isPtrTy (TyInt _) = False
isPtrTy TyFloat = False
isPtrTy TyDouble = False
isPtrTy (TyArray _ _) = False
isPtrTy (TyVector _ _) = False
isPtrTy (TyStruct _ _) = False
isPtrTy (TyFun _ _ _) = False
isPtrTy TyLabel = False
isPtrTy TyMetadata = False

-- | Devirtualize the indirect calls of one function.
devirtFunc :: Map String [LlvmConst] -> Map String LlvmFunc
           -> LlvmFunc -> (LlvmFunc, Int)
devirtFunc gots fns f = case funBody f of
  Nothing -> (f, 0)
  Just blocks
    | n == 0 -> (f, 0)
    | otherwise ->
        let final = dropDeadPairs (splitBlocks blocks flatNext) pairs
        in (f { funBody = Just final }, n)
    where
      flat :: [LlvmInst]
      flat = concatMap blockInsts blocks
      (_, ridOf, _) = layoutFunc blocks
      imap :: Map Int LlvmInst
      imap = instMapOf flat ridOf
      rewritten :: [(LlvmInst, Maybe (Int, Int))]
      rewritten = map (rewriteCall imap) flat
      flatNext :: [LlvmInst]
      flatNext = map fst rewritten
      pairs :: [(Int, Int)]
      pairs = [p | (_, Just p) <- rewritten]
      n :: Int
      n = length pairs
      -- | Rewrite one indirect call fed by a constant GOT slot into a
      -- direct call, reporting the consumed @(load, gep)@ result pair.
      rewriteCall :: Map Int LlvmInst -> LlvmInst
                  -> (LlvmInst, Maybe (Int, Int))
      rewriteCall im inst = case inst of
        ICall tk cc fty (ValTmp l) args attrs ->
          case resolveTarget im cc fty l of
            Just (target, gep) ->
              (ICall tk cc fty (ValGlobal target) args attrs, Just (l, gep))
            Nothing -> (inst, Nothing)
        _ -> (inst, Nothing)
      -- | Resolve a loaded pointer back to its dispatch-table target:
      -- non-volatile pointer load of a @getelementptr@ into a constant
      -- array global at a constant final index, where the indexed
      -- entry names a module function with matching type\/convention.
      resolveTarget :: Map Int LlvmInst -> CallConv -> LlvmType -> Int
                    -> Maybe (String, Int)
      resolveTarget im cc fty l = case Map.lookup l im of
        Just (ILoad lty (ValTmp g) _ False)
          | isPtrTy lty -> case Map.lookup g im of
              Just (IGetElementPtr _ (TyArray _ et) (ValGlobal got) idxs)
                | isPtrTy et -> case constIdx idxs of
                    Just k -> checkEntry got k g
                    Nothing -> Nothing
                | otherwise -> Nothing
              _ -> Nothing
          | otherwise -> Nothing
        _ -> Nothing
        where
          checkEntry :: String -> Integer -> Int -> Maybe (String, Int)
          checkEntry got k gep = case resolveGotSlot gots fns got k cc fty of
            Just t -> Just (t, gep)
            Nothing -> Nothing
      -- | Drop the consumed @getelementptr@\/load pairs that the
      -- rewrite orphaned (a pair survives when still used elsewhere).
      -- The GOT global itself is never touched.
      dropDeadPairs :: [LlvmBlock] -> [(Int, Int)] -> [LlvmBlock]
      dropDeadPairs blks prs
        | Set.null drops = blks
        | otherwise = rebuildDrop blks drops
        where
          flatHere :: [LlvmInst]
          flatHere = concatMap blockInsts blks
          (_, ridHere, _) = layoutFunc blks
          imapHere :: Map Int LlvmInst
          imapHere = instMapOf flatHere ridHere
          useCounts :: Map Int Int
          useCounts = Map.fromListWith (+)
            [(k, 1 :: Int) | i <- flatHere, k <- tmpUsesOf i]
          loads :: [Int]
          loads = [l | (l, _) <- prs]
          geps :: [Int]
          geps = [g | (_, g) <- prs]
          isDeadLoad :: Int -> Bool
          isDeadLoad l = case Map.lookup l imapHere of
            Just (ILoad _ _ _ False) ->
              Map.findWithDefault 0 l useCounts == 0
            _ -> False
          deadLoadSet :: Set Int
          deadLoadSet =
            Set.fromList [l | l <- loads, isDeadLoad l]
          prodUsers :: Map Int [Int]
          prodUsers = Map.fromListWith (++)
            -- See Note [Total Indexing] and Note [B3 linear inst
            -- map]: one zipped pass pairs producer positions with
            -- their instructions directly (each merged list is a
            -- singleton, so every merge is O(1)).
            [ (k, [urid])
            | (fi, inst) <- zip [0 ..] flatHere
            , Just urid <- [Map.lookup fi ridHere]
            , k <- tmpUsesOf inst
            ]
          nonProdUse :: Set Int
          nonProdUse = Set.fromList
            -- One zipped pass over non-producer positions instead of
            -- an 'indexList' scan per position (see Note [B3 linear
            -- inst map]).
            [ k
            | (fi, inst) <- zip [0 ..] flatHere
            , Nothing <- [Map.lookup fi ridHere]
            , k <- tmpUsesOf inst
            ]
          deadGeps :: [Int]
          deadGeps =
            [ g
            | g <- geps
            , not (Set.member g nonProdUse)
            , all (`Set.member` deadLoadSet)
                    (Map.findWithDefault [] g prodUsers)
            ]
          drops :: Set Int
          drops = Set.fromList (Set.toList deadLoadSet ++ deadGeps)

-- ---------------------------------------------------------------------------
-- * GOT dispatch trampolines
-- ---------------------------------------------------------------------------

-- | A GOT dispatch trampoline: an internal single-block function whose
-- body is exactly a @getelementptr@ into a constant GOT array at
-- @[0, %arg]@, a non-volatile pointer load of the selected slot, an
-- indirect call forwarding every other argument, and a return of the
-- call result.
data Trampoline = Trampoline
  { trampName :: !String
  , trampGot :: !String
  , trampIdxArg :: !Int
  , trampCC :: !CallConv
  , trampFunTy :: !LlvmType
  }

-- | Recognize a dispatch trampoline. Only internal-linkage single-block
-- bodies with the exact four-instruction shape qualify; anything else
-- (including multi-block dispatchers) is left to the constant-slot
-- pass or untouched.
findTrampoline :: Map String [LlvmConst] -> LlvmFunc -> Maybe Trampoline
findTrampoline gots f = case funBody f of
  Just [blk] -> case blockInsts blk of
    [gep, ld, call, ret] -> matchTramp blk gep ld call ret
    _ -> Nothing
  _ -> Nothing
  where
    params :: [(LlvmType, [LlvmAttr])]
    params = funParams f
    np :: Int
    np = length params
    isZero :: LlvmValue -> Bool
    isZero (ValConst (ConstInt _ 0)) = True
    isZero _ = False
    matchTramp :: LlvmBlock -> LlvmInst -> LlvmInst -> LlvmInst -> LlvmInst
               -> Maybe Trampoline
    matchTramp blk gep ld call ret
      | IGetElementPtr _ (TyArray _ et) (ValGlobal got) idxs <- gep
      , ILoad lty (ValTmp g) _ False <- ld
      , ICall _ cc fty@(TyFun tret tps False) (ValTmp l) callArgs _ <- call
      , IRet (Just (rt, ValTmp c)) <- ret
      , isPtrTy et
      , isPtrTy lty
      , Map.member got gots
      -- See Note [Total Indexing]: the single total split below
      -- replaces the old @not (null idxs)@ guard plus 'Prelude.init' /
      -- 'Prelude.last'; the parameter lookup is the old two-sided
      -- bounds guard in total form.
      , Just (iniIdxs, ValArg a) <- snocView idxs
      , all isZero iniIdxs
      , Just (TyInt _, _) <- indexList params a
      , Just g == Map.lookup 0 ridOf
      , Just l == Map.lookup 1 ridOf
      , Just c == Map.lookup 2 ridOf
      , Map.notMember 3 ridOf
      , cc == funCallConv f
      , tret == funRetType f
      , rt == funRetType f
      , tps == [pt | (j, (pt, _)) <- zip [0 ..] params, j /= a]
      , callArgs == [ValArg j | j <- [0 .. np - 1], j /= a]
      = Just (Trampoline (funName f) got a cc fty)
      | otherwise = Nothing
      where
        (_, ridOf, _) = layoutFunc [blk]

-- | Rewrite constant-index calls through GOT trampolines into direct
-- calls and drop trampolines left with no uses (internal linkage
-- only). Call-site rewriting is in place — no instruction is added or
-- removed, so 'ValTmp' numbering is untouched — and retargeted calls
-- name the target directly, introducing zero casts.
devirtTrampolines :: Map String [LlvmConst] -> LlvmModule -> (LlvmModule, Int)
devirtTrampolines gots m =
  (m { modFuncs = fnsFinal }, bypassTotal + Set.size dropped)
  where
    fns0 :: [LlvmFunc]
    fns0 = modFuncs m
    fnMap :: Map String LlvmFunc
    fnMap = Map.fromList [(funName f, f) | f <- fns0]
    tramps :: Map String Trampoline
    tramps = Map.fromList
      [(funName f, t) | f <- fns0, Just t <- [findTrampoline gots f]]
    bypassed :: [(LlvmFunc, Int)]
    bypassed = map (bypassFunc gots fnMap tramps) fns0
    fns1 :: [LlvmFunc]
    fns1 = map fst bypassed
    bypassTotal :: Int
    bypassTotal = sum (map snd bypassed)
    uses :: Map String Int
    uses = Map.fromListWith (+)
      ([(r, 1) | f <- fns1, r <- refsInFunc f]
        ++ [(r, 1) | g <- modGlobals m, r <- refsInGlobal g]
        ++ [(aliasTarget a, 1) | a <- modAliases m])
    dropped :: Set String
    dropped = Set.fromList
      [ trampName t
      | t <- Map.elems tramps
      , Map.findWithDefault 0 (trampName t) uses == 0
      ]
    fnsFinal :: [LlvmFunc]
    fnsFinal = [f | f <- fns1, not (Set.member (funName f) dropped)]

-- | Rewrite constant-index calls through known trampolines into direct
-- calls, dropping the index argument. A site fires only when it calls
-- the trampoline at the trampoline's own prototype and its index
-- argument is a constant resolving to a prototype-matching entry.
bypassFunc :: Map String [LlvmConst] -> Map String LlvmFunc
           -> Map String Trampoline -> LlvmFunc -> (LlvmFunc, Int)
bypassFunc gots fns tramps f = case funBody f of
  Nothing -> (f, 0)
  Just blocks ->
    let flat = concatMap blockInsts blocks
        rewritten = map rewriteCall flat
        n = length [() | (_, True) <- rewritten]
    in (f { funBody = Just (splitBlocks blocks (map fst rewritten)) }, n)
  where
    rewriteCall :: LlvmInst -> (LlvmInst, Bool)
    rewriteCall inst = case inst of
      ICall tk cc ftyc (ValGlobal callee) cargs cattrs ->
        case Map.lookup callee tramps of
          Just t
            | Just tf <- Map.lookup callee fns
            , cc == trampCC t
            , ftyc == TyFun (funRetType tf) (map fst (funParams tf)) False
            -- See Note [Total Indexing]: two-sided total lookup; the
            -- old guard only checked the upper bound, so a negative
            -- index argument would have thrown instead of refusing
            -- the rewrite.
            , trampIdxArg t >= 0
            , trampIdxArg t < length cargs
            , Just (ValConst (ConstInt _ k)) <-
                indexList cargs (trampIdxArg t)
            , Just target <- resolveGotSlot gots fns (trampGot t) k
                                (trampCC t) (trampFunTy t)
            , Just targetF <- Map.lookup target fns
            -- Fail closed on convention drift: the retarget must keep
            -- the call-site convention (tail kind and call attributes
            -- travel unchanged below), never silently switch it to the
            -- target's. Reachable inputs always agree here (both match
            -- the trampoline), so this only refuses future shapes.
            , funCallConv targetF == cc
            , let kept =
                    [v | (j, v) <- zip [0 ..] cargs, j /= trampIdxArg t]
            , length kept == length (funParams targetF) ->
                ( ICall tk cc
                    (TyFun (funRetType targetF)
                           (map fst (funParams targetF)) False)
                    (ValGlobal target) kept cattrs
                , True
                )
          _ -> (inst, False)
      _ -> (inst, False)

-- | The constant final index of a @getelementptr@ index list, if any.
constIdx :: [LlvmValue] -> Maybe Integer
-- See Note [Total Indexing]: the empty list and the trailing-element
-- match collapse into one total lookup.
constIdx idxs = case lastMay idxs of
  Just (ValConst (ConstInt _ k)) -> Just k
  _ -> Nothing

-- ---------------------------------------------------------------------------
-- * Dead symbol elimination
-- ---------------------------------------------------------------------------

-- | Drop unreachable 'LInternal'\/'LPrivate' functions and unreferenced
-- internal globals. Roots are @main@, @__ghc_entry_got@,
-- @__ghc_info_table@, every 'LExternal' symbol, and the transitive
-- closure over 'ValGlobal'\/'ConstGlobalAddr' references (including
-- alias targets, prefix data, and @switch@ keys). Only internal-linkage
-- symbols are ever dropped, so remaining references always resolve.
bcDeadSymbolElim :: LlvmModule -> (LlvmModule, Int)
bcDeadSymbolElim m = (m { modFuncs = fns, modGlobals = globs }, dropped)
  where
    funcMap :: Map String LlvmFunc
    funcMap = Map.fromList [(funName f, f) | f <- modFuncs m]
    globMap :: Map String LlvmGlobal
    globMap = Map.fromList [(globName g, g) | g <- modGlobals m]
    aliasMap :: Map String LlvmAlias
    aliasMap = Map.fromList [(aliasName a, a) | a <- modAliases m]
    seeds :: Set String
    seeds = Set.fromList
      (["main", "__ghc_entry_got", "__ghc_info_table"]
        ++ [funName f | f <- modFuncs m, funLinkage f == LExternal]
        ++ [globName g | g <- modGlobals m, globLinkage g == LExternal]
        ++ [aliasName a | a <- modAliases m, aliasLinkage a == LExternal])
    kept :: Set String
    kept = closure funcMap globMap aliasMap seeds
    droppableFunc :: LlvmFunc -> Bool
    droppableFunc f =
      (funLinkage f == LInternal || funLinkage f == LPrivate)
        && not (Set.member (funName f) kept)
    droppableGlob :: LlvmGlobal -> Bool
    droppableGlob g =
      (globLinkage g == LInternal || globLinkage g == LPrivate)
        && not (Set.member (globName g) kept)
    fns :: [LlvmFunc]
    fns = [f | f <- modFuncs m, not (droppableFunc f)]
    globs :: [LlvmGlobal]
    globs = [g | g <- modGlobals m, not (droppableGlob g)]
    dropped :: Int
    dropped =
      length (modFuncs m) - length fns + length (modGlobals m) - length globs

-- Note [B3 LLVM Core Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The core bitcode lane (AST, writer, reader, optimizer, linter,
-- sexp, Cmm and Mstg drivers) processes whole modules, so naive
-- list appends (@xs ++ fresh@, @xs ++ [x]@) cost O(n^2) total and
-- naive membership scans ('elem', 'notElem', association-list
-- 'lookup', 'length'-then-'drop') cost O(n) per use. The
-- discipline below keeps whole-module processing linear
-- (logarithmic only inside 'Map'/'Set' operations) with output
-- bytes bit-identical to the naive formulation:
--
-- * Reachability worklists ('closure' here) are stacks: fresh
--   references are prepended (@fresh ++ xs@, walking only the fresh
--   fringe) instead of appended (@xs ++ fresh@, re-walking the
--   whole pending list per pop, quadratic in the reachable-symbol
--   count). The result is a 'Set', so consumption order is
--   irrelevant.
-- * Repeatedly probed singletons ('nurseryGlobals' in
--   'MstgLlvmMultiLink', the 'visiting' path in
--   'LlvmBitcodeWriter.funcTmpTypes', per-block predecessor lists
--   in 'validatePhis') keep strict 'Set' indexes for O(log n)
--   membership tests instead of O(n) 'elem'/'notElem' scans.
-- * Decimal/integer rendering ('BitcodeSexpr.renderInt') and
--   summaries ('CmmLlvmToBitcode.bitcodeSummary') are 'ShowS'
--   difference lists (right-nested composition, no intermediate
--   strings) instead of left-nested @(++)@ chains.
-- * Abbreviation array splicing
--   ('LlvmBitcodeReader.runOps') prepends in one strict left fold
--   instead of allocating a reversed intermediate copy per array
--   operand; option-prefix parsing ('MstgLlvmDriver') matches with
--   'stripPrefix' (single pass) instead of
--   'length'-then-'drop' plus a double 'reverse'.
--
-- | Transitive reference closure over functions, globals, and aliases.
--
-- See Note [B3 LLVM Core Perf]: the worklist is a stack, so fresh
-- references are prepended; the result is a 'Set', hence order is
-- irrelevant.
closure :: Map String LlvmFunc -> Map String LlvmGlobal
        -> Map String LlvmAlias -> Set String -> Set String
closure funcs globs aliases seeds = go seeds (Set.toList seeds)
  where
    go :: Set String -> [String] -> Set String
    go kept [] = kept
    go kept (x : xs) =
      let fresh = [r | r <- refsOf x, not (Set.member r kept)]
      in go (Set.union kept (Set.fromList fresh)) (fresh ++ xs)
    refsOf :: String -> [String]
    refsOf x = case Map.lookup x funcs of
      Just f -> refsInFunc f
      Nothing -> case Map.lookup x globs of
        Just g -> refsInGlobal g
        Nothing -> case Map.lookup x aliases of
          Just a -> [aliasTarget a]
          Nothing -> []

-- | Every symbol referenced by a function: prefix data plus all body
-- operands (including call callees and @switch@ case constants, which
-- carry 'LlvmConst' rather than 'LlvmValue').
refsInFunc :: LlvmFunc -> [String]
refsInFunc f = preRefs ++ bodyRefs
  where
    preRefs :: [String]
    preRefs = case funPrefixData f of
      Just (_, c) -> refsInConst c
      Nothing -> []
    bodyRefs :: [String]
    bodyRefs = case funBody f of
      Nothing -> []
      Just blocks ->
        [ r
        | blk <- blocks
        , i <- blockInsts blk
        , v <- operandsOf i
        , r <- refsInVal v
        ]
          ++ [ r
             | blk <- blocks
             , ISwitch _ _ _ cases <- blockInsts blk
             , c <- map fst cases
             , r <- refsInConst c
             ]

-- | Symbols referenced by a global initializer.
refsInGlobal :: LlvmGlobal -> [String]
refsInGlobal g = case globInit g of
  Just c -> refsInConst c
  Nothing -> []

-- | Symbols referenced by one operand.
refsInVal :: LlvmValue -> [String]
refsInVal v = case v of
  -- Only globals and constants reference symbols (no wildcard) so a
  -- future 'LlvmValue' constructor fails the '-Wall -Werror' gate
  -- until it is classified here.
  ValGlobal g -> [g]
  ValConst c -> refsInConst c
  ValConstTy _ c -> refsInConst c
  ValArg _ -> []
  ValTmp _ -> []

-- | Global names addressed anywhere inside a constant.
refsInConst :: LlvmConst -> [String]
refsInConst c = case c of
  ConstGlobalAddr g -> [g]
  ConstArray cs -> concatMap refsInConst cs
  ConstVector cs -> concatMap refsInConst cs
  ConstStruct cs -> concatMap refsInConst cs
  ConstBitCast _ x -> refsInConst x
  ConstPtrToInt _ x -> refsInConst x
  ConstIntToPtr _ x -> refsInConst x
  ConstTrunc _ x -> refsInConst x
  ConstGep _ _ b idxs -> refsInConst b ++ concatMap refsInConst idxs
  ConstAdd a b -> refsInConst a ++ refsInConst b
  ConstSub a b -> refsInConst a ++ refsInConst b
  -- Leaf constants reference no symbols (no wildcard) so a future
  -- 'LlvmConst' constructor fails the '-Wall -Werror' gate until it is
  -- classified here.
  ConstInt {} -> []
  ConstFloat {} -> []
  ConstDouble {} -> []
  ConstNull -> []
  ConstUndef -> []
  ConstPoison -> []
  ConstZeroInit -> []
  ConstCString {} -> []
  ConstDataArray {} -> []

-- ---------------------------------------------------------------------------
-- * Canonical cleanup (B3)
-- ---------------------------------------------------------------------------

-- | Fold identity @getelementptr@s, redundant @phi@s and redundant
-- @select@s to a fixpoint, then sweep orphaned pure producers with
-- 'bcTrivialDce'. Returns the rewritten module plus the total
-- folded-plus-dropped count.
--
-- Every fold replaces the result by a value that dominates every use
-- (an operand of the folded instruction, or a constant\/argument\/
-- global that dominates everywhere), so definition dominance is
-- preserved:
--
-- * an identity @getelementptr@ (every index a constant zero,
--   including the empty index list) forwards the base pointer: under
--   opaque pointers the address is unchanged;
-- * a single-arm @phi@ forwards its arm: the sole predecessor
--   dominates the @phi@ block and the arm is valid at the end of
--   that predecessor, so the arm dominates every use the @phi@
--   result dominates;
-- * a same-value @phi@ over non-SSA values forwards that value;
-- * an identical-arm @select@ forwards the shared arm;
-- * an identity @bitcast@ over a syntactically typed constant
--   forwards the constant (W284).
--
-- Malformed input (use-before-definition cycles) resolves
-- fuel-bounded and never hangs; such input stays malformed (the
-- linter, not this pass, reports it).
bcCanonicalClean :: LlvmModule -> (LlvmModule, Int)
bcCanonicalClean m = (m { modFuncs = fns }, total)
  where
    results :: [(LlvmFunc, Int)]
    results = map canonFunc (modFuncs m)
    fns :: [LlvmFunc]
    fns = map fst results
    total :: Int
    total = sum (map snd results)

-- | Canonical cleanup for one function.
canonFunc :: LlvmFunc -> (LlvmFunc, Int)
canonFunc f = case funBody f of
  Nothing -> (f, 0)
  Just blocks ->
    let (cleanBlocks, nFold) = canonFix blocks
        (finalBlocks, nDce) = dceFix cleanBlocks 0
    in (f { funBody = Just finalBlocks }, nFold + nDce)

-- | Fixpoint driver: every round with a non-empty fold map drops at
-- least one result-producing instruction, so this terminates without
-- fuel.
canonFix :: [LlvmBlock] -> ([LlvmBlock], Int)
canonFix blocks = go blocks 0
  where
    go :: [LlvmBlock] -> Int -> ([LlvmBlock], Int)
    go blks acc =
      let flat = concatMap blockInsts blks
          (_, ridOf, _) = layoutFunc blks
          fm = foldCanon flat ridOf
      in if Map.null fm
           then (blks, acc)
           else go (rebuildCanon blks fm) (acc + Map.size fm)

-- | One sweep: resolve operands through the in-progress fold map and
-- record result indices that forward to another value. Self-loops
-- (a @phi@ forwarding its own result) are never recorded.
foldCanon :: [LlvmInst] -> Map Int Int -> Map Int LlvmValue
foldCanon flat ridOf = go Map.empty (zip [0 ..] flat)
  where
    go :: Map Int LlvmValue -> [(Int, LlvmInst)] -> Map Int LlvmValue
    go fm [] = fm
    go fm ((fi, inst) : rest) = case Map.lookup fi ridOf of
      Just rid -> case foldRule (substInst (resolve fm) inst) of
        Just rep
          | rep /= ValTmp rid -> go (Map.insert rid rep fm) rest
        _ -> go fm rest
      Nothing -> go fm rest
    -- | Resolve a value through the fold map (transitively,
    -- fuel-bounded so malformed cycles terminate).
    resolve :: Map Int LlvmValue -> LlvmValue -> LlvmValue
    resolve fm = walk (Map.size fm + 1)
      where
        walk :: Int -> LlvmValue -> LlvmValue
        walk 0 v = v
        walk fuel v = case v of
          ValTmp k -> case Map.lookup k fm of
            Just v'
              | v' /= v -> walk (fuel - 1) v'
            _ -> v
          _ -> v
    -- | Fold one (already substituted) instruction to its
    -- replacement value.
    foldRule :: LlvmInst -> Maybe LlvmValue
    foldRule inst = case inst of
      -- An all-zero index list addresses the base itself.
      IGetElementPtr _ _ base idxs
        | all isZero idxs -> Just base
      -- A single incoming edge carries its arm value to every use.
      IPhi _ [(v, _)] -> Just v
      -- The same always-available value on every edge.
      IPhi _ ((v0, _) : rest)
        | all (\(v, _) -> v == v0) rest
        , not (isTmp v0) -> Just v0
      -- Both arms are the same operand.
      ISelect _ _ t e
        | t == e -> Just t
      -- W282: an opaque-pointer identity @bitcast@ over a syntactically
      -- pointer source (a global address, a global-address constant,
      -- or an already-@ptr@-typed constant) forwards its source. Any
      -- other destination (address-space change, integer) survives.
      ICast CBitCast v TyPtr
        | isOpaquePtrSrc v -> Just v
      -- W284: an identity @bitcast@ over a syntactically typed
      -- constant (integer constant at the destination width, or an
      -- explicitly typed constant at the destination type) forwards
      -- the constant: the cast changes no bits and no type.
      ICast CBitCast v@(ValConst (ConstInt (TyInt w) _)) dt
        | dt == TyInt w -> Just v
      ICast CBitCast v@(ValConstTy sty _) dt
        | sty == dt -> Just v
      _ -> Nothing
    isZero :: LlvmValue -> Bool
    isZero v = case v of
      -- Only constant-zero indices count (no wildcard) so a future
      -- 'LlvmValue' constructor fails the '-Wall -Werror' gate until
      -- it is classified here.
      ValConst (ConstInt _ 0) -> True
      ValConst _ -> False
      -- W282: typed integer nulls are zero indices too (emitters spell
      -- the struct step this way); a pointer-typed null is malformed
      -- here and never counts.
      ValConstTy (TyInt _) ConstNull -> True
      ValConstTy (TyInt _) ConstZeroInit -> True
      ValConstTy _ _ -> False
      ValArg _ -> False
      ValTmp _ -> False
      ValGlobal _ -> False
    -- | Syntactically-pointer sources for the W282 identity-bitcast
    -- fold; every other 'LlvmValue' constructor is explicitly not one.
    isOpaquePtrSrc :: LlvmValue -> Bool
    isOpaquePtrSrc v = case v of
      ValGlobal _ -> True
      ValConst (ConstGlobalAddr _) -> True
      ValConst _ -> False
      ValConstTy TyPtr _ -> True
      ValConstTy _ _ -> False
      ValArg _ -> False
      ValTmp _ -> False
    isTmp :: LlvmValue -> Bool
    isTmp v = case v of
      -- Only temporaries are SSA-carried (no wildcard) so a future
      -- 'LlvmValue' constructor fails the '-Wall -Werror' gate until
      -- it is classified here.
      ValTmp _ -> True
      ValConst _ -> False
      ValConstTy _ _ -> False
      ValArg _ -> False
      ValGlobal _ -> False

-- | Rebuild blocks dropping every folded result index, substituting
-- forwarded values (resolved transitively) and renumbering survivors
-- densely. Fold targets always resolve to kept values (folds only
-- point at existing operand or dominating values, never at dropped
-- ones); the stale fallback only fires on unreachable resolution
-- cycles and keeps the reference defensively rather than inventing
-- one.
rebuildCanon :: [LlvmBlock] -> Map Int LlvmValue -> [LlvmBlock]
rebuildCanon blocks fm = buildBlocks 0 blocks
  where
    (_, ridOf, _) = layoutFunc blocks
    keptRids :: [Int]
    keptRids =
      [rid | (_, rid) <- Map.toAscList ridOf, not (Map.member rid fm)]
    newRid :: Map Int Int
    newRid = Map.fromList (zip keptRids [0 ..])
    resolve :: LlvmValue -> LlvmValue
    resolve = substKept . chase (Map.size fm + 1)
    chase :: Int -> LlvmValue -> LlvmValue
    chase 0 v = v
    chase fuel v = case v of
      ValTmp k -> case Map.lookup k fm of
        Just v'
          | v' /= v -> chase (fuel - 1) v'
        _ -> v
      _ -> v
    substKept :: LlvmValue -> LlvmValue
    substKept v = case v of
      ValTmp k -> case Map.lookup k newRid of
        Just nk -> ValTmp nk
        -- Unreachable without a resolution cycle: references to
        -- dropped indices cannot exist (only forwarded producers are
        -- dropped), so keep the stale reference defensively rather
        -- than inventing one.
        Nothing -> ValTmp k
      _ -> v
    build :: LlvmInst -> LlvmInst
    -- The instruction travels with its position, so emission is one
    -- zipped pass with no per-position 'indexList' scan (see Note
    -- [B3 linear inst map]).
    build inst = substInst resolve inst
    buildBlocks :: Int -> [LlvmBlock] -> [LlvmBlock]
    buildBlocks _ [] = []
    buildBlocks start (blk : rest) =
      let len = length (blockInsts blk)
          fis = [start .. start + len - 1]
      in blk { blockInsts = [build inst
                            | (fi, inst) <- zip fis (blockInsts blk)
                            , kept fi] }
           : buildBlocks (start + len) rest
    kept :: Int -> Bool
    kept fi = case Map.lookup fi ridOf of
      Just rid -> not (Map.member rid fm)
      Nothing -> True

-- ---------------------------------------------------------------------------
-- * Shared SSA helpers
-- ---------------------------------------------------------------------------

-- | Flat layout: instruction list, flat-index to result-index
-- assignment, and per-block lengths. Numbering mirrors the writer via
-- 'producesResult'.
layoutFunc :: [LlvmBlock] -> ([LlvmInst], Map Int Int, [Int])
layoutFunc blocks = (flat, Map.fromList rids, lens)
  where
    flats :: [[LlvmInst]]
    flats = map blockInsts blocks
    flat :: [LlvmInst]
    flat = concat flats
    lens :: [Int]
    lens = map length flats
    rids :: [(Int, Int)]
    rids = goRid 0 0 flat
    goRid :: Int -> Int -> [LlvmInst] -> [(Int, Int)]
    goRid _ _ [] = []
    goRid fi rid (inst : rest)
      | producesResult inst = (fi, rid) : goRid (fi + 1) (rid + 1) rest
      | otherwise = goRid (fi + 1) rid rest

-- | All operand values of an instruction, callee included (so an
-- indirect call counts as a use of its pointer).
operandsOf :: LlvmInst -> [LlvmValue]
operandsOf i = case i of
  IBinop _ _ _ a b -> [a, b]
  IFNeg _ a -> [a]
  ICast _ a _ -> [a]
  ICmp _ _ a b -> [a, b]
  FCmp _ _ a b -> [a, b]
  ISelect _ c t e -> [c, t, e]
  IAlloca _ n _ -> [n]
  IGetElementPtr _ _ b idxs -> b : idxs
  ILoad _ p _ _ -> [p]
  IStore v p _ _ -> [v, p]
  ILoadAtomic _ p _ _ _ -> [p]
  IStoreAtomic v p _ _ _ -> [v, p]
  IFence _ _ -> []
  ICmpXchg _ p c n _ _ _ _ -> [p, c, n]
  IAtomicRMW _ p v _ _ _ _ -> [p, v]
  IPhi _ arms -> map fst arms
  IExtractValue a _ -> [a]
  IInsertValue a v _ -> [a, v]
  IExtractElement v ix -> [v, ix]
  IInsertElement v e ix -> [v, e, ix]
  IShuffleVector a b msk -> [a, b, msk]
  ICall _ _ _ c args _ -> c : args
  IRet Nothing -> []
  IRet (Just (_, v)) -> [v]
  IBr _ -> []
  ICondBr c _ _ -> [c]
  ISwitch _ c _ _ -> [c]
  IUnreachable -> []

-- | Result indices used by an instruction.
tmpUsesOf :: LlvmInst -> [Int]
tmpUsesOf i = [k | ValTmp k <- operandsOf i]

-- | Map a function over all operand values of an instruction.
substInst :: (LlvmValue -> LlvmValue) -> LlvmInst -> LlvmInst
substInst s i = case i of
  IBinop op fl ty a b -> IBinop op fl ty (s a) (s b)
  IFNeg ty a -> IFNeg ty (s a)
  ICast op a dt -> ICast op (s a) dt
  ICmp pr ty a b -> ICmp pr ty (s a) (s b)
  FCmp pr ty a b -> FCmp pr ty (s a) (s b)
  ISelect ty c t e -> ISelect ty (s c) (s t) (s e)
  IAlloca ty n al -> IAlloca ty (s n) al
  IGetElementPtr inb st b idxs -> IGetElementPtr inb st (s b) (map s idxs)
  ILoad ty p al vo -> ILoad ty (s p) al vo
  IStore v p al vo -> IStore (s v) (s p) al vo
  ILoadAtomic ty p al ord sc -> ILoadAtomic ty (s p) al ord sc
  IStoreAtomic v p al ord sc -> IStoreAtomic (s v) (s p) al ord sc
  IFence ord sc -> IFence ord sc
  ICmpXchg wk p c n s1 s2 sc al ->
    ICmpXchg wk (s p) (s c) (s n) s1 s2 sc al
  IAtomicRMW op p v ord sc vo al -> IAtomicRMW op (s p) (s v) ord sc vo al
  IPhi ty arms -> IPhi ty [(s v, bb) | (v, bb) <- arms]
  IExtractValue a idxs -> IExtractValue (s a) idxs
  IInsertValue a v idxs -> IInsertValue (s a) (s v) idxs
  IExtractElement v ix -> IExtractElement (s v) (s ix)
  IInsertElement v e ix -> IInsertElement (s v) (s e) (s ix)
  IShuffleVector a b msk -> IShuffleVector (s a) (s b) (s msk)
  ICall tk cc ft callee args attrs ->
    ICall tk cc ft (s callee) (map s args) attrs
  IRet Nothing -> IRet Nothing
  IRet (Just (ty, v)) -> IRet (Just (ty, s v))
  IBr d -> IBr d
  ICondBr c t e -> ICondBr (s c) t e
  ISwitch ty c d cases -> ISwitch ty (s c) d cases
  IUnreachable -> IUnreachable

-- | Result-index to instruction map for one flat function body.
--
-- Note [B3 linear inst map]: the old builder iterated the
-- flat-index-to-result map and resolved every position with
-- 'indexList' (an O(i) scan), costing O(n^2) per function body. The
-- builder below walks the flat list once with its positions and
-- files each instruction under its result index directly: one pass,
-- O(n log n) total.
instMapOf :: [LlvmInst] -> Map Int Int -> Map Int LlvmInst
instMapOf flat ridOf =
  -- See Note [Total Indexing]: @ridOf@ maps result ids to positions in
  -- this very @flat@ list, so the lookup below always succeeds; the
  -- guard only filters an unreachable internal mismatch.
  Map.fromList
    [(rid, inst)
    | (fi, inst) <- zip [0 ..] flat
    , Just rid <- [Map.lookup fi ridOf]]

-- | Rebuild blocks dropping the given result indices, renumbering
-- survivors densely: dropped folds\/dead code vanish and every kept
-- 'ValTmp' reference is rewritten to its new dense index.
rebuildDrop :: [LlvmBlock] -> Set Int -> [LlvmBlock]
rebuildDrop blocks drops = buildBlocks 0 blocks
  where
    (_, ridOf, _) = layoutFunc blocks
    kept :: Int -> Bool
    kept fi = case Map.lookup fi ridOf of
      Just rid -> not (Set.member rid drops)
      Nothing -> True
    keptRids :: [Int]
    keptRids = [rid | (fi, rid) <- Map.toAscList ridOf, kept fi]
    newRid :: Map Int Int
    newRid = Map.fromList (zip keptRids [0 ..])
    resolve :: LlvmValue -> LlvmValue
    resolve v = case v of
      ValTmp k -> case Map.lookup k newRid of
        Just nk -> ValTmp nk
        -- Unreachable without a resolution cycle: references to
        -- dropped indices cannot exist (only unused producers are
        -- dropped), so keep the stale reference defensively rather
        -- than inventing one.
        Nothing -> ValTmp k
      _ -> v
    build :: LlvmInst -> LlvmInst
    -- The instruction travels with its position: one zipped pass, no
    -- per-position 'indexList' scan (see Note [B3 linear inst map]).
    build inst = substInst resolve inst
    buildBlocks :: Int -> [LlvmBlock] -> [LlvmBlock]
    buildBlocks _ [] = []
    buildBlocks start (blk : rest) =
      let len = length (blockInsts blk)
          fis = [start .. start + len - 1]
      in blk { blockInsts = [build inst
                            | (fi, inst) <- zip fis (blockInsts blk)
                            , kept fi] }
           : buildBlocks (start + len) rest

-- ---------------------------------------------------------------------------
-- * Tier-5 folding: constant selects and dominated same-value phis (B3)
-- ---------------------------------------------------------------------------

-- | Fold constant-condition @select@s to the chosen arm and same-value
-- SSA @phi@s whose shared producer dominates the @phi@ block, then
-- sweep orphaned pure producers with 'bcTrivialDce'. Returns the
-- rewritten module plus the folded-plus-dropped count.
--
-- The two rules close the gaps every earlier pass leaves:
--
-- * 'bcConstProp' folds a constant-condition @select@ only when the
--   surviving arm is itself constant; a @select i1 true, %x, %y@ over
--   live values survives it, 'bcCanonicalClean' (identical arms
--   only), cast-soup elimination (identical arms only) and Tier-3\/4
--   untouched. Forwarding the chosen arm is exact: the condition is
--   a constant, so the dead arm never evaluates.
-- * 'bcCanonicalClean' and cast-soup elimination forward a same-value
--   @phi@ only over non-SSA values (constants, arguments, globals).
--   A @phi [t, t]@ over an SSA @t@ survives every earlier pass. When
--   @t@'s producer block dominates the @phi@ block, @t@ is available
--   on every incoming edge and forwarding it is exact. Dominance is
--   computed over blocks reachable from the entry (unreachable blocks
--   never fold), and same-block producers are refused, so definition
--   dominance is preserved exactly like 'bcCanonicalClean'.
bcTier5Fold :: LlvmModule -> (LlvmModule, Int)
bcTier5Fold m = (m { modFuncs = fns }, total)
  where
    results :: [(LlvmFunc, Int)]
    results = map tier5FoldFunc (modFuncs m)
    fns :: [LlvmFunc]
    fns = map fst results
    total :: Int
    total = sum (map snd results)

-- | Tier-5 folding for one function, plus a dead-code sweep.
tier5FoldFunc :: LlvmFunc -> (LlvmFunc, Int)
tier5FoldFunc f = case funBody f of
  Nothing -> (f, 0)
  Just blocks ->
    let doms = blockDominators blocks
        (foldedBlocks, nFold) = tier5Fix doms blocks
        (finalBlocks, nDce) = dceFix foldedBlocks 0
    in (f { funBody = Just finalBlocks }, nFold + nDce)

-- | Fixpoint driver: every round with a non-empty fold map drops at
-- least one result-producing instruction, so this terminates without
-- fuel.
tier5Fix :: Map String (Set String) -> [LlvmBlock] -> ([LlvmBlock], Int)
tier5Fix doms blocks = go blocks 0
  where
    go :: [LlvmBlock] -> Int -> ([LlvmBlock], Int)
    go blks acc =
      let flat = concatMap blockInsts blks
          (_, ridOf, _) = layoutFunc blks
          fm = foldTier5 doms blks flat ridOf
      in if Map.null fm
           then (blks, acc)
           else go (rebuildCanon blks fm) (acc + Map.size fm)

-- | One sweep: resolve operands through the in-progress fold map and
-- record result indices that forward to another value. Self-loops
-- are never recorded.
foldTier5 :: Map String (Set String) -> [LlvmBlock] -> [LlvmInst]
          -> Map Int Int -> Map Int LlvmValue
foldTier5 doms blocks flat ridOf = go Map.empty (zip [0 ..] flat)
  where
    rblock :: Map Int String
    rblock = ridBlockOf blocks ridOf
    go :: Map Int LlvmValue -> [(Int, LlvmInst)] -> Map Int LlvmValue
    go fm [] = fm
    go fm ((fi, inst) : rest) = case Map.lookup fi ridOf of
      Just rid -> case tier5Rule doms rblock rid (substInst (resolve fm) inst) of
        Just rep
          | rep /= ValTmp rid -> go (Map.insert rid rep fm) rest
        _ -> go fm rest
      Nothing -> go fm rest
    resolve :: Map Int LlvmValue -> LlvmValue -> LlvmValue
    resolve fm = walk (Map.size fm + 1)
      where
        walk :: Int -> LlvmValue -> LlvmValue
        walk 0 v = v
        walk fuel v = case v of
          ValTmp k -> case Map.lookup k fm of
            Just v'
              | v' /= v -> walk (fuel - 1) v'
            _ -> v
          _ -> v

-- | Fold one (already substituted) instruction to its replacement
-- value: the chosen arm of a constant-condition @select@, or the
-- shared value of a same-value SSA @phi@ over a dominating producer.
tier5Rule :: Map String (Set String) -> Map Int String -> Int -> LlvmInst
          -> Maybe LlvmValue
tier5Rule doms rblock rid inst = case inst of
  -- B3-W183: only an @i1@ constant condition folds (see 'foldOne'):
  -- any other constant condition is malformed and survives.
  ISelect _ (ValConst (ConstInt (TyInt 1) n)) t e ->
    Just (if n /= 0 then t else e)
  IPhi _ ((v0, _) : rest)
    | all (\(v, _) -> v == v0) rest -> case v0 of
        ValTmp k
          | k /= rid
          , Just phiB <- Map.lookup rid rblock
          , Just prodB <- Map.lookup k rblock
          , phiB /= prodB
          , Just domsPhi <- Map.lookup phiB doms
          , Set.member prodB domsPhi -> Just v0
        _ -> Nothing
    | otherwise -> Nothing
  _ -> Nothing

-- | Map every result index to its defining block name.
ridBlockOf :: [LlvmBlock] -> Map Int Int -> Map Int String
ridBlockOf blocks ridOf = go blocks 0 Map.empty
  where
    go :: [LlvmBlock] -> Int -> Map Int String -> Map Int String
    go [] _ acc = acc
    go (blk : rest) start acc =
      let len = length (blockInsts blk)
          accNext = foldRange acc [start .. start + len - 1]
          foldRange :: Map Int String -> [Int] -> Map Int String
          foldRange m [] = m
          foldRange m (fi : fis) =
            let !mNext = case Map.lookup fi ridOf of
                  Just r -> Map.insert r (blockName blk) m
                  Nothing -> m
            in foldRange mNext fis
      in go rest (start + len) accNext

-- | Successor labels of a block, read off every branch in it.
-- Scanning every instruction (rather than just the terminator) can
-- only add edges, which can only shrink dominator sets: the fold
-- direction stays safe (missed folds, never wrong ones).
blockSuccs :: LlvmBlock -> [String]
blockSuccs blk = concatMap succOf (blockInsts blk)
  where
    succOf :: LlvmInst -> [String]
    succOf i = case i of
      IBr d -> [d]
      ICondBr _ t e -> [t, e]
      ISwitch _ _ d cases -> d : map snd cases
      IBinop {} -> []
      IFNeg {} -> []
      ICast {} -> []
      ICmp {} -> []
      FCmp {} -> []
      ISelect {} -> []
      IAlloca {} -> []
      IGetElementPtr {} -> []
      ILoad {} -> []
      IStore {} -> []
      ILoadAtomic {} -> []
      IStoreAtomic {} -> []
      IFence {} -> []
      ICmpXchg {} -> []
      IAtomicRMW {} -> []
      IPhi {} -> []
      IExtractValue {} -> []
      IInsertValue {} -> []
      IExtractElement {} -> []
      IInsertElement {} -> []
      IShuffleVector {} -> []
      ICall {} -> []
      IRet _ -> []
      IUnreachable -> []

-- | Dominator sets over blocks reachable from the entry. Iterated to
-- a fixpoint (bounded); when fuel runs out before convergence the
-- result falls back to trivial singleton sets, which prove nothing
-- and therefore fold nothing. Either way the answer never
-- over-claims dominance.
blockDominators :: [LlvmBlock] -> Map String (Set String)
blockDominators [] = Map.empty
blockDominators blocks@(entryBlk : _) = fixpoint initial
  where
    entry :: String
    entry = blockName entryBlk
    succs :: Map String [String]
    succs = Map.fromList [(blockName b, blockSuccs b) | b <- blocks]
    reach :: Set String
    reach = walkReach Set.empty [entry]
    walkReach :: Set String -> [String] -> Set String
    walkReach seen [] = seen
    walkReach seen (x : xs)
      | Set.member x seen = walkReach seen xs
      | otherwise = case Map.lookup x succs of
          Just ss -> walkReach (Set.insert x seen) (ss ++ xs)
          Nothing -> walkReach (Set.insert x seen) xs
    preds :: Map String [String]
    preds = Map.fromListWith (++)
      [(s, [p])
      | (p, ss) <- Map.toList succs
      , s <- ss
      , Set.member s reach
      , Set.member p reach
      ]
    -- Note [B3 RPO dominators]: the old round-robin needed one full
    -- pass per CFG depth (a long chain iterated thousands of
    -- rounds). Passes below run in reverse postorder with in-place
    -- (Gauss-Seidel) updates, so a loop-free region settles in a
    -- single pass and looping regions in loop-depth-plus-two. The
    -- equations and the greatest-fixpoint result are unchanged.
    --
    -- Reverse postorder by an explicit two-stack walk (heap only, no
    -- call-stack depth limit).
    rpo :: [String]
    rpo = reverse (twoStack (Set.singleton entry) [entry] [])
    twoStack :: Set String -> [String] -> [String] -> [String]
    twoStack _ [] s2 = s2
    twoStack seen (x : s1) s2
      | Set.member x seen = twoStack seen s1 s2
      | otherwise =
          twoStack (Set.insert x seen)
            (Map.findWithDefault [] x succs ++ s1) (x : s2)
    initial :: Map String (Set String)
    initial = Map.fromList
      [(n, if n == entry then Set.singleton entry else reach)
      | n <- Set.toList reach
      ]
    fixpoint :: Map String (Set String) -> Map String (Set String)
    fixpoint doms =
      let (domsNext, changed) = foldApply (doms, False) rpo
      in if changed then fixpoint domsNext else domsNext
      where
        -- Total strict left fold over RPO order (explicit recursion
        -- replacing 'Data.List.foldl'').
        foldApply :: (Map String (Set String), Bool) -> [String]
                  -> (Map String (Set String), Bool)
        foldApply acc [] = acc
        foldApply acc (n : ns) =
          let !accNext = apply acc n in foldApply accNext ns
        apply :: (Map String (Set String), Bool) -> String
              -> (Map String (Set String), Bool)
        apply (d, chg) n =
          -- In-place (Gauss-Seidel) update: the refinement reads the
          -- current pass state, so predecessors settled earlier in
          -- this same pass are visible immediately.
          let s = refine d n
          in case Map.lookup n d of
            Just old
              | s == old -> (d, chg)
              | otherwise -> (Map.insert n s d, True)
            Nothing -> (Map.insert n s d, True)
        refine :: Map String (Set String) -> String -> Set String
        refine d n
          | n == entry = Set.singleton entry
          | otherwise = case Map.lookup n preds of
              -- Strict left fold so long predecessor lists cannot
              -- stack intersection suspensions (total explicit
              -- recursion replacing 'Data.List.foldl'').
              Just ps -> Set.insert n (foldInter reach
                [Map.findWithDefault reach p d | p <- ps])
              Nothing -> Set.singleton n
        foldInter :: Set String -> [Set String] -> Set String
        foldInter acc [] = acc
        foldInter acc (s : ss) =
          let !accNext = Set.intersection acc s in foldInter accNext ss

-- ---------------------------------------------------------------------------
-- * Dead store and stack-cell pruning (B3 Tier-5)
-- ---------------------------------------------------------------------------

-- | Drop stores to never-read stack cells plus the cells themselves.
-- A static-count 'IAlloca' whose every use is a non-volatile 'IStore'
-- through the slot -- directly, or through a constant inbounds
-- 'getelementptr' whose own every use is such a store -- is
-- unobservable: no load can read it and its address never escapes,
-- so the stores write nowhere observable and the cell reserves
-- nothing observable. The direct shape overlaps Tier-3's dead-cell
-- pass; the 'getelementptr'-mediated shape is the Tier-5 gap (Tier-3
-- classifies any 'getelementptr' use as escaping). Volatile and
-- dynamic shapes are kept (runtime effects). Returns the rewritten
-- module plus the dropped store-plus-cell count. Orphaned value
-- producers are left for the pipeline 'bcTrivialDce' sweep.
bcDeadStoreAlloc :: LlvmModule -> (LlvmModule, Int)
bcDeadStoreAlloc m = (m { modFuncs = fns }, total)
  where
    results :: [(LlvmFunc, Int)]
    results = map deadStoreFunc (modFuncs m)
    fns :: [LlvmFunc]
    fns = map fst results
    total :: Int
    total = sum (map snd results)

-- | Prune dead stores and cells in one function.
deadStoreFunc :: LlvmFunc -> (LlvmFunc, Int)
deadStoreFunc f = case funBody f of
  Nothing -> (f, 0)
  Just blocks ->
    let flat = concatMap blockInsts blocks
        (_, ridOf, _) = layoutFunc blocks
        imap = instMapOf flat ridOf
        uses = Map.fromListWith (++)
          [(k, [(fi, i)]) | (fi, i) <- zip [0 ..] flat, k <- tmpUsesOf i]
        (deadSlots, deadGeps) = deadCells imap uses ridOf
        deadProd = Set.union deadSlots deadGeps
        deadStoreFis = Set.fromList
          [ fi
          | (fi, inst) <- zip [0 ..] flat
          , isStoreToDead deadSlots deadGeps inst
          ]
        n = Set.size deadProd + Set.size deadStoreFis
    in if n == 0
         then (f, 0)
         else (f { funBody = Just (rebuildDropStores blocks deadProd deadStoreFis) }, n)

-- | Static cells plus constant inbounds address computations that are
-- jointly dead: every use is a dropped store or another dead
-- producer. Computed as a greatest fixpoint from all static allocas
-- and all constant inbounds 'getelementptr's, shrinking to the
-- jointly-dead core (bounded fuel; fuel exhaustion folds nothing).
deadCells :: Map Int LlvmInst -> Map Int [(Int, LlvmInst)] -> Map Int Int
          -> (Set Int, Set Int)
deadCells imap uses ridOf = go (Map.size imap + 1) initSlots initGeps
  where
    initSlots :: Set Int
    initSlots = Set.fromList
      [ rid
      | (rid, IAlloca _ (ValConst (ConstInt _ _)) _) <- Map.toList imap
      ]
    initGeps :: Set Int
    initGeps = Set.fromList
      [ rid
      | (rid, IGetElementPtr True _ _ idxs) <- Map.toList imap
      , all isConstInt idxs
      ]
    go :: Int -> Set Int -> Set Int -> (Set Int, Set Int)
    go 0 _ _ = (Set.empty, Set.empty)
    go fuel ds dg =
      let dsNext = Set.filter (slotOk dg) ds
          dgNext = Set.filter (gepOk dsNext) dg
      in if dsNext == ds && dgNext == dg
           then (ds, dg)
           else go (fuel - 1) dsNext dgNext
    slotOk :: Set Int -> Int -> Bool
    slotOk dg rid = case Map.lookup rid uses of
      Just us -> not (null us) && all (slotUse dg rid) us
      Nothing -> False
    slotUse :: Set Int -> Int -> (Int, LlvmInst) -> Bool
    slotUse dg rid (ufi, u) = case u of
      IStore _ (ValTmp p) _ False -> p == rid
      _ -> case Map.lookup ufi ridOf of
        Just g -> Set.member g dg
        Nothing -> False
    gepOk :: Set Int -> Int -> Bool
    gepOk ds rid = case Map.lookup rid imap of
      Just (IGetElementPtr _ _ (ValTmp base) _) ->
        Set.member base ds && case Map.lookup rid uses of
          Just us -> not (null us) && all (gepUse rid) us
          Nothing -> False
      _ -> False
    gepUse :: Int -> (Int, LlvmInst) -> Bool
    gepUse rid (_, u) = case u of
      IStore _ (ValTmp p) _ False -> p == rid
      _ -> False

-- | True for a plain integer constant operand.
isConstInt :: LlvmValue -> Bool
isConstInt v = case v of
  ValConst (ConstInt _ _) -> True
  _ -> False

-- | True for a non-volatile store through a dead slot or a dead
-- address computation.
isStoreToDead :: Set Int -> Set Int -> LlvmInst -> Bool
isStoreToDead deadSlots deadGeps i = case i of
  IStore _ (ValTmp p) _ False ->
    Set.member p deadSlots || Set.member p deadGeps
  _ -> False

-- | Rebuild blocks dropping dead producers (slots and address
-- computations, by result index) and their stores (by flat
-- position), renumbering survivors densely. Every dropped use points
-- at another dropped producer or a value that stays live elsewhere
-- (or is swept by 'bcTrivialDce'), so no dangling reference is
-- introduced.
rebuildDropStores :: [LlvmBlock] -> Set Int -> Set Int -> [LlvmBlock]
rebuildDropStores blocks deadProd deadStoreFis = buildBlocks 0 blocks
  where
    (_, ridOf, _) = layoutFunc blocks
    kept :: Int -> Bool
    kept fi
      | Set.member fi deadStoreFis = False
      | otherwise = case Map.lookup fi ridOf of
          Just rid -> not (Set.member rid deadProd)
          Nothing -> True
    keptRids :: [Int]
    keptRids = [rid | (fi, rid) <- Map.toAscList ridOf, kept fi]
    newRid :: Map Int Int
    newRid = Map.fromList (zip keptRids [0 ..])
    resolve :: LlvmValue -> LlvmValue
    resolve v = case v of
      ValTmp k -> case Map.lookup k newRid of
        Just nk -> ValTmp nk
        -- Unreachable: only unused producers are dropped, so a kept
        -- use cannot reference one; keep the stale reference
        -- defensively rather than inventing one.
        Nothing -> ValTmp k
      _ -> v
    build :: LlvmInst -> LlvmInst
    -- The instruction travels with its position: one zipped pass, no
    -- per-position 'indexList' scan (see Note [B3 linear inst map]).
    build inst = substInst resolve inst
    buildBlocks :: Int -> [LlvmBlock] -> [LlvmBlock]
    buildBlocks _ [] = []
    buildBlocks start (blk : rest) =
      let len = length (blockInsts blk)
          fis = [start .. start + len - 1]
      in blk { blockInsts = [build inst
                            | (fi, inst) <- zip fis (blockInsts blk)
                            , kept fi] }
           : buildBlocks (start + len) rest

-- ---------------------------------------------------------------------------
-- * Composed Tier-5 pipeline (B3)
-- ---------------------------------------------------------------------------

-- | The Tier-5 B3 cleanup pipeline: constant propagation, GOT
-- devirtualization, canonical cleanup, Tier-5 folding
-- (constant-selects plus dominated same-value phis), sext\/trunc
-- narrowing, dead store\/cell pruning, whole-module prototype
-- canonicalization (duplicate-symbol merge), dead-prototype pruning,
-- trivial dead-code elimination and dead-symbol elimination.
-- Returns the rewritten module plus the total folded-plus-dropped
-- count (duplicate declarations merged by canonicalization count as
-- progress). Opt-in: the @all@ expansion of 'runBitcodePipeline' is
-- the frozen b2 contract and is unchanged. Takes no flags and
-- special-cases no benchmark or symbol names.
bcTier5Clean :: LlvmModule -> (LlvmModule, Int)
bcTier5Clean m = (mFinal, total)
  where
    (m1, n1) = bcConstProp m
    (m2, n2) = bcGotDevirt m1
    (m3, n3) = bcCanonicalClean m2
    (m4, n4) = bcTier5Fold m3
    (m5, n5) = pruneNarrowingCasts m4
    (m6, n6) = bcDeadStoreAlloc m5
    (m7, _) = canonicalizeModule emptyInterface m6
    nDedup = length (modFuncs m6) - length (modFuncs m7)
    (m8, n8) = pruneDeadProtos m7
    (m9, n9) = bcTrivialDce m8
    (m10, n10) = bcDeadSymbolElim m9
    mFinal = m10
    total = n1 + n2 + n3 + n4 + n5 + n6 + nDedup + n8 + n9 + n10