-- SPDX-License-Identifier: Apache-2.0
-- | Bounded phase-2 execution tracker for the agreed WasmGC subset.
--
-- 'runPhase2Module' executes a 'WasmModule' AST (or raw bytes via
-- 'runPhase2Bytes') with an explicit Wasm call-frame budget and
-- records exact telemetry: peak Wasm call-frame depth, GC struct
-- and array allocations, thunk forces (calls into @thunk$@
-- functions), executed @return_call@\/@return_call_ref@ counts, and
-- simulated WASI @fd_write@ stdout bytes.
--
-- Value semantics mirror 'WasmGcSimOracle' over the instruction
-- subset the stock compiler emits; anything outside that subset
-- (floats, @array.new@, @ref.test@, @br_on_cast@, table\/memory
-- operations) fails closed. Imports are never callable: the WASI
-- bridge import is structural, and stdout is simulated host-side by
-- rendering the entry results ('renderStdout'), so no live WASI
-- runtime is ever required. Linear memories are validated by
-- 'WasmGcPhase2Verifier' and ignored at execution time.
module WasmGcPhase2Sim
  ( SimConfig (..)
  , Phase2Outcome (..)
  , Val (..)
  , RefV (..)
  , Interp (..)
  , FuncDef (..)
  , defaultSimConfig
  , renderStdout
  , runPhase2Module
  , runPhase2Bytes
  , lookupT
  , supersClosure
  , heapMatches
  , lookupTB3
  , supersClosureSetB3
  , heapMatchesB3
  , spliceStackB3
  , takeTop
  , truncateStack
  , takeTopB3
  , truncateStackB3
  ) where

import Data.Bits ((.&.), (.|.), countLeadingZeros, countTrailingZeros, popCount, rotate, shiftL, shiftR, xor)
import Data.ByteString (ByteString)
import Data.Int (Int16, Int32, Int64, Int8)
import qualified Data.IntMap.Strict as IntMap
import Data.List (isPrefixOf)
import qualified Data.Set as Set
import Data.Word (Word32, Word64)

-- Note [B3 WasmGC Runner Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The legacy subtype helpers walk the type table with 'length'/'(!!') and
-- thread the supertype worklist through 'elem' membership tests and
-- (@++@) appends, so subtype checks over deep hierarchies cost
-- O(N^2). The B3 twins here ('lookupTB3', 'supersClosureSetB3',
-- 'heapMatchesB3') carry a strict 'Set.Set' of visited indices through
-- one worklist pass (O(N log N)), and 'spliceStackB3' replaces the
-- @take k ++ drop@ double stack walk with a single traversal. Error
-- strings and match outcomes are unchanged
-- (See Note [B3 WasmGC Runner Perf]).
--
-- Remainder (rem-b3): the interpreter hot paths now route through the
-- B3 twins — subtype probes ('supersOf', 'structFields',
-- 'arrayField', call/alloc/cast guards) use the single-bounds-check
-- 'lookupTB3', casts and struct guards match through
-- 'heapMatchesB3'/'supersClosureSetB3' (one 'Set' snapshot per probe
-- instead of a re-walked 'elem'/(@++@) worklist), 'runLoop' finishes
-- and 'runMain' drains through the single-pass 'takeTopB3', and block
-- exits splice once through 'truncateStackB3'. Legacy names stay
-- exported with identical outcomes; only the internal call sites
-- moved.

import WasmGcAst
import WasmGcPhase2Verifier (decodePhase2Module)
import WasmGcTailAndWasiAst (Phase2Module (..))

-- ---------------------------------------------------------------------------
-- Configuration and outcome
-- ---------------------------------------------------------------------------

-- | Execution configuration: instruction fuel, maximum Wasm
-- call-frame depth (exceeding it is a stack-overflow refusal), and
-- whether to simulate WASI stdout rendering.
data SimConfig = SimConfig
  { scFuel :: Int
  , scMaxDepth :: Int
  , scWasiStdout :: Bool
  } deriving (Eq, Show)

-- | Default configuration: generous fuel, a deep-but-bounded frame
-- budget, no WASI stdout.
defaultSimConfig :: SimConfig
defaultSimConfig = SimConfig 100000000 1000000 False

-- | Telemetry for one @main@ execution.
data Phase2Outcome = Phase2Outcome
  { poValues :: [Integer]
  , poPeakDepth :: Int
  , poAllocs :: Int
  , poForces :: Int
  , poTailCalls :: Int
  , poTailCallRefs :: Int
  , poStdout :: String
  , poSteps :: Int
  } deriving (Eq, Show)

-- | Simulate WASI @fd_write@ stdout: entry results rendered as
-- space-separated decimals plus a trailing newline. This is a
-- documented host-side simulation convention (@execution_mode:
-- wasmgc-sim-oracle@), never a live syscall.
renderStdout :: [Integer] -> String
renderStdout vals = unwords (map show vals) ++ "\n"

-- ---------------------------------------------------------------------------
-- Runtime values and state (top-first operand stacks)
-- ---------------------------------------------------------------------------

data RefV
  = RNull
  | RFunc !Word32
  | RStruct !Int
  | RArray !Int
  | RI31 !Int32
  deriving (Eq, Show)

data Val
  = VI32 !Word32
  | VI64 !Int64
  | VRef !RefV
  deriving (Eq, Show)

data FuncDef = FuncDef
  { fdTypeIdx :: !Word32
  , fdSig :: !FuncType
  , fdExtra :: ![ValType]
  , fdBody :: ![Instr]
  , fdName :: !String
  } deriving (Eq, Show)

data Label = Label
  { labArity :: !Int
  , labBase :: !Int
  } deriving (Eq, Show)

data Flow
  = FNext
  | FReturn
  | FBranch !Int
  | FTail !Word32 [Val]
  deriving (Eq, Show)

data Interp = Interp
  { iStack :: ![Val]
  , iLocals :: !(IntMap.IntMap Val)
  , iLabels :: ![Label]
  , iGlobals :: !(IntMap.IntMap Val)
  , iGlobMut :: !(IntMap.IntMap Bool)
  , iHeapStruct :: !(IntMap.IntMap (Word32, [(StorageType, Val)]))
  , iHeapArray :: !(IntMap.IntMap (Word32, [Val]))
  , iNext :: !Int
  , iSteps :: !Int
  , iDepth :: !Int
  , iMaxDepth :: !Int
  , iForces :: !Int
  , iAllocs :: !Int
  , iTails :: !Int
  , iTailRefs :: !Int
  , iTypes :: ![SubType]
  , iFuncs :: !(IntMap.IntMap FuncDef)
  , iMaxDepthCap :: !Int
  , iFuel :: !Int
  } deriving (Eq, Show)

simErr :: String -> Either String a
simErr msg = Left ("phase2-sim: " ++ msg)

-- | Total list indexing replacing partial ('!!').
totalIndexP2Sim :: [a] -> Int -> Maybe a
totalIndexP2Sim [] _ = Nothing
totalIndexP2Sim (x : xs) n
  | n == 0 = Just x
  | n > 0 = totalIndexP2Sim xs (n - 1)
  | otherwise = Nothing

-- ---------------------------------------------------------------------------
-- Stack and local helpers
-- ---------------------------------------------------------------------------

pushV :: Val -> Interp -> Interp
pushV v st = st {iStack = v : iStack st}

popV :: Interp -> Either String (Val, Interp)
popV st = case iStack st of
  [] -> simErr "stack underflow"
  (v : vs) -> Right (v, st {iStack = vs})

popI32 :: Interp -> Either String (Word32, Interp)
popI32 st = do
  (v, st1) <- popV st
  case v of
    VI32 w -> Right (w, st1)
    _ -> simErr "expected i32"

popI64 :: Interp -> Either String (Int64, Interp)
popI64 st = do
  (v, st1) <- popV st
  case v of
    VI64 w -> Right (w, st1)
    _ -> simErr "expected i64"

popRef :: Interp -> Either String (RefV, Interp)
popRef st = do
  (v, st1) <- popV st
  case v of
    VRef r -> Right (r, st1)
    _ -> simErr "expected reference"

-- | Pop @n@ operands, returned in evaluation (bottom-first) order.
popN :: Int -> Interp -> Either String ([Val], Interp)
popN n st = go n st []
  where
    go 0 s acc = Right (acc, s)
    go k s acc = do
      (v, s1) <- popV s
      go (k - 1) s1 (v : acc)

takeTop :: Int -> Interp -> Either String [Val]
takeTop n st
  | length (iStack st) < n = simErr "stack underflow"
  | otherwise = Right (take n (iStack st))

truncateStack :: Interp -> Int -> Int -> Either String Interp
truncateStack st k base =
  let s = iStack st
      above = length s - base
   in if above < k
        then simErr "stack underflow"
        else Right st {iStack = take k s ++ drop above s}

-- | B3 twin of 'takeTop': the same top-@n@ operands (or the same
-- @stack underflow@ refusal) in one walk — the @(k <= 0)@ guard keeps
-- the legacy @take n@ outcome for non-positive @n@
-- (See Note [B3 WasmGC Runner Perf]).
takeTopB3 :: Int -> Interp -> Either String [Val]
takeTopB3 n st = go n (iStack st)
  where
    go :: Int -> [Val] -> Either String [Val]
    go k _
      | k <= 0 = Right []
    go _ [] = simErr "stack underflow"
    go k (v : vs) = (v :) <$> go (k - 1) vs

-- | B3 twin of 'truncateStack': the same spliced stack (or the same
-- @stack underflow@ refusal) with one 'spliceStackB3' traversal
-- instead of the @take k ++ drop@ double walk
-- (See Note [B3 WasmGC Runner Perf]).
truncateStackB3 :: Interp -> Int -> Int -> Either String Interp
truncateStackB3 st k base =
  let s = iStack st
      above = length s - base
   in if above < k
        then simErr "stack underflow"
        else Right st {iStack = spliceStackB3 s k above}

popLabel :: Interp -> Either String Interp
popLabel st = case iLabels st of
  [] -> simErr "label underflow"
  (_ : ls) -> Right st {iLabels = ls}

-- ---------------------------------------------------------------------------
-- Types, subtyping and heap helpers
-- ---------------------------------------------------------------------------

lookupT :: Interp -> Word32 -> Either String SubType
lookupT st ti = case totalIndexP2Sim (iTypes st) (fromIntegral ti) of
  Just sub -> Right sub
  Nothing -> simErr ("unknown type " ++ show ti)

-- | B3 twin of 'lookupT': identical outcomes and error strings, with a
-- single bounds check (See Note [B3 WasmGC Runner Perf]).
lookupTB3 :: Interp -> Word32 -> Either String SubType
lookupTB3 st ti =
  case drop (fromIntegral ti) (iTypes st) of
    (sub : _) -> Right sub
    [] -> simErr ("unknown type " ++ show ti)

supersOf :: Interp -> Word32 -> [Word32]
supersOf st ti = case lookupTB3 st ti of
  Right sub -> stSupers sub
  Left _ -> []

supersClosure :: Interp -> Word32 -> [Word32]
supersClosure st ti = go [ti] []
  where
    go [] _ = []
    go (x : xs) seen
      | x `elem` seen = go xs seen
      | otherwise = x : go (supersOf st x ++ xs) (x : seen)

-- | B3 transitive supertypes as a strict set: one worklist pass with
-- O(log N) membership instead of the legacy 'elem'/(@++@) walk. The
-- member set equals 'supersClosure' as a set
-- (See Note [B3 WasmGC Runner Perf]).
supersClosureSetB3 :: Interp -> Word32 -> Set.Set Word32
supersClosureSetB3 st ti = go [ti] Set.empty
  where
    go :: [Word32] -> Set.Set Word32 -> Set.Set Word32
    go [] acc = acc
    go (x : xs) acc
      | Set.member x acc = go xs acc
      | otherwise = go (supersOf st x ++ xs) (Set.insert x acc)

structFields :: Interp -> Word32 -> Either String [FieldType]
structFields st ti = do
  sub <- lookupTB3 st ti
  case stComp sub of
    CT_Struct fs -> Right fs
    _ -> simErr ("not a struct type " ++ show ti)

arrayField :: Interp -> Word32 -> Either String FieldType
arrayField st ti = do
  sub <- lookupTB3 st ti
  case stComp sub of
    CT_Array f -> Right f
    _ -> simErr ("not an array type " ++ show ti)

-- | Mask a stored value to its storage lane width.
maskStored :: StorageType -> Val -> Val
maskStored (ST_Val _) v = v
maskStored ST_Pack8 (VI32 w) = VI32 (w .&. 0xFF)
maskStored ST_Pack8 (VI64 w) = VI64 (fromIntegral (fromIntegral w .&. (0xFF :: Word64)))
maskStored ST_Pack8 v = v
maskStored ST_Pack16 (VI32 w) = VI32 (w .&. 0xFFFF)
maskStored ST_Pack16 (VI64 w) = VI64 (fromIntegral (fromIntegral w .&. (0xFFFF :: Word64)))
maskStored ST_Pack16 v = v

-- | Default value for a storage lane.
defaultStored :: StorageType -> Either String (StorageType, Val)
defaultStored st@(ST_Val VT_I32) = Right (st, VI32 0)
defaultStored st@(ST_Val VT_I64) = Right (st, VI64 0)
defaultStored (ST_Val (VT_Ref _)) = Right (ST_Val (VT_Ref (RefType True HT_Any)), VRef RNull)
defaultStored st@(ST_Pack8) = Right (st, VI32 0)
defaultStored st@(ST_Pack16) = Right (st, VI32 0)
defaultStored other = simErr ("unsupported default lane: " ++ show other)

-- | Heap subtype match for a non-null reference.
heapMatches :: Interp -> RefV -> RefType -> Bool
heapMatches st v (RefType _ ht) = case v of
  RNull -> False
  RI31 _ -> case ht of
    HT_Any -> True
    HT_Eq -> True
    HT_I31 -> True
    _ -> False
  RFunc f -> case ht of
    HT_Func -> True
    HT_Var j -> maybe False (\ti -> ti == j || j `elem` supersClosure st ti) (funcDeftype st f)
    _ -> False
  RStruct a -> structOrArray True a ht
  RArray a -> structOrArray False a ht
  where
    structTypeOf a = case IntMap.lookup a (iHeapStruct st) of
      Just (ti, _) -> Just ti
      Nothing -> case IntMap.lookup a (iHeapArray st) of
        Just (ti, _) -> Just ti
        Nothing -> Nothing
    structOrArray isStruct a htgt = case structTypeOf a of
      Nothing -> False
      Just ti -> case htgt of
        HT_Any -> True
        HT_Eq -> True
        HT_Struct -> isStruct
        HT_Array -> not isStruct
        HT_Var j -> ti == j || j `elem` supersClosure st ti
        _ -> False

funcDeftype :: Interp -> Word32 -> Maybe Word32
funcDeftype st f = fdTypeIdx <$> IntMap.lookup (fromIntegral f) (iFuncs st)

-- | B3 twin of 'heapMatches': identical outcomes, but every
-- supertype probe is one O(log N) 'Set.member' query against a
-- single-closure snapshot instead of re-walking the legacy
-- 'elem'/(@++@) worklist per probe
-- (See Note [B3 WasmGC Runner Perf]).
heapMatchesB3 :: Interp -> RefV -> RefType -> Bool
heapMatchesB3 st v (RefType _ ht) = case v of
  RNull -> False
  RI31 _ -> case ht of
    HT_Any -> True
    HT_Eq -> True
    HT_I31 -> True
    _ -> False
  RFunc f -> case ht of
    HT_Func -> True
    HT_Var j -> maybe False (\ti -> ti == j || Set.member j (supersClosureSetB3 st ti)) (funcDeftype st f)
    _ -> False
  RStruct a -> structOrArray True a ht
  RArray a -> structOrArray False a ht
  where
    structTypeOf a = case IntMap.lookup a (iHeapStruct st) of
      Just (ti, _) -> Just ti
      Nothing -> case IntMap.lookup a (iHeapArray st) of
        Just (ti, _) -> Just ti
        Nothing -> Nothing
    structOrArray isStruct a htgt = case structTypeOf a of
      Nothing -> False
      Just ti -> case htgt of
        HT_Any -> True
        HT_Eq -> True
        HT_Struct -> isStruct
        HT_Array -> not isStruct
        HT_Var j -> ti == j || Set.member j (supersClosureSetB3 st ti)
        _ -> False

-- | B3 single-pass stack splice: @spliceStackB3 s k above@ keeps the
-- first @k@ entries and drops down to depth @above@ in one walk,
-- replacing the legacy @take k s ++ drop above s@ double traversal
-- (See Note [B3 WasmGC Runner Perf]).
spliceStackB3 :: [Val] -> Int -> Int -> [Val]
spliceStackB3 s k above = go 0 s
  where
    go :: Int -> [Val] -> [Val]
    go _ [] = []
    go i (v : vs)
      | i < k = v : go (i + 1) vs
      | i < above = go (i + 1) vs
      | otherwise = v : vs

-- ---------------------------------------------------------------------------
-- Integer ALU (wrap-around, mirroring the oracle)
-- ---------------------------------------------------------------------------

wrapI31 :: Word32 -> Int32
wrapI31 w =
  let x = fromIntegral (w .&. 0x7FFFFFFF) :: Int32
   in if x .&. 0x40000000 /= 0 then x + minBound else x

binI32 :: (Word32 -> Word32 -> Word32) -> Interp -> Either String (Interp, Flow)
binI32 f st = do
  (b, st1) <- popI32 st
  (a, st2) <- popI32 st1
  Right (pushV (VI32 (f a b)) st2, FNext)

unI32 :: (Word32 -> Word32) -> Interp -> Either String (Interp, Flow)
unI32 f st = do
  (a, st1) <- popI32 st
  Right (pushV (VI32 (f a)) st1, FNext)

cmpI32S :: (Int32 -> Int32 -> Bool) -> Interp -> Either String (Interp, Flow)
cmpI32S f st = do
  (b, st1) <- popI32 st
  (a, st2) <- popI32 st1
  let r = f (fromIntegral a) (fromIntegral b)
  Right (pushV (VI32 (if r then 1 else 0)) st2, FNext)

cmpI32U :: (Word32 -> Word32 -> Bool) -> Interp -> Either String (Interp, Flow)
cmpI32U f st = do
  (b, st1) <- popI32 st
  (a, st2) <- popI32 st1
  Right (pushV (VI32 (if f a b then 1 else 0)) st2, FNext)

shiftI32 :: (Word32 -> Int -> Word32) -> Interp -> Either String (Interp, Flow)
shiftI32 f st = do
  (b, st1) <- popI32 st
  (a, st2) <- popI32 st1
  Right (pushV (VI32 (f a (fromIntegral (b .&. 31)))) st2, FNext)

shiftSI32 :: Interp -> Either String (Interp, Flow)
shiftSI32 st = do
  (b, st1) <- popI32 st
  (a, st2) <- popI32 st1
  let r = fromIntegral ((fromIntegral a :: Int32) `shiftR` fromIntegral (b .&. 31)) :: Word32
  Right (pushV (VI32 r) st2, FNext)

divSI32 :: Interp -> Either String (Interp, Flow)
divSI32 st = do
  (b, st1) <- popI32 st
  (a, st2) <- popI32 st1
  let x = fromIntegral a :: Int32
      y = fromIntegral b :: Int32
  if y == 0
    then simErr "integer divide by zero"
    else
      if x == minBound && y == -1
        then simErr "integer overflow"
        else Right (pushV (VI32 (fromIntegral (x `quot` y))) st2, FNext)

divUI32 :: Interp -> Either String (Interp, Flow)
divUI32 st = do
  (b, st1) <- popI32 st
  (a, st2) <- popI32 st1
  if b == 0
    then simErr "integer divide by zero"
    else Right (pushV (VI32 (a `quot` b)) st2, FNext)

remSI32 :: Interp -> Either String (Interp, Flow)
remSI32 st = do
  (b, st1) <- popI32 st
  (a, st2) <- popI32 st1
  let x = fromIntegral a :: Int32
      y = fromIntegral b :: Int32
  if y == 0
    then simErr "integer divide by zero"
    else
      if x == minBound && y == -1
        then Right (pushV (VI32 0) st2, FNext)
        else Right (pushV (VI32 (fromIntegral (x `rem` y))) st2, FNext)

remUI32 :: Interp -> Either String (Interp, Flow)
remUI32 st = do
  (b, st1) <- popI32 st
  (a, st2) <- popI32 st1
  if b == 0
    then simErr "integer divide by zero"
    else Right (pushV (VI32 (a `rem` b)) st2, FNext)

binI64 :: (Int64 -> Int64 -> Int64) -> Interp -> Either String (Interp, Flow)
binI64 f st = do
  (b, st1) <- popI64 st
  (a, st2) <- popI64 st1
  Right (pushV (VI64 (f a b)) st2, FNext)

cmpI64S :: (Int64 -> Int64 -> Bool) -> Interp -> Either String (Interp, Flow)
cmpI64S f st = do
  (b, st1) <- popI64 st
  (a, st2) <- popI64 st1
  Right (pushV (VI32 (if f a b then 1 else 0)) st2, FNext)

cmpI64U :: (Word64 -> Word64 -> Bool) -> Interp -> Either String (Interp, Flow)
cmpI64U f st = do
  (b, st1) <- popI64 st
  (a, st2) <- popI64 st1
  Right (pushV (VI32 (if f (fromIntegral a) (fromIntegral b) then 1 else 0)) st2, FNext)

shiftI64 :: (Int64 -> Int -> Int64) -> Interp -> Either String (Interp, Flow)
shiftI64 f st = do
  (b, st1) <- popI64 st
  (a, st2) <- popI64 st1
  Right (pushV (VI64 (f a (fromIntegral (b .&. (63 :: Int64))))) st2, FNext)

shiftU64 :: Interp -> Either String (Interp, Flow)
shiftU64 st = do
  (b, st1) <- popI64 st
  (a, st2) <- popI64 st1
  let r = fromIntegral ((fromIntegral a :: Word64) `shiftR` fromIntegral (b .&. (63 :: Int64))) :: Int64
  Right (pushV (VI64 r) st2, FNext)

divSI64 :: Interp -> Either String (Interp, Flow)
divSI64 st = do
  (b, st1) <- popI64 st
  (a, st2) <- popI64 st1
  if b == 0
    then simErr "integer divide by zero"
    else
      if a == minBound && b == -1
        then simErr "integer overflow"
        else Right (pushV (VI64 (a `quot` b)) st2, FNext)

divUI64 :: Interp -> Either String (Interp, Flow)
divUI64 st = do
  (b, st1) <- popI64 st
  (a, st2) <- popI64 st1
  let x = fromIntegral a :: Word64
      y = fromIntegral b :: Word64
  if y == 0
    then simErr "integer divide by zero"
    else Right (pushV (VI64 (fromIntegral (x `quot` y))) st2, FNext)

remSI64 :: Interp -> Either String (Interp, Flow)
remSI64 st = do
  (b, st1) <- popI64 st
  (a, st2) <- popI64 st1
  if b == 0
    then simErr "integer divide by zero"
    else
      if a == minBound && b == -1
        then Right (pushV (VI64 0) st2, FNext)
        else Right (pushV (VI64 (a `rem` b)) st2, FNext)

remUI64 :: Interp -> Either String (Interp, Flow)
remUI64 st = do
  (b, st1) <- popI64 st
  (a, st2) <- popI64 st1
  let x = fromIntegral a :: Word64
      y = fromIntegral b :: Word64
  if y == 0
    then simErr "integer divide by zero"
    else Right (pushV (VI64 (fromIntegral (x `rem` y))) st2, FNext)

-- ---------------------------------------------------------------------------
-- Instruction execution
-- ---------------------------------------------------------------------------

execSeq :: Interp -> [Instr] -> Either String (Interp, Flow)
execSeq st [] = Right (st, FNext)
execSeq st (i : is) = do
  let n = iSteps st + 1
  if n > iFuel st
    then simErr "out of fuel"
    else do
      (st1, fl) <- execOne (st {iSteps = n}) i
      case fl of
        FNext -> execSeq st1 is
        _ -> Right (st1, fl)

labelArity :: Interp -> BlockType -> Either String Int
labelArity _ BT_Empty = Right 0
labelArity _ (BT_Val _) = Right 1
labelArity st (BT_Type ti) = do
  sub <- lookupTB3 st ti
  case stComp sub of
    CT_Func ft -> Right (length (ftResults ft))
    _ -> simErr ("not a function type " ++ show ti)

doBlock :: Interp -> BlockType -> [Instr] -> Either String (Interp, Flow)
doBlock st bt body = do
  k <- labelArity st bt
  let base = length (iStack st)
  (st1, fl) <- execSeq (st {iLabels = Label k base : iLabels st}) body
  st2 <- popLabel st1
  case fl of
    FNext -> Right (st2, FNext)
    FBranch 0 -> do
      st3 <- truncateStackB3 st2 k base
      Right (st3, FNext)
    FBranch n -> Right (st2, FBranch (n - 1))
    other -> Right (st2, other)

doLoop :: Interp -> BlockType -> [Instr] -> Either String (Interp, Flow)
doLoop st bt body = do
  k <- labelArity st bt
  let again s = do
        let base = length (iStack s) - k
        (s1, fl) <- execSeq (s {iLabels = Label k base : iLabels s}) body
        s2 <- popLabel s1
        case fl of
          FNext -> Right (s2, FNext)
          FBranch 0 -> do
            s3 <- truncateStackB3 s2 k base
            again s3
          FBranch n -> Right (s2, FBranch (n - 1))
          other -> Right (s2, other)
  again st

countThunk :: Interp -> Word32 -> Interp
countThunk st f =
  case IntMap.lookup (fromIntegral f) (iFuncs st) of
    Just fd
      | "thunk$" `isPrefixOf` fdName fd -> st {iForces = iForces st + 1}
    _ -> st

doCall :: Interp -> Word32 -> Either String (Interp, Flow)
doCall st f = do
  fd <- lookupFunc st f
  let nP = length (ftParams (fdSig fd))
  (argv, st1) <- popN nP st
  st2 <- callFunc (countThunk st1 f) fd argv
  Right (st2, FNext)

doCallRef :: Interp -> Word32 -> Bool -> Either String (Interp, Flow)
doCallRef st t isTail = do
  (r, st1) <- popRef st
  case r of
    RFunc f -> do
      fd <- lookupFunc st1 f
      sub <- lookupTB3 st1 t
      expected <- case stComp sub of
        CT_Func ft -> Right ft
        _ -> simErr ("not a function type " ++ show t)
      if fdSig fd /= expected
        then simErr "indirect call type mismatch"
        else do
          let nP = length (ftParams (fdSig fd))
          (argv, st2) <- popN nP st1
          let st3 = countThunk st2 f
          if isTail
            then Right (st3 {iTailRefs = iTailRefs st3 + 1}, FTail f argv)
            else do
              st4 <- callFunc st3 fd argv
              Right (st4, FNext)
    RNull -> simErr "null function reference"
    _ -> simErr "call_ref on non-function"

doReturnCall :: Interp -> Word32 -> Either String (Interp, Flow)
doReturnCall st f = do
  fd <- lookupFunc st f
  let nP = length (ftParams (fdSig fd))
  (argv, st1) <- popN nP st
  Right (countThunkTail st1 f, FTail f argv)
  where
    countThunkTail s g = (countThunk s g) {iTails = iTails s + 1}

callFunc :: Interp -> FuncDef -> [Val] -> Either String Interp
callFunc st fd argv = do
  let savedStack = iStack st
      savedLocals = iLocals st
      savedLabels = iLabels st
      savedDepth = iDepth st
      depth' = savedDepth + 1
  if depth' > iMaxDepthCap st
    then simErr ("wasm stack overflow at depth " ++ show depth')
    else do
      let locs = IntMap.fromList (zip [0 ..] (argv ++ map zeroVal (fdExtra fd)))
          frame =
            st
              { iStack = []
              , iLocals = locs
              , iLabels = []
              , iDepth = depth'
              , iMaxDepth = max (iMaxDepth st) depth'
              }
      (stN, rs) <- runLoop frame fd
      Right (pushResults rs (stN {iStack = savedStack, iLocals = savedLocals, iLabels = savedLabels, iDepth = savedDepth}))

pushResults :: [Val] -> Interp -> Interp
pushResults rs st = st {iStack = rs ++ iStack st}

runLoop :: Interp -> FuncDef -> Either String (Interp, [Val])
runLoop st fd = do
  (st1, fl) <- execSeq st (fdBody fd)
  let nR = length (ftResults (fdSig fd))
  case fl of
    FNext -> finish st1 nR
    FReturn -> finish st1 nR
    FBranch 0 -> finish st1 nR
    FBranch _ -> simErr "branch out of function"
    FTail f argv -> do
      fd2 <- lookupFunc st1 f
      let nP = length (ftParams (fdSig fd2))
      if length argv /= nP
        then simErr "arity mismatch"
        else do
          let locs = IntMap.fromList (zip [0 ..] (argv ++ map zeroVal (fdExtra fd2)))
              frame = st1 {iStack = [], iLocals = locs, iLabels = []}
          runLoop frame fd2
  where
    finish stN nR = do
      rs <- takeTopB3 nR stN
      Right (stN, rs)

zeroVal :: ValType -> Val
zeroVal VT_I32 = VI32 0
zeroVal VT_I64 = VI64 0
zeroVal _ = VRef RNull

execOne :: Interp -> Instr -> Either String (Interp, Flow)
execOne st ins = case ins of
  I_Unreachable -> simErr "unreachable"
  I_Nop -> Right (st, FNext)
  I_Drop -> do
    (_, st1) <- popV st
    Right (st1, FNext)
  I_Select -> do
    (c, st1) <- popI32 st
    (b, st2) <- popV st1
    (a, st3) <- popV st2
    Right (pushV (if c /= 0 then a else b) st3, FNext)
  I_I32Const x -> Right (pushV (VI32 (fromInteger x)) st, FNext)
  I_I64Const x -> Right (pushV (VI64 (fromInteger x)) st, FNext)
  I_I32Add -> binI32 (+) st
  I_I32Sub -> binI32 (-) st
  I_I32Mul -> binI32 (*) st
  I_I32And -> binI32 (.&.) st
  I_I32Or -> binI32 (.|.) st
  I_I32Xor -> binI32 xor st
  I_I32Shl -> shiftI32 shiftL st
  I_I32ShrS -> shiftSI32 st
  I_I32ShrU -> shiftI32 shiftR st
  I_I32Rotl -> binI32 (\a b -> rotate a (fromIntegral b :: Int)) st
  I_I32Rotr -> binI32 (\a b -> rotate a (negate (fromIntegral b :: Int))) st
  I_I32Clz -> unI32 (fromIntegral . countLeadingZeros) st
  I_I32Ctz -> unI32 (fromIntegral . countTrailingZeros) st
  I_I32Popcnt -> unI32 (fromIntegral . popCount) st
  I_I32DivS -> divSI32 st
  I_I32DivU -> divUI32 st
  I_I32RemS -> remSI32 st
  I_I32RemU -> remUI32 st
  I_I32Eqz -> unI32 (\w -> if w == 0 then 1 else 0) st
  I_I32Eq -> cmpI32U (==) st
  I_I32Ne -> cmpI32U (/=) st
  I_I32LtS -> cmpI32S (<) st
  I_I32LtU -> cmpI32U (<) st
  I_I32GtS -> cmpI32S (>) st
  I_I32GtU -> cmpI32U (>) st
  I_I32LeS -> cmpI32S (<=) st
  I_I32LeU -> cmpI32U (<=) st
  I_I32GeS -> cmpI32S (>=) st
  I_I32GeU -> cmpI32U (>=) st
  I_I64Add -> binI64 (+) st
  I_I64Sub -> binI64 (-) st
  I_I64Mul -> binI64 (*) st
  I_I64And -> binI64 (.&.) st
  I_I64Or -> binI64 (.|.) st
  I_I64Xor -> binI64 xor st
  I_I64Shl -> shiftI64 shiftL st
  I_I64ShrS -> shiftI64 shiftR st
  I_I64ShrU -> shiftU64 st
  I_I64DivS -> divSI64 st
  I_I64DivU -> divUI64 st
  I_I64RemS -> remSI64 st
  I_I64RemU -> remUI64 st
  I_I64Eqz -> do
    (a, st1) <- popI64 st
    Right (pushV (VI32 (if a == 0 then 1 else 0)) st1, FNext)
  I_I64Eq -> cmpI64U (==) st
  I_I64Ne -> cmpI64U (/=) st
  I_I64LtS -> cmpI64S (<) st
  I_I64LtU -> cmpI64U (<) st
  I_I64GtS -> cmpI64S (>) st
  I_I64GtU -> cmpI64U (>) st
  I_I64LeS -> cmpI64S (<=) st
  I_I64LeU -> cmpI64U (<=) st
  I_I64GeS -> cmpI64S (>=) st
  I_I64GeU -> cmpI64U (>=) st
  I_I64ExtendI32S -> do
    (a, st1) <- popI32 st
    Right (pushV (VI64 (fromIntegral (fromIntegral a :: Int32))) st1, FNext)
  I_I64ExtendI32U -> do
    (a, st1) <- popI32 st
    Right (pushV (VI64 (fromIntegral a)) st1, FNext)
  I_I32WrapI64 -> do
    (a, st1) <- popI64 st
    Right (pushV (VI32 (fromIntegral a)) st1, FNext)
  I_LocalGet x -> case IntMap.lookup (fromIntegral x) (iLocals st) of
    Just v -> Right (pushV v st, FNext)
    Nothing -> simErr "uninitialized local"
  I_LocalSet x -> do
    (v, st1) <- popV st
    if IntMap.member (fromIntegral x) (iLocals st1)
      then Right (st1 {iLocals = IntMap.insert (fromIntegral x) v (iLocals st1)}, FNext)
      else simErr "unknown local"
  I_LocalTee x -> do
    (v, st1) <- popV st
    if IntMap.member (fromIntegral x) (iLocals st1)
      then Right (pushV v (st1 {iLocals = IntMap.insert (fromIntegral x) v (iLocals st1)}), FNext)
      else simErr "unknown local"
  I_GlobalGet x -> case IntMap.lookup (fromIntegral x) (iGlobals st) of
    Just v -> Right (pushV v st, FNext)
    Nothing -> simErr "unknown global"
  I_GlobalSet x -> do
    (v, st1) <- popV st
    case IntMap.lookup (fromIntegral x) (iGlobMut st1) of
      Nothing -> simErr "unknown global"
      Just False -> simErr "immutable global"
      Just True -> Right (st1 {iGlobals = IntMap.insert (fromIntegral x) v (iGlobals st1)}, FNext)
  I_Block bt body -> doBlock st bt body
  I_Loop bt body -> doLoop st bt body
  I_If bt th el -> do
    (c, st1) <- popI32 st
    if c /= 0 then doBlock st1 bt th else doBlock st1 bt el
  I_Br n -> Right (st, FBranch (fromIntegral n))
  I_BrIf n -> do
    (c, st1) <- popI32 st
    Right (st1, if c /= 0 then FBranch (fromIntegral n) else FNext)
  I_BrTable ns dflt -> do
    (i, st1) <- popI32 st
    let n = fromIntegral i :: Int
        lbl = case totalIndexP2Sim ns n of
          Just v -> v
          Nothing -> dflt
    Right (st1, FBranch (fromIntegral lbl))
  I_Return -> Right (st, FReturn)
  I_Call f -> doCall st f
  I_CallRef t -> doCallRef st t False
  I_ReturnCall f -> doReturnCall st f
  I_ReturnCallRef t -> doCallRef st t True
  I_RefNull _ -> Right (pushV (VRef RNull) st, FNext)
  I_RefFunc f -> do
    _ <- lookupFunc st f
    Right (pushV (VRef (RFunc f)) st, FNext)
  I_RefIsNull -> do
    (r, st1) <- popRef st
    Right (pushV (VI32 (case r of RNull -> 1; _ -> 0)) st1, FNext)
  I_RefI31 -> do
    (w, st1) <- popI32 st
    Right (pushV (VRef (RI31 (wrapI31 w))) st1, FNext)
  I_I31GetS -> do
    (r, st1) <- popRef st
    case r of
      RI31 v -> Right (pushV (VI32 (fromIntegral v)) st1, FNext)
      RNull -> simErr "null i31 reference"
      _ -> simErr "expected i31"
  I_I31GetU -> do
    (r, st1) <- popRef st
    case r of
      RI31 v -> Right (pushV (VI32 (fromIntegral v .&. 0x7FFFFFFF)) st1, FNext)
      RNull -> simErr "null i31 reference"
      _ -> simErr "expected i31"
  I_StructNew ti -> do
    fts <- structFields st ti
    (argv, st1) <- popN (length fts) st
    let cells = zipWith (\f v -> (ftStorage f, maskStored (ftStorage f) v)) fts argv
    allocStruct st1 ti cells
  I_StructNewDefault ti -> do
    fts <- structFields st ti
    cells <- mapM (defaultStored . ftStorage) fts
    allocStruct st ti cells
  I_StructGet ti fi -> structGet st ti fi plainRead
  I_StructGetS ti fi -> structGet st ti fi signExtend
  I_StructGetU ti fi -> structGet st ti fi zeroExtend
  I_StructSet ti fi -> structSet st ti fi
  I_ArrayNewDefault ti -> do
    fld <- arrayField st ti
    (len, st1) <- popI32 st
    let n = fromIntegral len :: Int
    if n < 0 || n > 1000000
      then simErr "array length out of bounds"
      else do
        (_, defV) <- defaultStored (ftStorage fld)
        allocArray st1 ti (replicate n defV)
  I_ArrayGetU ti -> arrayGet st ti zeroExtend
  I_ArraySet ti -> arraySet st ti
  I_ArrayLen -> do
    (r, st1) <- popRef st
    case r of
      RArray a -> case IntMap.lookup a (iHeapArray st1) of
        Just (_, es) -> Right (pushV (VI32 (fromIntegral (length es))) st1, FNext)
        Nothing -> simErr "unknown array reference"
      RNull -> simErr "null array reference"
      _ -> simErr "expected array"
  I_RefCast rt -> do
    (r, st1) <- popRef st
    case r of
      RNull ->
        if rtNullable rt
          then Right (pushV (VRef RNull) st1, FNext)
          else simErr "null cast"
      _ ->
        if heapMatchesB3 st1 r rt
          then Right (pushV (VRef r) st1, FNext)
          else simErr "cast failure"
  _ -> simErr "unsupported instruction in phase2 sim"

-- | Field read with lane extension.
structGet :: Interp -> Word32 -> Word32 -> ((StorageType, Val) -> Val) -> Either String (Interp, Flow)
structGet st ti fi ext = do
  (r, st1) <- popRef st
  case r of
    RStruct a -> case IntMap.lookup a (iHeapStruct st1) of
      Nothing -> simErr "unknown struct reference"
      Just (actual, cells) -> do
        if actual /= ti && not (Set.member ti (supersClosureSetB3 st1 actual))
          then simErr "struct type mismatch"
          else case totalIndexP2Sim cells (fromIntegral fi) of
            Nothing -> simErr "field index out of range"
            Just cell -> Right (pushV (ext cell) st1, FNext)
    RNull -> simErr "null struct reference"
    _ -> simErr "expected struct"

-- | Plain read: stored (already masked) value.
plainRead :: (StorageType, Val) -> Val
plainRead (_, v) = v

-- | Sign-extending read for packed lanes.
signExtend :: (StorageType, Val) -> Val
signExtend (ST_Pack8, VI32 w) = VI32 (fromIntegral (fromIntegral w :: Int8))
signExtend (ST_Pack16, VI32 w) = VI32 (fromIntegral (fromIntegral w :: Int16))
signExtend (_, v) = v

-- | Zero-extending read for packed lanes.
zeroExtend :: (StorageType, Val) -> Val
zeroExtend (ST_Pack8, VI32 w) = VI32 (w .&. 0xFF)
zeroExtend (ST_Pack16, VI32 w) = VI32 (w .&. 0xFFFF)
zeroExtend (ST_Pack8, VI64 w) = VI64 (fromIntegral (fromIntegral w .&. (0xFF :: Word64)))
zeroExtend (ST_Pack16, VI64 w) = VI64 (fromIntegral (fromIntegral w .&. (0xFFFF :: Word64)))
zeroExtend (_, v) = v

structSet :: Interp -> Word32 -> Word32 -> Either String (Interp, Flow)
structSet st ti fi = do
  (v, st1) <- popV st
  (r, st2) <- popRef st1
  case r of
    RStruct a -> case IntMap.lookup a (iHeapStruct st2) of
      Nothing -> simErr "unknown struct reference"
      Just (actual, cells) -> do
        _ <- lookupTB3 st2 ti
        if actual /= ti && not (Set.member ti (supersClosureSetB3 st2 actual))
          then simErr "struct type mismatch"
          else do
            fts <- structFields st2 actual
            case (totalIndexP2Sim cells (fromIntegral fi), totalIndexP2Sim fts (fromIntegral fi)) of
              (Just (storage, _), Just ft) ->
                if ftMut ft
                  then do
                    let cells' = take (fromIntegral fi) cells ++ [(storage, maskStored storage v)] ++ drop (fromIntegral fi + 1) cells
                        hp = IntMap.insert a (actual, cells') (iHeapStruct st2)
                    Right (st2 {iHeapStruct = hp}, FNext)
                  else simErr "immutable field"
              _ -> simErr "field index out of range"
    RNull -> simErr "null struct reference"
    _ -> simErr "expected struct"

arrayGet :: Interp -> Word32 -> ((StorageType, Val) -> Val) -> Either String (Interp, Flow)
arrayGet st ti ext = do
  (i, st1) <- popI32 st
  (r, st2) <- popRef st1
  case r of
    RArray a -> case IntMap.lookup a (iHeapArray st2) of
      Nothing -> simErr "unknown array reference"
      Just (actual, es) -> do
        _ <- lookupTB3 st2 ti
        fld <- arrayField st2 actual
        let n = fromIntegral i :: Int
        case totalIndexP2Sim es n of
          Nothing -> simErr "array index out of bounds"
          Just ev -> Right (pushV (ext (ftStorage fld, ev)) st2, FNext)
    RNull -> simErr "null array reference"
    _ -> simErr "expected array"

arraySet :: Interp -> Word32 -> Either String (Interp, Flow)
arraySet st ti = do
  (v, st1) <- popV st
  (i, st2) <- popI32 st1
  (r, st3) <- popRef st2
  case r of
    RArray a -> case IntMap.lookup a (iHeapArray st3) of
      Nothing -> simErr "unknown array reference"
      Just (actual, es) -> do
        _ <- lookupTB3 st3 ti
        fld <- arrayField st3 actual
        let n = fromIntegral i :: Int
        if n < 0 || n >= length es
          then simErr "array index out of bounds"
          else
            if ftMut fld
              then do
                let es' = take n es ++ [maskStored (ftStorage fld) v] ++ drop (n + 1) es
                    hp = IntMap.insert a (actual, es') (iHeapArray st3)
                Right (st3 {iHeapArray = hp}, FNext)
              else simErr "immutable field"
    RNull -> simErr "null array reference"
    _ -> simErr "expected array"

allocStruct :: Interp -> Word32 -> [(StorageType, Val)] -> Either String (Interp, Flow)
allocStruct st ti cells = do
  _ <- lookupTB3 st ti
  let a = iNext st
      hp = IntMap.insert a (ti, cells) (iHeapStruct st)
  Right (pushV (VRef (RStruct a)) (st {iHeapStruct = hp, iNext = a + 1, iAllocs = iAllocs st + 1}), FNext)

allocArray :: Interp -> Word32 -> [Val] -> Either String (Interp, Flow)
allocArray st ti es = do
  _ <- lookupTB3 st ti
  let a = iNext st
      hp = IntMap.insert a (ti, es) (iHeapArray st)
  Right (pushV (VRef (RArray a)) (st {iHeapArray = hp, iNext = a + 1, iAllocs = iAllocs st + 1}), FNext)

-- ---------------------------------------------------------------------------
-- Module loading and entry points
-- ---------------------------------------------------------------------------

-- | Evaluate a constant global initialiser.
evalConst :: Interp -> [Instr] -> Either String (Val, Interp)
evalConst st init_ = do
  (st1, fl) <- execSeq (st {iStack = [], iLabels = []}) init_
  case fl of
    FNext -> case iStack st1 of
      [v] -> Right (v, st1 {iStack = []})
      _ -> simErr "global init must leave one value"
    _ -> simErr "global init must be straight-line"

-- | Load a module: resolve types, functions and globals.
loadModule :: SimConfig -> WasmModule -> Either String Interp
loadModule cfg mod_ = do
  let flat = flattenTypes (wmTypes mod_)
      nImp = length (wmImports mod_)
  funcDefs <- mapM (loadFunc flat) (zip ([0 ..] :: [Int]) (wmFuncs mod_))
  let funcMap = IntMap.fromList [((nImp + k), fd) | (k, fd) <- zip [0 ..] funcDefs]
      st0 =
        Interp
          { iStack = []
          , iLocals = IntMap.empty
          , iLabels = []
          , iGlobals = IntMap.empty
          , iGlobMut = IntMap.empty
          , iHeapStruct = IntMap.empty
          , iHeapArray = IntMap.empty
          , iNext = 0
          , iSteps = 0
          , iDepth = 0
          , iMaxDepth = 0
          , iForces = 0
          , iAllocs = 0
          , iTails = 0
          , iTailRefs = 0
          , iTypes = flat
          , iFuncs = funcMap
          , iMaxDepthCap = scMaxDepth cfg
          , iFuel = scFuel cfg
          }
  st1 <- loadGlobals st0 (wmGlobals mod_) 0
  Right st1
  where
    loadFunc flat (_, fn) = do
      sub <- lookupIdx flat (wfTypeIdx fn) "function"
      sig <- case stComp sub of
        CT_Func ft -> Right ft
        _ -> simErr ("function does not name a function type " ++ show (wfTypeIdx fn))
      Right (FuncDef (wfTypeIdx fn) sig (wfLocals fn) (wfBody fn) (wfName fn))
    lookupIdx flat idx ctx = case totalIndexP2Sim flat (fromIntegral idx) of
      Just sub -> Right sub
      Nothing -> simErr (ctx ++ " type index out of range: " ++ show idx)
    loadGlobals st [] _ = Right st
    loadGlobals st (g : gs) idx = do
      (v, st1) <- evalConst st (wgInit g)
      let st2 =
            st1
              { iGlobals = IntMap.insert idx v (iGlobals st1)
              , iGlobMut = IntMap.insert idx (wgMut g) (iGlobMut st1)
              }
      loadGlobals st2 gs (idx + 1)

-- | Run @main@ on a loaded interpreter.
runMain :: SimConfig -> Interp -> WasmModule -> [Integer] -> Either String Phase2Outcome
runMain cfg st0 mod_ argv = do
  st1 <- runStart st0 mod_
  mainF <- case [f | ExpFunc name f <- wmExports mod_, name == "main"] of
    [f] -> Right f
    _ -> simErr "missing main export"
  fd <- lookupFunc st1 mainF
  let sig = fdSig fd
      ps = ftParams sig
      rs = ftResults sig
  if any (/= VT_I64) ps
    then simErr "main params must be i64"
    else
      if any (/= VT_I64) rs
        then simErr "main must return i64"
        else
          if length argv /= length ps
            then simErr "main arity mismatch"
            else do
              st2 <- callFunc st1 fd (map (VI64 . fromInteger) argv)
              outs <- takeTopB3 (length rs) st2
              ints <- mapM asI64 outs
              let stdout_ = if scWasiStdout cfg then renderStdout ints else ""
              Right
                Phase2Outcome
                  { poValues = ints
                  , poPeakDepth = iMaxDepth st2
                  , poAllocs = iAllocs st2
                  , poForces = iForces st2
                  , poTailCalls = iTails st2
                  , poTailCallRefs = iTailRefs st2
                  , poStdout = stdout_
                  , poSteps = iSteps st2
                  }
  where
    asI64 (VI64 i) = Right (toInteger i)
    asI64 _ = simErr "main must return i64"

-- | Run the start function when present (@[] -> []@ only).
runStart :: Interp -> WasmModule -> Either String Interp
runStart st mod_ = case wmStart mod_ of
  Nothing -> Right st
  Just f -> do
    fd <- lookupFunc st f
    if not (null (ftParams (fdSig fd))) || not (null (ftResults (fdSig fd)))
      then simErr "bad start type"
      else callFunc st fd []

-- | Execute a 'WasmModule' AST with the given i64 arguments.
-- Imports stay in the function index space but are never callable:
-- any call resolving past the defined functions fails closed. The
-- WASI bridge import is structural (generated code never calls it).
runPhase2Module :: SimConfig -> WasmModule -> [Integer] -> Either String Phase2Outcome
runPhase2Module cfg mod_ argv = do
  st0 <- loadModule cfg mod_
  runMain cfg st0 mod_ argv

-- | Decode raw phase-2 bytes (memories validated, ignored at
-- execution time) and execute @main@.
runPhase2Bytes :: SimConfig -> ByteString -> [Integer] -> Either String Phase2Outcome
runPhase2Bytes cfg bs argv = do
  pm <- decodePhase2Module bs
  runPhase2Module cfg (pmBase pm) argv

lookupFunc :: Interp -> Word32 -> Either String FuncDef
lookupFunc st f = case IntMap.lookup (fromIntegral f) (iFuncs st) of
  Just fd -> Right fd
  Nothing -> simErr ("unknown function " ++ show f)
