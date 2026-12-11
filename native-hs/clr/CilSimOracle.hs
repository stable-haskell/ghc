-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Honest CIL execution oracle over the actual emitted DLL bytes.
--
-- 'evalDll' \/ 'evalKernel' \/ 'evalMethod' parse the DLL with
-- "PeCliVerifier" (an independent from-scratch decoder), locate the
-- kernel entry methods by name, re-decode each method body from the
-- raw code bytes with the tiny decoder in this module, and interpret
-- the Day-1 integer\/string opcode subset with a bounded step counter
-- ('fuelBound') and an explicit operand stack. Method calls recurse in
-- the interpreter's own explicit frame stack (host Haskell heap, not
-- the host call stack), so 50,000-deep mutual kernel recursion
-- evaluates fine. Self-recursive kernels carry the emitted
-- depth-guard prologue, whose taken branch evaluates on every call;
-- their depth fits the fiber bounce budget with wide margin, so the
-- bounce itself never fires here (firing fails loudly, as designed).
--
-- Executed subset (anything else is @Left@, never silent):
-- @ldc.i4.*@\/@ldc.i8@ (little-endian) and @ldc.r4@\/@ldc.r8@,
-- @ldarg.*@\/@starg.s@ (slot 0 of an instance method is @this@),
-- @ldloc.*@\/@stloc.*@, integer and double @add@\/@sub@\/@mul@\/
-- @div@ (plus integer @div.un@\/@rem@(\/@un@)\/@and@\/@or@\/@xor@\/
-- @shl@\/@shr@(\/@un@)\/@neg@\/@not@; @neg@ also works on doubles),
-- @ceq@ over integers, doubles, and references (null and identical
-- references), @cgt@\/@clt@ over integers and doubles (@cgt.un@\/
-- @clt.un@ over integers), integer @conv.*@ (identity with the int64
-- guard, doubles truncate toward zero) and float @conv.*@ (integers
-- widen, doubles pass through), @br@\/@brtrue@\/@brfalse@\/@beq@\/
-- @bge@(\/@un@)\/@bgt@(\/@un@)\/@ble@(\/@un@)\/@blt@(\/@un@)\/
-- @bne.un@ (short and long forms), @switch@, @dup@, @pop@, direct
-- @call@\/@callvirt@ to a same-DLL @MethodDef@ (instance @this@ must
-- be a live reference), @ret@, @box@\/@unbox.any@ as value
-- pass-through, static @ldsfld@\/@stsfld@ over an oracle-global store
-- holding any value, and the object heap: @ldnull@, @newobj@ (a
-- same-DLL @.ctor@ runs with @this@ bound and its void return
-- delivers the fresh reference; a Day-1 zero-argument external base
-- @.ctor@ allocates an empty object), @ldfld@\/@stfld@ keyed by field
-- token, @isinst@\/@castclass@ as reference identity, @newarr@\/
-- @ldlen@ plus the complete typed @ldelem.*@\/@stelem.*@ families
-- over uniformly-modeled arrays. Two-byte @0xFE@ prefixes
-- (@volatile.\/@tail.\/@constrained.\/@no.\/@readonly.\/@unaligned.@)
-- are skipped.
-- Outside the subset (@calli@\/@jmp@, managed-pointer and indirect
-- opcodes such as @ldflda@\/@stind@\/@ldind@, generic external calls):
-- helper bodies using them are skipped when the environment is built,
-- and calling one fails loudly; external (@MemberRef@) calls other
-- than zero-argument base @.ctor@s and unknown opcodes decode but
-- fail at execution. Fat bodies carrying a @MoreSects@ EH section
-- decode their catch clauses ('mcEh'): @throw@ unwinds the explicit
-- frame stack (innermost clause by try-range containment, caller
-- frames searched at their call-site byte) to the handler with the
-- thrown value as its sole stack entry, and @leave@ branches with
-- the operand stack cleared (ECMA-335 III); an unwind with no
-- clause is loud ("uncaught throw"), never a host-stack unwind
-- (INV-STACK-001\/005). Catch-type matching is identity, the same
-- documented boundary as @isinst@\/@castclass@ below. Kernel entry
-- bodies always decode strictly, so a kernel that itself leaves
-- the subset still fails loudly.
--
-- Heap boundaries (documented, not silent): 'SimObj' labels name the
-- allocating constructor token because 'DllSummary' exposes no
-- @TypeDef@\/@Field@ tables to resolve CLR class names; each Day-1
-- @newobj@ target has exactly one instance @.ctor@, so the token is
-- a faithful type key here. Reference casts are identity because Day-1
-- assemblies contain no failing cast. Unwritten array slots read as
-- null (CLR zero-initialization for the reference arrays Day 1 uses).
-- Static initializers (@.cctor@) never run: Day-1 kernels never read
-- static state that only a @.cctor@ installs. The depth-guard bounce
-- (@newobj BounceException@ plus @throw@) unwinds to the nearest
-- enclosing catch clause when one exists and fails loudly as
-- uncaught otherwise; guarded workers add exactly one depth level
-- per nesting (@fib20@ peaks near 20, @tak@ similarly small) against
-- the fiber budget, and the mutual kernels carry no guard.
--
-- Arithmetic uses unbounded 'Integer'. That is exact for every Day-1
-- kernel: all intermediates stay within @int32@ (the largest is
-- @tailSum10000 = 50005000@), where unbounded and wrapping semantics
-- agree. A guard rejects any result outside @int64@ instead of
-- silently wrapping. @.Un@ comparisons and @div.un@\/@rem.un@
-- convert through 64-bit wraparound, matching CIL unsigned order.
--
-- Phase-2B native dispatch (by declaring TypeDef plus method name,
-- resolved through the verifier's MethodDef parent map): @GhcBigNat@
-- arithmetic runs on Haskell @Integer@ ('VBigNat' carriers, exact,
-- never wrapping); @GhcTVar@\/@StmTxn@ run an explicit transaction
-- log with read-your-writes, commit-merge, and discard-rollback;
-- @HsExn@ mints tag-@0@\/tag-@1@ carriers tested by membership;
-- @HsStablePtr@ mints integer keys; @CatchFrame@ and @MaskFrame@
-- maintain explicit serial stacks on the Haskell frame stack (push
-- mints a fresh serial, pop must match the innermost frame, and a
-- top-level return with frames still live fails loudly as
-- unbalanced); @MaskFrame@ additionally carries the
-- pending-@throwTo#@ queue surfaced at safe points;
-- @UpdateFrame@ balances forced regions (popping an
-- empty stack is loud; @UpdateRevertCurrent@ is mark-only so the
-- trailing pop stays balanced). @HsWeak@ needs no dispatch: @.ctor@,
-- @DeRefPair@, and @Die@ are real verifiable bodies. Methods with
-- real bodies execute normally; sentinel bodies outside this list
-- (@BigNatParse@, @BigNatQuotRem@, @BigNatDivMod@) fail loudly.
--
-- @brtrue@\/@brfalse@ branch on zero-or-null (integers by value,
-- null references as false, live references as true); all other
-- conditional branches stay integer-only. @VBigNat@ flows only
-- through carrier operations, canonical boxing, and object lanes;
-- anything else touching a carrier fails loudly.
--
-- @hello@ split (documented, not silent): the kernel prints, so it has
-- no integer result to compute. @hello@ passes iff the method body
-- contains an @ldstr@ instruction plus a @call@ to a @MemberRef@
-- named @WriteLine@ (structural proof over the verified decode), and
-- evaluates to @VStr "hello"@, the kernel's documented literal, which
-- is then cross-checked against 'expectedResults' like every other
-- kernel. Every other kernel is fully interpreted and compared.
--
-- Integer @let@s in the kernels are strict value slots
-- (@reentrant@ closures over @Int#@): Day-1 has no forcing, so a
-- @Thunk@ object could never flow back into a primop or an @Int64@
-- call argument. The deep kernels (@collatz27@, @tailSum10000@,
-- @deepRec50000@) recurse mutually through their @_aux@ partners, so
-- no depth guard exists for them. The shallow self-recursive kernels
-- carry the guard prologue (@newobj BounceException@ plus @throw@)
-- in the verified bytes; the interpreter takes the taken @blt@ past
-- it, which is exactly the bounce-structure proof the differential
-- leg needs.
--
-- Method-name matching is exact first, then case-insensitive; when
-- several same-named methods exist, each is tried in row order and the
-- first success wins.
-- Note [Tier9 B3 Oracle Matching]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The Tier-9 slice linearizes the simulator's dispatch matching
-- behind the exact legacy shapes (INV-QUAL-006: no benchmark-name
-- special-casing anywhere; matching is over declaring-type and
-- method names only):
--
-- * 'shortParentB9': difference-list suffix after the final dot in
--   one left-to-right pass (the legacy @reverse . takeWhile .
--   reverse@ allocated two reversed copies); 'shortParent' delegates
--   to it with the identical segment;
-- * 'eqFoldCaseB9': allocation-free per-character case-insensitive
--   equality (the legacy @map toLower@ copies reallocated both
--   comparands on every candidate row); 'runKernel', 'checkHello',
--   and 'kernelBodies' delegate to it with identical dispatch,
--   including the exact-then-insensitive row order.
module CilSimOracle
  ( OracleValue (..)
  , expectedResults
  , kernelArgs
  , fuelBound
  , shortParent
  , shortParentB9
  , eqFoldCaseB9
  , methodKeyB3
  , dispatchIndexB3
  , lookupDispatchB3
  , evalDll
  , evalKernel
  , evalMethod
  ) where

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.Bits ((.&.), (.|.), complement, shiftL, shiftR)
import Data.Char (toLower)
import Data.Word (Word8, Word32)
import GHC.Float (castWord32ToFloat, castWord64ToDouble)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Map.Strict as Map
import PeCliVerifier
  ( DecodedInstr (..)
  , DllSummary (..)
  , MethodBodyInfo (..)
  , SectionInfo (..)
  , listMethods
  , verifyDll
  )

-- ---------------------------------------------------------------------------
-- Public values
-- ---------------------------------------------------------------------------

-- | Observable kernel result: integers, doubles, strings, or unit
-- (void). 'VNull' is the null reference (@ldnull@); 'VRef' is a live
-- object on the oracle heap (fresh small integers naming 'SimObj'
-- entries, starting at 1; never confused with 'VInt' payloads).
-- 'VBigNat' is an arbitrary-precision Phase-2B carrier: an opaque
-- RTS identity whose arithmetic runs natively in this module with
-- Haskell @Integer@ semantics (never overflowing, never wrapping);
-- only the carrier operations listed in the header ever produce or
-- consume one, and anything else touching a carrier fails loudly
-- instead of silently coercing it.
data OracleValue
  = VInt Integer
  | VDouble Double
  | VStr String
  | VUnit
  | VNull
  | VRef Int
  | VBigNat Integer
  deriving (Eq, Show)

-- | Exact native answers, computed by plain Haskell in this module.
-- @fib20 = 6765@, @tak 18 12 6 = 7@, @collatz27 = 111@ steps to reach
-- 1, @tailSum10000 = 50005000@, @diamond = 84@ (@let e = 21*2 in e+e@,
-- strict local evaluated once), @deepRec50000 = 50000@,
-- @nqueens 8 = 92@, @rb-treemap@ checksum @80@, @byteArraySieve@
-- primes @<= 1000 = 168@, @mutVarMVarAccum = 6204@.
expectedResults :: [(String, OracleValue)]
expectedResults =
  [ ("hello", VStr "hello")
  , ("fib20", VInt (fibRef 20))
  , ("tak", VInt (takRef 18 12 6))
  , ("collatz27", VInt (collatzRef 27))
  , ("tailSum10000", VInt (tailSumRef 10000))
  , ("diamond", VInt diamondRef)
  , ("deepRec50000", VInt (deepRef 50000))
  , ("nqueens", VInt (nqueensRef 8))
  , ("rb-treemap", VInt (rbRef [3, 1, 4, 1, 5, 9, 2, 6]))
  , ("byteArraySieve", VInt (sieveRef 1000))
  , ("mutVarMVarAccum", VInt accumRef)
  ]

-- Note [Total List Indexing]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~
-- Partial list indexing ('Prelude.!!') is banned by INV-QUAL-004: on
-- an out-of-range index it throws an imprecise bottom instead of a
-- diagnostic. 'indexList' is the total replacement used throughout
-- this module: out-of-range (including negative) indices are 'Nothing'
-- and every call site fails closed with a @CilSimOracle:@ diagnostic
-- (see Note [Total List Indexing] at each use).
indexList :: [a] -> Integer -> Maybe a
indexList [] _ = Nothing
indexList (x : _) 0 = Just x
indexList (_ : xs) n
  | n > 0 = indexList xs (n - 1)
  | otherwise = Nothing

-- | Reference Fibonacci (0-based): @fibRef 20 = 6765@.
-- See Note [Total List Indexing].
fibRef :: Int -> Integer
fibRef n = case indexList fibs (fromIntegral n) of
  Just v -> v
  Nothing -> error ("CilSimOracle: fibRef: negative index " ++ show n)
  where
    fibs :: [Integer]
    fibs = 0 : 1 : zipWith (+) fibs (drop 1 fibs)

-- | Reference Takeuchi: @takRef 18 12 6 = 7@.
takRef :: Integer -> Integer -> Integer -> Integer
takRef x y z
  | x <= y = z
  | otherwise =
      takRef (takRef (x - 1) y z) (takRef (y - 1) z x) (takRef (z - 1) x y)

-- | Reference Collatz step count to reach 1: @collatzRef 27 = 111@.
collatzRef :: Integer -> Integer
collatzRef n = fromIntegral (length (takeWhile (/= 1) (iterate step n)))
  where
    step :: Integer -> Integer
    step k
      | even k = k `div` 2
      | otherwise = 3 * k + 1

-- | Reference tail sum: @tailSumRef 10000 = 50005000@.
tailSumRef :: Integer -> Integer
tailSumRef n = go n 0
  where
    go :: Integer -> Integer -> Integer
    go 0 acc = acc
    go k acc = go (k - 1) (acc + k)

-- | Reference diamond: @let e = 21*2 in e+e = 84@.
diamondRef :: Integer
diamondRef = e + e
  where
    e :: Integer
    e = 21 * 2

-- | Reference deep countdown: @deepRef 50000 = 50000@.
deepRef :: Integer -> Integer
deepRef 0 = 0
deepRef k = 1 + deepRef (k - 1)

-- | Reference n-queens count: @nqueensRef 8 = 92@. The search mirrors
-- the kernel row by row: @count row board@ tries every column, and
-- @safe@ rejects attacks down the placed-column list.
nqueensRef :: Integer -> Integer
nqueensRef n = count 0 []
  where
    count :: Integer -> [Integer] -> Integer
    count row placed
      | row == n = 1
      | otherwise = sum [if safe c 0 placed
          then count (row + 1) (c : placed) else 0 | c <- [0 .. n - 1]]
    safe :: Integer -> Integer -> [Integer] -> Bool
    safe _ _ [] = True
    safe c d (col : rest) =
      c /= col && abs (c - col) /= d + 1 && safe c (d + 1) rest

-- | Reference red-black checksum over the kernel's insert list. The
-- Okasaki insertion mirrors the kernel; the checksum is the
-- depth-weighted key sum (shape-sensitive: wrong balance changes
-- depths) plus the value sum (which rides the double lane).
rbRef :: [Integer] -> Integer
rbRef keys = wsum tree 0 + lsum tree
  where
    tree = goInsert RBLeaf keys
    -- | Total strict insert loop replacing the former bare 'foldl'
    -- site; identical tree on every input.
    goInsert :: RBTree -> [Integer] -> RBTree
    goInsert t [] = t
    goInsert t (k : ks) =
      let t' = rbInsert t k
      in t' `seq` goInsert t' ks
    wsum :: RBTree -> Integer -> Integer
    wsum RBLeaf _ = 0
    wsum (RBNode _ k _ l r) d = d * k + wsum l (d + 1) + wsum r (d + 1)
    lsum :: RBTree -> Integer
    lsum RBLeaf = 0
    lsum (RBNode _ _ v l r) = truncate v + lsum l + lsum r

-- | Kernel-side red-black tree: colors are @0@ (red) and @1@ (black),
-- values ride @Double@ exactly as in the lowered kernel.
data RBTree = RBLeaf | RBNode Integer Integer Double RBTree RBTree
  deriving (Eq, Show)

-- | Okasaki insertion with the kernel's balance cases.
rbInsert :: RBTree -> Integer -> RBTree
rbInsert t k = blacken (ins t)
  where
    v :: Double
    v = fromIntegral k
    ins :: RBTree -> RBTree
    ins RBLeaf = RBNode 0 k v RBLeaf RBLeaf
    ins n@(RBNode color key val l r)
      | k < key = balance color key val (ins l) r
      | k > key = balance color key val l (ins r)
      | otherwise = n
    blacken :: RBTree -> RBTree
    blacken RBLeaf = RBLeaf
    blacken (RBNode _ key val l r) = RBNode 1 key val l r

-- | The kernel's balance function.
balance :: Integer -> Integer -> Double -> RBTree -> RBTree -> RBTree
balance 1 key val l r = RBNode 1 key val l r
balance 0 key val (RBNode 0 kx vx (RBNode 0 ky vy a b) c) d =
  RBNode 0 ky vy (RBNode 1 kx vx a b) (RBNode 1 key val c d)
balance 0 key val (RBNode 0 kx vx a (RBNode 0 ky vy b c)) d =
  RBNode 0 ky vy (RBNode 1 kx vx a b) (RBNode 1 key val c d)
balance 0 key val a (RBNode 0 kx vx (RBNode 0 ky vy b c) d) =
  RBNode 0 ky vy (RBNode 1 key val a b) (RBNode 1 kx vx c d)
balance 0 key val a (RBNode 0 kx vx b (RBNode 0 ky vy c d)) =
  RBNode 0 ky vy (RBNode 1 key val a b) (RBNode 1 kx vx c d)
balance color key val l r = RBNode color key val l r

-- | Reference prime sieve count: @sieveRef 1000 = 168@.
sieveRef :: Integer -> Integer
sieveRef n = fromIntegral (length [p | p <- [2 .. n], isPrime p])
  where
    isPrime :: Integer -> Bool
    isPrime k = all (\d -> k `rem` d /= 0) [2 .. isqrt k]
    isqrt :: Integer -> Integer
    isqrt k = floor (sqrt (fromIntegral k :: Double))

-- | Reference mutvar\/mvar accumulation: the strict add-one loop
-- returns each old value, then a read\/write pair, then the
-- put\/take\/try-take\/take sequence.
accumRef :: Integer
accumRef = go 1 0 + rwSum + mvarSum
  where
    go :: Integer -> Integer -> Integer
    go i acc
      | i > 100 = acc
      | otherwise = go (i + 1) (acc + (i - 1))
    rwSum = 100 + 105
    mvarSum = 42 + 7 + 1000

-- | Interpreter arguments per kernel name.
kernelArgs :: String -> [Integer]
kernelArgs name = case name of
  "hello" -> []
  "fib20" -> [20]
  "tak" -> [18, 12, 6]
  "collatz27" -> [27]
  "tailSum10000" -> [10000]
  "diamond" -> []
  "deepRec50000" -> [50000]
  "nqueens" -> [8]
  "rb-treemap" -> []
  "byteArraySieve" -> []
  "mutVarMVarAccum" -> []
  _ -> []

-- | Maximum interpreter steps per 'evalMethod' call. The heaviest
-- kernel (@tak 18 12 6@, 63,609 calls) needs well under two million
-- steps; the bound leaves more than an order of magnitude of headroom.
fuelBound :: Int
fuelBound = 50000000

-- ---------------------------------------------------------------------------
-- Object heap
-- ---------------------------------------------------------------------------

-- | One simulated heap object: a diagnostic type label, instance
-- fields keyed by full field token, and an optional array payload.
-- The label names the allocating constructor token (for example
-- @"MethodDef 24 .ctor"@): 'DllSummary' exposes no TypeDef\/Field
-- tables, so resolved CLR class names are unavailable here. Each
-- Day-1 'newobj' target has exactly one instance @.ctor@, so the
-- token is a faithful type key for every path the kernels execute.
data SimObj = SimObj
  { soType :: String
  , soFields :: IntMap.IntMap OracleValue
  , soArray :: Maybe SimArray
  } deriving (Eq, Show)

-- | Array payload: length plus written elements. Reads of unwritten
-- slots yield 'VNull', matching CLR zero-initialization for the
-- reference arrays Day 1 uses (Day 1 has no value-type arrays).
data SimArray = SimArray
  { saLen :: Int
  , saElems :: IntMap.IntMap OracleValue
  } deriving (Eq, Show)

-- | The oracle heap: a fresh-reference counter plus the objects.
-- 'hpRts' carries the Phase-2B runtime state (STM log, exception
-- carriers, masking queue, stable table) threaded with the heap, so
-- every heap update preserves it without changing the machine
-- signature: 'nextHeap' and allocation carry it automatically.
data Heap = Heap
  { hpNext :: Int
  , hpObjs :: IntMap.IntMap SimObj
  , hpRts :: RtsState
  } deriving (Eq, Show)

-- | Empty heap; references start at 1.
emptyHeap :: Heap
emptyHeap = Heap 1 IntMap.empty emptyRtsState

-- | One open software-transactional-memory transaction: the token
-- reference minted by @StmTxnNew@ plus the tentative writes of this
-- nesting level. Frames nest innermost-first; committing merges into
-- the parent frame (or into the committed map at the outermost
-- level), discarding drops the frame (the @retry#@ rollback).
data TxnFrame = TxnFrame
  { txnToken :: Int
  , txnWrites :: IntMap.IntMap OracleValue
  } deriving (Eq, Show)

-- | Phase-2B runtime state for natively executed RTS methods
-- (@GhcBigNat@ arithmetic is pure and needs no state; everything
-- below models @INV-RTS-001..002@: no host threads, no preemption,
-- delivery only at safe points, single-level commit discipline).
data RtsState = RtsState
  { rtsTVarCommitted :: IntMap.IntMap OracleValue
  , rtsTxnStack :: [TxnFrame]
  , rtsStableNext :: Int
  , rtsStable :: IntMap.IntMap (Int, OracleValue)
  , rtsMaskStack :: [Int]
  , rtsPending :: [OracleValue]
  , rtsPendingRear :: [OracleValue]
  , rtsCatchStack :: [Int]
  , rtsFrameNext :: Int
  , rtsUpdates :: [OracleValue]
  , rtsExns :: IntMap.IntMap (Integer, OracleValue)
  } deriving (Eq, Show)

-- | Empty runtime state: no TVars, no open transaction, stable keys
-- from 1, unmasked, no queued async, no catch or update frames, and
-- no exception carriers.
emptyRtsState :: RtsState
emptyRtsState = RtsState
  { rtsTVarCommitted = IntMap.empty
  , rtsTxnStack = []
  , rtsStableNext = 1
  , rtsStable = IntMap.empty
  , rtsMaskStack = []
  , rtsPending = []
  , rtsPendingRear = []
  , rtsCatchStack = []
  , rtsFrameNext = 1
  , rtsUpdates = []
  , rtsExns = IntMap.empty
  }

-- | Allocate an object with no fields and no array payload.
allocObj :: String -> Heap -> (Int, Heap)
allocObj desc hp =
  (hpNext hp, hp { hpNext = hpNext hp + 1
    , hpObjs = IntMap.insert (hpNext hp)
        (SimObj desc IntMap.empty Nothing) (hpObjs hp) })

-- | Allocate an array object of the given length.
allocArr :: String -> Int -> Heap -> (Int, Heap)
allocArr desc len hp =
  (hpNext hp, hp { hpNext = hpNext hp + 1
    , hpObjs = IntMap.insert (hpNext hp)
        (SimObj desc IntMap.empty (Just (SimArray len IntMap.empty)))
        (hpObjs hp) })

-- | Look up a heap object by reference.
heapLookup :: Heap -> Int -> Int -> String -> Either String SimObj
heapLookup hp r pc what = case IntMap.lookup r (hpObjs hp) of
  Just obj -> Right obj
  Nothing -> Left ("CilSimOracle: dangling object reference at " ++ what
    ++ " (offset " ++ show pc ++ ")")

-- | Project an object reference; null and non-references are loud.
asRef :: OracleValue -> Int -> String -> Either String Int
asRef (VRef r) _ _ = Right r
asRef VNull pc what = Left ("CilSimOracle: null reference at " ++ what
  ++ " (offset " ++ show pc ++ ")")
asRef v pc what = Left ("CilSimOracle: " ++ what
  ++ " needs an object reference, found " ++ show v
  ++ " (offset " ++ show pc ++ ")")

-- | The 'MethodDef' name for a row id.
methodDefName :: DllSummary -> Int -> Either String String
methodDefName ds rid = case [nm | (r, _, _, nm) <- dsMethodDefs ds, r == rid] of
  (nm : _) -> Right nm
  [] -> Left ("CilSimOracle: unknown MethodDef row " ++ show rid)

-- | The ('MemberRef' parent, signature, name) for a row id.
memberRefRow :: DllSummary -> Int -> Either String (Word32, Word32, String)
memberRefRow ds rid =
  case [(cls, sigI, nm) | (r, cls, sigI, nm) <- dsMemberRefs ds, r == rid] of
    (row : _) -> Right row
    [] -> Left ("CilSimOracle: unknown MemberRef row " ++ show rid)

-- | The declaring TypeDef's dotted name for a MethodDef row, or the
-- empty string when the verifier recorded no parent (defensive: an
-- unknown parent is never native, so execution falls through to the
-- real body and fails loudly on sentinel bodies as before).
lookupParent :: DllSummary -> Int -> String
lookupParent ds rid = case lookup rid (dsMethodParents ds) of
  Just p -> p
  Nothing -> ""

-- | Short type name: the segment after the last dot.
-- (see Note [Tier9 B3 Oracle Matching]).
shortParent :: String -> String
shortParent = shortParentB9

-- | Suffix after the final dot in one left-to-right pass:
-- characters accumulate into a difference list that resets at every
-- dot, so no reversed copy is ever built. The result is exactly the
-- legacy segment (everything after the final dot, or the whole
-- input when there is none).
-- (see Note [Tier9 B3 Oracle Matching]).
shortParentB9 :: String -> String
shortParentB9 s = go id s
  where
    go :: ShowS -> String -> String
    go cur [] = cur ""
    go _ ('.' : cs) = go id cs
    go cur (c : cs) = go (cur . showChar c) cs

-- | Case-insensitive equality in one pass with no lowered copies:
-- characters compare pairwise under 'toLower' with a length check,
-- exactly as @(map toLower a == map toLower b)@ decides, since
-- 'toLower' is per-character.
-- (see Note [Tier9 B3 Oracle Matching]).
eqFoldCaseB9 :: String -> String -> Bool
eqFoldCaseB9 [] [] = True
eqFoldCaseB9 [] (_ : _) = False
eqFoldCaseB9 (_ : _) [] = False
eqFoldCaseB9 (x : xs) (y : ys) =
  toLower x == toLower y && eqFoldCaseB9 xs ys

-- ------------------------------------------------------------ B3 live driver
--
-- B3 dispatch-index entries: the per-candidate 'eqFoldCaseB9' scan
-- over every declaring row is O(rows) per dispatch. The B3 index
-- keys each @(parent, method)@ pair once in a single strict pass and
-- serves each dispatch with one 'Map.lookup'
-- (see Note [B3 CLR Live Driver Perf] in 'JstgToCil';
-- INV-QUAL-006: no benchmark-name special-casing anywhere in this
-- section; matching is over declaring-type and method names only).

-- | Lowercased @parent.method@ dispatch key in one left-to-right
-- pass with no intermediate lowered copies (see Note [B3 CLR Live
-- Driver Perf] in 'JstgToCil'): exactly @map toLower parent ++ "."
-- ++ map toLower method@ as a single traversal.
methodKeyB3 :: String -> String -> String
methodKeyB3 parent method = goParent parent
  where
    goParent :: String -> String
    goParent [] = '.' : goMethod method
    goParent (c : cs) = toLower c : goParent cs
    goMethod :: String -> String
    goMethod [] = []
    goMethod (c : cs) = toLower c : goMethod cs

-- | Strict dispatch index from the lowercased @parent.method@ key to
-- the declaring pairs in row order (see Note [B3 CLR Live Driver
-- Perf] in 'JstgToCil'): one strict pass, later rows append after
-- earlier rows, exactly the row order the linear scan tries.
dispatchIndexB3 :: [(String, String)] -> Map.Map String [(String, String)]
dispatchIndexB3 pairs = goDispatch Map.empty pairs
  where
    step :: Map.Map String [(String, String)] -> (String, String) -> Map.Map String [(String, String)]
    step m pair@(parent, method) =
      Map.insertWith (\new old -> old ++ new) (methodKeyB3 parent method) [pair] m
    -- | Total strict index loop replacing the former 'Data.List.foldl''
    -- site; identical map on every input.
    goDispatch :: Map.Map String [(String, String)] -> [(String, String)]
      -> Map.Map String [(String, String)]
    goDispatch m [] = m
    goDispatch m (p : ps) =
      let m' = step m p
      in m' `seq` goDispatch m' ps

-- | Look up the declaring pairs for one dispatch target (see Note
-- [B3 CLR Live Driver Perf] in 'JstgToCil'): the row-order slice of
-- the index, or @[]@ for unknown targets (the caller then fails
-- closed, as the linear scan does).
lookupDispatchB3 :: Map.Map String [(String, String)] -> String -> String -> [(String, String)]
lookupDispatchB3 idx parent method =
  Map.findWithDefault [] (methodKeyB3 parent method) idx

-- ---------------------------------------------------------------------------
-- Native RTS dispatch (Phase 2B)
-- ---------------------------------------------------------------------------

-- | Intercept natively implemented RTS methods. Returns 'Nothing'
-- when the target is not a native RTS method (the caller then
-- executes the real body); 'Just' carries the updated heap, the
-- updated static store, and the optional return value ('Nothing'
-- for void methods, which push nothing). Arity mismatches,
-- ill-typed arguments, and unimplemented carriers are all 'Left':
-- never silent. Methods with real verifiable bodies ('Thunk.*',
-- 'HsWeak.DeRefPair', 'GhcMutVar.*', 'HsThread.*', ...) are NOT
-- intercepted and execute normally.
nativeRtsCall :: String -> String -> [OracleValue] -> Heap -> FieldStore
  -> Int -> Either String (Maybe (Heap, FieldStore, Maybe OracleValue))
nativeRtsCall parent mname params heap store pc = case parent of
  "GhcBigNat" -> Just <$> nativeBigNat mname params heap store pc
  "GhcTVar" -> Just <$> nativeTVar mname params heap store pc
  "StmTxn" -> Just <$> nativeStm mname params heap store pc
  "HsExn" -> Just <$> nativeExn mname params heap store pc
  "HsStablePtr" -> Just <$> nativeStable mname params heap store pc
  "CatchFrame" -> Just <$> nativeCatch mname params heap store pc
  "MaskFrame" -> Just <$> nativeMask mname params heap store pc
  "UpdateFrame" -> Just <$> nativeUpdate mname params heap store pc
  "GhcByteArray" | mname `elem` byteArrayAtomics ->
    Just <$> nativeByteArrayAtomic mname params heap store pc
  _ -> Right Nothing

-- | The 'GhcByteArray' word-lane atomics. Their real bodies use
-- @ldelema@ plus @Interlocked@\/@Volatile@, which are outside the
-- decoded subset (managed pointers), so the single-threaded oracle
-- models each as the sequential read-modify-write it is observably
-- equivalent to. See Note [Atomic IntArray Read-Modify-Write] in
-- "JstgToCil".
byteArrayAtomics :: [String]
byteArrayAtomics = ["AtomicRead", "AtomicWrite", "AtomicCas", "AtomicFetch"]

-- | Sequential model of @GhcByteArray.Atomic*@: @AtomicRead arr i@,
-- @AtomicWrite arr i v@, @AtomicCas arr i expected new@ (returns the
-- previously stored word, storing @new@ only on a match), and
-- @AtomicFetch arr i op v@ (returns the previous word; @op@ is
-- 0 add, 1 sub, 2 and, 3 or, 4 xor, 5 nand, wrapping at 64 bits).
-- The word lane is the @buf@ array, the first field of the object.
nativeByteArrayAtomic :: String -> [OracleValue] -> Heap -> FieldStore -> Int
  -> Either String (Heap, FieldStore, Maybe OracleValue)
nativeByteArrayAtomic meth params heap store pc = case (meth, params) of
  ("AtomicRead", [a, i]) -> do
    (_, _, _, old) <- slot a i
    Right (retVal heap store (VInt old))
  ("AtomicWrite", [a, i, v]) -> do
    (bufRef, idx, _, _) <- slot a i
    new <- wordOf v
    heap2 <- store64 bufRef idx new
    Right (retVoid heap2 store)
  ("AtomicCas", [a, i, e, n]) -> do
    (bufRef, idx, _, old) <- slot a i
    expected <- wordOf e
    new <- wordOf n
    heap2 <- if old == expected then store64 bufRef idx new else Right heap
    Right (retVal heap2 store (VInt old))
  ("AtomicFetch", [a, i, o, v]) -> do
    (bufRef, idx, _, old) <- slot a i
    opc <- wordOf o
    operand <- wordOf v
    new <- case opc of
      0 -> Right (old + operand)
      1 -> Right (old - operand)
      2 -> Right (old .&. operand)
      3 -> Right (old .|. operand)
      4 -> Right (old `xorI` operand)
      5 -> Right (complement (old .&. operand))
      _ -> Left ("CilSimOracle: GhcByteArray.AtomicFetch with unknown "
        ++ "operator " ++ show opc ++ " (offset " ++ show pc ++ ")")
    heap2 <- store64 bufRef idx new
    Right (retVal heap2 store (VInt old))
  _ -> Left ("CilSimOracle: GhcByteArray." ++ meth ++ " needs a different "
    ++ "argument shape, found " ++ show (length params) ++ " argument(s)"
    ++ " (offset " ++ show pc ++ ")")
  where
    wordOf :: OracleValue -> Either String Integer
    wordOf (VInt n) = Right n
    wordOf v = Left ("CilSimOracle: GhcByteArray." ++ meth
      ++ " needs an integer, found " ++ show v ++ " (offset " ++ show pc ++ ")")
    wrap64 :: Integer -> Integer
    wrap64 n = ((n + 2 ^ (63 :: Int)) `mod` 2 ^ (64 :: Int)) - 2 ^ (63 :: Int)
    -- | Resolve @(buf reference, slot index, array, stored word)@.
    slot :: OracleValue -> OracleValue -> Either String (Int, Int, SimArray, Integer)
    slot a i = do
      r <- asRef a pc ("GhcByteArray." ++ meth)
      obj <- heapLookup heap r pc ("GhcByteArray." ++ meth)
      bufRef <- case IntMap.elems (soFields obj) of
        (VRef b : _) -> Right b
        _ -> Left ("CilSimOracle: GhcByteArray." ++ meth
          ++ " on an object without a word buffer (offset " ++ show pc ++ ")")
      bufObj <- heapLookup heap bufRef pc ("GhcByteArray." ++ meth)
      arr <- maybe (Left ("CilSimOracle: GhcByteArray." ++ meth
        ++ " buffer is not an array (offset " ++ show pc ++ ")")) Right
        (soArray bufObj)
      n <- wordOf i
      if n < 0 || n >= fromIntegral (saLen arr)
        then Left ("CilSimOracle: array index out of range at GhcByteArray."
          ++ meth ++ " (offset " ++ show pc ++ ")")
        else case IntMap.findWithDefault (VInt 0) (fromIntegral n) (saElems arr) of
          VInt w -> Right (bufRef, fromIntegral n, arr, w)
          VNull -> Right (bufRef, fromIntegral n, arr, 0)
          other -> Left ("CilSimOracle: GhcByteArray." ++ meth
            ++ " found a non-integer word " ++ show other
            ++ " (offset " ++ show pc ++ ")")
    store64 :: Int -> Int -> Integer -> Either String Heap
    store64 bufRef idx w = do
      bufObj <- heapLookup heap bufRef pc ("GhcByteArray." ++ meth)
      arr <- maybe (Left "CilSimOracle: GhcByteArray buffer is not an array")
        Right (soArray bufObj)
      let arr2 = arr { saElems = IntMap.insert idx (VInt (wrap64 w)) (saElems arr) }
      Right heap { hpObjs = IntMap.insert bufRef bufObj { soArray = Just arr2 }
        (hpObjs heap) }

-- | Void native result.
retVoid :: Heap -> FieldStore -> (Heap, FieldStore, Maybe OracleValue)
retVoid h s = (h, s, Nothing)

-- | Value native result.
retVal :: Heap -> FieldStore -> OracleValue
  -> (Heap, FieldStore, Maybe OracleValue)
retVal h s v = (h, s, Just v)

-- | Update the runtime state inside the heap.
withRts :: Heap -> (RtsState -> RtsState) -> Heap
withRts h f = h { hpRts = f (hpRts h) }

-- | Project a BigNat carrier; anything else is loud.
asBig :: OracleValue -> Int -> String -> Either String Integer
asBig (VBigNat a) _ _ = Right a
asBig v pc what = Left ("CilSimOracle: " ++ what
  ++ " needs a BigNat carrier, found " ++ show v
  ++ " (offset " ++ show pc ++ ")")

-- | Project a TVar reference; anything else is loud.
asTVar :: OracleValue -> Int -> String -> Either String Int
asTVar (VRef r) _ _ = Right r
asTVar v pc what = Left ("CilSimOracle: " ++ what
  ++ " needs a TVar reference, found " ++ show v
  ++ " (offset " ++ show pc ++ ")")

-- | Look up a TVar's committed value; unknown references are loud
-- (a read or write through a non-TVar is a model violation, never a
-- default).
committedOf :: RtsState -> Int -> Int -> String
  -> Either String OracleValue
committedOf rts tv pc what =
  case IntMap.lookup tv (rtsTVarCommitted rts) of
    Just v -> Right v
    Nothing -> Left ("CilSimOracle: " ++ what ++ " through unknown TVar "
      ++ show tv ++ " (offset " ++ show pc ++ ")")

-- | Arbitrary-precision carrier arithmetic with Haskell @Integer@
-- semantics. 'BigNatQuotRem', 'BigNatDivMod', and 'BigNatParse' stay
-- loud: pair carriers need verifier field tokens the summary does
-- not expose, and no primop decodes decimal input (kernels show
-- values through 'BigNatShow').
nativeBigNat :: String -> [OracleValue] -> Heap -> FieldStore -> Int
  -> Either String (Heap, FieldStore, Maybe OracleValue)
nativeBigNat meth params heap store pc = case meth of
  "BigNatFromInt64" -> case params of
    [VInt a] -> Right (retVal heap store (VBigNat a))
    _ -> arity 1
  "BigNatAdd" -> binop (+) params
  "BigNatSub" -> binop (-) params
  "BigNatMul" -> binop (*) params
  "BigNatQuot" -> binDivOp quot params
  "BigNatRem" -> binDivOp rem params
  "BigNatGcd" -> binop gcd params
  "BigNatPowMod" -> case params of
    [x, e, m] -> do
      b <- asBig x pc meth
      k <- asBig e pc meth
      d <- asBig m pc meth
      if d == 0
        then Left ("CilSimOracle: " ++ meth ++ " with zero modulus"
          ++ " (offset " ++ show pc ++ ")")
        else if k < 0
          then Left ("CilSimOracle: " ++ meth ++ " with negative exponent"
            ++ " (offset " ++ show pc ++ ")")
          else Right (retVal heap store (VBigNat (powMod k b d)))
    _ -> arity 3
  "BigNatCmp" -> case params of
    [x, y] -> do
      a <- asBig x pc meth
      b <- asBig y pc meth
      Right (retVal heap store (VInt (case compare a b of
        LT -> -1
        EQ -> 0
        GT -> 1)))
    _ -> arity 2
  "BigNatShow" -> case params of
    [x] -> do
      a <- asBig x pc meth
      Right (retVal heap store (VStr (show a)))
    _ -> arity 1
  "BigNatToInt64" -> case params of
    [x] -> do
      a <- asBig x pc meth
      VInt <$> intGuard a >>= \v -> Right (retVal heap store v)
    _ -> arity 1
  "BigNatShiftL" -> binShift shiftL params
  "BigNatShiftR" -> binShift shiftR params
  "BigNatAnd" -> binop (.&.) params
  "BigNatOr" -> binop (.|.) params
  "BigNatXor" -> binop xorI params
  "BigNatToDouble" -> case params of
    [x] -> do
      a <- asBig x pc meth
      Right (retVal heap store (VDouble (fromIntegral a)))
    _ -> arity 1
  _ -> Left ("CilSimOracle: GhcBigNat." ++ meth
    ++ " is not implemented in the oracle (offset " ++ show pc ++ ")")
  where
    arity :: Int -> Either String (Heap, FieldStore, Maybe OracleValue)
    arity n = Left ("CilSimOracle: GhcBigNat." ++ meth ++ " needs "
      ++ show n ++ " argument(s), found " ++ show (length params)
      ++ " (offset " ++ show pc ++ ")")
    binop :: (Integer -> Integer -> Integer) -> [OracleValue]
      -> Either String (Heap, FieldStore, Maybe OracleValue)
    binop op [x, y] = do
      a <- asBig x pc meth
      b <- asBig y pc meth
      Right (retVal heap store (VBigNat (op a b)))
    binop _ _ = arity 2
    binDivOp :: (Integer -> Integer -> Integer) -> [OracleValue]
      -> Either String (Heap, FieldStore, Maybe OracleValue)
    binDivOp op [x, y] = do
      a <- asBig x pc meth
      b <- asBig y pc meth
      if b == 0
        then Left ("CilSimOracle: " ++ meth ++ " division by zero"
          ++ " (offset " ++ show pc ++ ")")
        else Right (retVal heap store (VBigNat (op a b)))
    binDivOp _ _ = arity 2
    binShift :: (Integer -> Int -> Integer) -> [OracleValue]
      -> Either String (Heap, FieldStore, Maybe OracleValue)
    binShift op [x, y] = do
      a <- asBig x pc meth
      n <- asInt y pc (meth ++ " count")
      if n < 0 || n > 1000000
        then Left ("CilSimOracle: " ++ meth ++ " count " ++ show n
          ++ " refused (offset " ++ show pc ++ ")")
        else Right (retVal heap store (VBigNat (op a (fromIntegral n))))
    binShift _ _ = arity 2

-- | Binary modular exponentiation.
powMod :: Integer -> Integer -> Integer -> Integer
powMod e b m
  | e == 0 = 1 `mod` m
  | even e = powMod (e `div` 2) ((b * b) `mod` m) m
  | otherwise = (b * powMod (e - 1) b m) `mod` m

-- | TVar operations over the committed map plus the open
-- transaction log. Reads observe the innermost tentative write
-- first (read-your-writes); writes land tentatively while a
-- transaction is open and commit directly outside one (the
-- @readTVarIO#@\/@writeTVar#@ leniency).
nativeTVar :: String -> [OracleValue] -> Heap -> FieldStore -> Int
  -> Either String (Heap, FieldStore, Maybe OracleValue)
nativeTVar meth params heap store pc = case meth of
  "StmTVarNew" -> case params of
    [val] ->
      let (r, h1) = allocObj "GhcTVar" heap
          h2 = withRts h1 (\rts -> rts { rtsTVarCommitted =
            IntMap.insert r val (rtsTVarCommitted rts) })
      in Right (retVal h2 store (VRef r))
    _ -> arity 1
  "StmTVarRead" -> readTV params
  "StmTVarReadGlobal" -> readTV params
  "StmTVarWrite" -> case params of
    [tvV, val] -> do
      tv <- asTVar tvV pc meth
      rts <- checkTVar tv
      let rts2 = case rtsTxnStack rts of
            [] -> rts { rtsTVarCommitted =
              IntMap.insert tv val (rtsTVarCommitted rts) }
            (f : fs) -> rts { rtsTxnStack =
              f { txnWrites = IntMap.insert tv val (txnWrites f) } : fs }
      Right (retVoid (withRts heap (const rts2)) store)
    _ -> arity 2
  _ -> Left ("CilSimOracle: GhcTVar." ++ meth
    ++ " is not implemented in the oracle (offset " ++ show pc ++ ")")
  where
    arity :: Int -> Either String (Heap, FieldStore, Maybe OracleValue)
    arity n = Left ("CilSimOracle: GhcTVar." ++ meth ++ " needs "
      ++ show n ++ " argument(s), found " ++ show (length params)
      ++ " (offset " ++ show pc ++ ")")
    checkTVar :: Int -> Either String RtsState
    checkTVar tv = do
      let rts = hpRts heap
      _ <- committedOf rts tv pc meth
      Right rts
    readTV :: [OracleValue]
      -> Either String (Heap, FieldStore, Maybe OracleValue)
    readTV [tvV] = do
      tv <- asTVar tvV pc meth
      rts <- checkTVar tv
      Right (retVal heap store (visibleOf rts tv))
    readTV _ = arity 1
    visibleOf :: RtsState -> Int -> OracleValue
    visibleOf rts tv = case [v | f <- rtsTxnStack rts
        , Just v <- [IntMap.lookup tv (txnWrites f)]] of
      (v : _) -> v
      [] -> case IntMap.lookup tv (rtsTVarCommitted rts) of
        Just v -> v
        Nothing -> VNull

-- | Transaction token operations. Committing merges an inner frame
-- into its parent (or flushes to the committed map at the outermost
-- level); discarding drops the frame (the @retry#@ rollback);
-- @StmTxnEnd@ pops a leftover frame if present (idempotent marker).
nativeStm :: String -> [OracleValue] -> Heap -> FieldStore -> Int
  -> Either String (Heap, FieldStore, Maybe OracleValue)
nativeStm meth params heap store pc = case meth of
  "StmTxnNew" -> case params of
    [] ->
      let (r, h1) = allocObj "StmTxn" heap
      in Right (retVal h1 store (VRef r))
    _ -> arity 0
  "StmTxnBegin" -> case params of
    [VRef t] -> Right (retVoid
      (withRts heap (\rts -> rts { rtsTxnStack =
        TxnFrame t IntMap.empty : rtsTxnStack rts })) store)
    [v] -> Left ("CilSimOracle: " ++ meth
      ++ " needs a transaction token, found " ++ show v
      ++ " (offset " ++ show pc ++ ")")
    _ -> arity 1
  "StmTxnCommit" -> case params of
    [VRef t] -> do
      rts <- openTxn "commit"
      (f, fs) <- popTop rts
      if txnToken f /= t
        then Left ("CilSimOracle: StmTxnCommit token mismatch"
          ++ " (offset " ++ show pc ++ ")")
        else Right (retVoid (withRts heap (const (mergeOrFlush rts f fs))) store)
    [v] -> Left ("CilSimOracle: " ++ meth
      ++ " needs a transaction token, found " ++ show v
      ++ " (offset " ++ show pc ++ ")")
    _ -> arity 1
  "StmTxnDiscard" -> case params of
    [VRef t] -> do
      rts <- openTxn "discard"
      (f, fs) <- popTop rts
      if txnToken f /= t
        then Left ("CilSimOracle: StmTxnDiscard token mismatch"
          ++ " (offset " ++ show pc ++ ")")
        else Right (retVoid (withRts heap (const (rts { rtsTxnStack = fs }))) store)
    [v] -> Left ("CilSimOracle: " ++ meth
      ++ " needs a transaction token, found " ++ show v
      ++ " (offset " ++ show pc ++ ")")
    _ -> arity 1
  "StmTxnEnd" -> case params of
    [] -> Right (retVoid
      (withRts heap (\rts -> rts { rtsTxnStack =
        case rtsTxnStack rts of
          [] -> []
          (_ : fs) -> fs })) store)
    _ -> arity 0
  "StmTxnRetry" -> case params of
    [_] ->
      let (r, h1) = allocObj "HsExn" heap
          h2 = withRts h1 (\rts -> rts { rtsExns =
            IntMap.insert r (1, VNull) (rtsExns rts) })
      in Right (retVal h2 store (VRef r))
    _ -> arity 1
  "StmTxnCurrent" -> case params of
    [] ->
      let rts = hpRts heap
      in case rtsTxnStack rts of
        (f : _) -> Right (retVal heap store (VRef (txnToken f)))
        [] ->
          let (r, h1) = allocObj "StmTxn" heap
              h2 = withRts h1 (\s -> s { rtsTxnStack =
                [TxnFrame r IntMap.empty] })
          in Right (retVal h2 store (VRef r))
    _ -> arity 0
  _ -> Left ("CilSimOracle: StmTxn." ++ meth
    ++ " is not implemented in the oracle (offset " ++ show pc ++ ")")
  where
    arity :: Int -> Either String (Heap, FieldStore, Maybe OracleValue)
    arity n = Left ("CilSimOracle: StmTxn." ++ meth ++ " needs "
      ++ show n ++ " argument(s), found " ++ show (length params)
      ++ " (offset " ++ show pc ++ ")")
    openTxn :: String -> Either String RtsState
    openTxn what = case rtsTxnStack (hpRts heap) of
      [] -> Left ("CilSimOracle: StmTxn" ++ what
        ++ " with no open transaction (offset " ++ show pc ++ ")")
      _ -> Right (hpRts heap)
    popTop :: RtsState -> Either String (TxnFrame, [TxnFrame])
    popTop rts = case rtsTxnStack rts of
      [] -> Left "CilSimOracle: internal empty transaction pop"
      (f : fs) -> Right (f, fs)
    mergeOrFlush :: RtsState -> TxnFrame -> [TxnFrame] -> RtsState
    mergeOrFlush rts f fs = case fs of
      [] -> rts { rtsTxnStack = []
        , rtsTVarCommitted =
            IntMap.union (txnWrites f) (rtsTVarCommitted rts) }
      (g : gs) -> rts { rtsTxnStack =
        g { txnWrites = IntMap.union (txnWrites f) (txnWrites g) } : gs }

-- | Exception carriers: minted identities in 'rtsExns' (the
-- oracle's @isinst@ is identity and cannot test family membership,
-- and @brfalse@ cannot branch on a reference, so @HsExnIsExn@ tests
-- membership exactly). Tag @0@ is a synchronous exception, @1@ an
-- STM retry request; @throwTo#@ payloads arrive tag-@0@ through the
-- mask queue.
nativeExn :: String -> [OracleValue] -> Heap -> FieldStore -> Int
  -> Either String (Heap, FieldStore, Maybe OracleValue)
nativeExn meth params heap store pc = case meth of
  "HsExnNew" -> case params of
    [v] ->
      let (r, h1) = allocObj "HsExn" heap
          h2 = withRts h1 (\rts -> rts { rtsExns =
            IntMap.insert r (0, v) (rtsExns rts) })
      in Right (retVal h2 store (VRef r))
    _ -> arity 1
  "HsExnIsExn" -> case params of
    [VRef r] -> Right (retVal heap store
      (VInt (if IntMap.member r (rtsExns (hpRts heap)) then 1 else 0)))
    [_] -> Right (retVal heap store (VInt 0))
    _ -> arity 1
  "HsExnTagOf" -> case params of
    [VRef r] -> case IntMap.lookup r (rtsExns (hpRts heap)) of
      Just (tag, _) -> Right (retVal heap store (VInt tag))
      Nothing -> Left ("CilSimOracle: HsExnTagOf of non-carrier "
        ++ show r ++ " (offset " ++ show pc ++ ")")
    [v] -> Left ("CilSimOracle: HsExnTagOf needs an exception carrier,"
      ++ " found " ++ show v ++ " (offset " ++ show pc ++ ")")
    _ -> arity 1
  "HsExnPayloadOf" -> case params of
    [VRef r] -> case IntMap.lookup r (rtsExns (hpRts heap)) of
      Just (_, v) -> Right (retVal heap store v)
      Nothing -> Left ("CilSimOracle: HsExnPayloadOf of non-carrier "
        ++ show r ++ " (offset " ++ show pc ++ ")")
    [v] -> Left ("CilSimOracle: HsExnPayloadOf needs an exception carrier,"
      ++ " found " ++ show v ++ " (offset " ++ show pc ++ ")")
    _ -> arity 1
  _ -> Left ("CilSimOracle: HsExn." ++ meth
    ++ " is not implemented in the oracle (offset " ++ show pc ++ ")")
  where
    arity :: Int -> Either String (Heap, FieldStore, Maybe OracleValue)
    arity n = Left ("CilSimOracle: HsExn." ++ meth ++ " needs "
      ++ show n ++ " argument(s), found " ++ show (length params)
      ++ " (offset " ++ show pc ++ ")")

-- | Stable pointers: integer keys minted from a dedicated counter
-- (single-capability exact), associated in 'rtsStable'. Freeing an
-- unknown reference is loud.
nativeStable :: String -> [OracleValue] -> Heap -> FieldStore -> Int
  -> Either String (Heap, FieldStore, Maybe OracleValue)
nativeStable meth params heap store pc = case meth of
  "StableNew" -> case params of
    [v] ->
      let rts = hpRts heap
          key = rtsStableNext rts
          (r, h1) = allocObj "HsStablePtr" heap
          h2 = withRts h1 (\s -> s { rtsStableNext = key + 1
            , rtsStable = IntMap.insert r (key, v) (rtsStable s) })
      in Right (retVal h2 store (VRef r))
    _ -> arity 1
  "StableDeRef" -> case params of
    [VRef r] -> case IntMap.lookup r (rtsStable (hpRts heap)) of
      Just (_, v) -> Right (retVal heap store v)
      Nothing -> Left ("CilSimOracle: StableDeRef of unknown pointer "
        ++ show r ++ " (offset " ++ show pc ++ ")")
    [v] -> Left ("CilSimOracle: StableDeRef needs a stable pointer,"
      ++ " found " ++ show v ++ " (offset " ++ show pc ++ ")")
    _ -> arity 1
  "StableFree" -> case params of
    [VRef r] ->
      if IntMap.member r (rtsStable (hpRts heap))
        then Right (retVoid
          (withRts heap (\s -> s { rtsStable =
            IntMap.delete r (rtsStable s) })) store)
        else Left ("CilSimOracle: StableFree of unknown pointer "
          ++ show r ++ " (offset " ++ show pc ++ ")")
    [v] -> Left ("CilSimOracle: StableFree needs a stable pointer,"
      ++ " found " ++ show v ++ " (offset " ++ show pc ++ ")")
    _ -> arity 1
  "StableKeyOf" -> case params of
    [VRef r] -> case IntMap.lookup r (rtsStable (hpRts heap)) of
      Just (key, _) -> Right (retVal heap store (VInt (fromIntegral key)))
      Nothing -> Left ("CilSimOracle: StableKeyOf of unknown pointer "
        ++ show r ++ " (offset " ++ show pc ++ ")")
    [v] -> Left ("CilSimOracle: StableKeyOf needs a stable pointer,"
      ++ " found " ++ show v ++ " (offset " ++ show pc ++ ")")
    _ -> arity 1
  _ -> Left ("CilSimOracle: HsStablePtr." ++ meth
    ++ " is not implemented in the oracle (offset " ++ show pc ++ ")")
  where
    arity :: Int -> Either String (Heap, FieldStore, Maybe OracleValue)
    arity n = Left ("CilSimOracle: HsStablePtr." ++ meth ++ " needs "
      ++ show n ++ " argument(s), found " ++ show (length params)
      ++ " (offset " ++ show pc ++ ")")

-- | Mint a fresh frame serial and push it on the given stack.
pushFrame :: (RtsState -> [Int]) -> (RtsState -> [Int] -> RtsState)
  -> RtsState -> RtsState
pushFrame get put s =
  (put s (rtsFrameNext s : get s)) { rtsFrameNext = rtsFrameNext s + 1 }

-- | Catch frames: explicit-Haskell-stack markers (serial stack; the
-- value-level carrier discipline needs no oracle unwinding, but the
-- frame discipline itself is audited: empty pop and top-level leaks
-- are loud).
nativeCatch :: String -> [OracleValue] -> Heap -> FieldStore -> Int
  -> Either String (Heap, FieldStore, Maybe OracleValue)
nativeCatch meth params heap store pc = case meth of
  "CatchPush" -> case params of
    [] -> Right (retVoid
      (withRts heap (pushFrame rtsCatchStack
        (\s stk -> s { rtsCatchStack = stk }))) store)
    _ -> arity 0
  "CatchPop" -> case params of
    [] -> case rtsCatchStack (hpRts heap) of
      [] -> Left ("CilSimOracle: CatchPop with no catch frame"
        ++ " (offset " ++ show pc ++ ")")
      (_ : stk) -> Right (retVoid
        (withRts heap (\s -> s { rtsCatchStack = stk })) store)
    _ -> arity 0
  _ -> Left ("CilSimOracle: CatchFrame." ++ meth
    ++ " is not implemented in the oracle (offset " ++ show pc ++ ")")
  where
    arity :: Int -> Either String (Heap, FieldStore, Maybe OracleValue)
    arity n = Left ("CilSimOracle: CatchFrame." ++ meth ++ " needs "
      ++ show n ++ " argument(s), found " ++ show (length params)
      ++ " (offset " ++ show pc ++ ")")

-- | Dequeue the oldest pending payload (two-list FIFO): when the
-- front is empty the reversed rear becomes the front in one
-- 'reverse' shared by every dequeue it serves, so total work over
-- any enqueue\/pop sequence is linear. 'Nothing' means no payload
-- is queued (front and rear both empty, the only empty case).
dequeuePending :: RtsState -> Maybe (OracleValue, [OracleValue], [OracleValue])
dequeuePending rts = case normalize (rtsPending rts) (rtsPendingRear rts) of
  ([], _) -> Nothing
  (q : qs, rear) -> Just (q, qs, rear)
  where
    normalize :: [OracleValue] -> [OracleValue]
      -> ([OracleValue], [OracleValue])
    normalize [] rear = (reverse rear, [])
    normalize front rear = (front, rear)

-- | Masking plus the pending-@throwTo#@ queue. Delivery surfaces at
-- safe points (@MaskPop@), never by preemption (@INV-RTS-001@): an
-- empty queue pops to null (the @mask$noq@ path), a queued payload
-- to its object. The queue is a two-list FIFO ('rtsPending' front,
-- oldest first; 'rtsPendingRear' newest first): enqueue is one cons
-- and dequeue amortized one cons, replacing the former append-per
-- -enqueue quadratic, so deeply nested masks stay linear
-- (INV-QUAL-006).
nativeMask :: String -> [OracleValue] -> Heap -> FieldStore -> Int
  -> Either String (Heap, FieldStore, Maybe OracleValue)
nativeMask meth params heap store pc = case meth of
  "MaskDepth" -> case params of
    [] -> Right (retVal heap store
      (VInt (fromIntegral (length (rtsMaskStack (hpRts heap))))))
    _ -> arity 0
  "MaskPush" -> case params of
    [] -> Right (retVoid
      (withRts heap (pushFrame rtsMaskStack
        (\s stk -> s { rtsMaskStack = stk }))) store)
    _ -> arity 0
  "MaskPop" -> case params of
    [] -> do
      let rts = hpRts heap
      case rtsMaskStack rts of
        [] -> Left ("CilSimOracle: MaskPop with no mask frame"
          ++ " (offset " ++ show pc ++ ")")
        (_ : stk) -> case dequeuePending rts of
          Nothing -> Right (retVal
            (withRts heap (\s -> s { rtsMaskStack = stk }))
            store VNull)
          Just (q, front, rear) -> Right (retVal
            (withRts heap (\s -> s { rtsMaskStack = stk
              , rtsPending = front, rtsPendingRear = rear })) store q)
    _ -> arity 0
  "MaskEnqueue" -> case params of
    [v] -> Right (retVoid
      (withRts heap (\s -> s { rtsPendingRear = v : rtsPendingRear s })) store)
    _ -> arity 1
  _ -> Left ("CilSimOracle: MaskFrame." ++ meth
    ++ " is not implemented in the oracle (offset " ++ show pc ++ ")")
  where
    arity :: Int -> Either String (Heap, FieldStore, Maybe OracleValue)
    arity n = Left ("CilSimOracle: MaskFrame." ++ meth ++ " needs "
      ++ show n ++ " argument(s), found " ++ show (length params)
      ++ " (offset " ++ show pc ++ ")")

-- | Update frames: the explicit-Haskell-stack markers the lowerer
-- pushes around each forced region. Popping an empty stack is loud
-- (unbalanced regions are a lowering bug, never a no-op);
-- @UpdateRevertCurrent@ is mark-only by construction — the claiming
-- frame stays balanced for the trailing @UpdatePop@, and the
-- BLACKHOLE revert itself is the RTS-owned 'Thunk.RevertBlackhole'
-- discipline the rts-phase2b leg audits structurally.
nativeUpdate :: String -> [OracleValue] -> Heap -> FieldStore -> Int
  -> Either String (Heap, FieldStore, Maybe OracleValue)
nativeUpdate meth params heap store pc = case meth of
  "UpdatePush" -> case params of
    [v] -> Right (retVoid
      (withRts heap (\s -> s { rtsUpdates = v : rtsUpdates s }))
      store)
    _ -> arity 1
  "UpdatePop" -> case params of
    [] -> case rtsUpdates (hpRts heap) of
      [] -> Left ("CilSimOracle: UpdatePop with no update frame"
        ++ " (offset " ++ show pc ++ ")")
      (_ : us) -> Right (retVoid
        (withRts heap (\s -> s { rtsUpdates = us })) store)
    _ -> arity 0
  "UpdateRevertCurrent" -> case params of
    [] -> Right (retVoid heap store)
    _ -> arity 0
  _ -> Left ("CilSimOracle: UpdateFrame." ++ meth
    ++ " is not implemented in the oracle (offset " ++ show pc ++ ")")
  where
    arity :: Int -> Either String (Heap, FieldStore, Maybe OracleValue)
    arity n = Left ("CilSimOracle: UpdateFrame." ++ meth ++ " needs "
      ++ show n ++ " argument(s), found " ++ show (length params)
      ++ " (offset " ++ show pc ++ ")")

-- ---------------------------------------------------------------------------
-- Public entry points
-- ---------------------------------------------------------------------------

-- | Parse, locate every 'expectedResults' kernel by name, interpret
-- each with 'kernelArgs', and compare against the expected value.
-- Returns the compared pairs; the first mismatch is @Left@ naming the
-- kernel, the actual value, and the expected value.
evalDll :: ByteString -> Either String [(String, OracleValue)]
evalDll bs = do
  ds <- verifyDll bs
  mapM (checkOne bs ds) expectedResults
  where
    checkOne :: ByteString -> DllSummary -> (String, OracleValue)
      -> Either String (String, OracleValue)
    checkOne raw ds (name, want) = do
      got <- runKernel raw ds name (kernelArgs name)
      if got == want
        then Right (name, got)
        else Left ("CilSimOracle: kernel " ++ name ++ " evaluated to "
          ++ show got ++ " (expected " ++ show want ++ ")")

-- | Interpret a single kernel and compare against 'expectedResults'.
-- Returns @True@ on exact match; unknown kernel names are @Left@.
evalKernel :: ByteString -> String -> Either String Bool
evalKernel bs name = do
  ds <- verifyDll bs
  want <- case lookup name expectedResults of
    Nothing -> Left ("CilSimOracle: unknown kernel " ++ name)
    Just w -> Right w
  got <- runKernel bs ds name (kernelArgs name)
  if got == want
    then Right True
    else Left ("CilSimOracle: kernel " ++ name ++ " evaluated to "
      ++ show got ++ " (expected " ++ show want ++ ")")

-- | Interpret one named method with the given integer arguments.
-- @hello@ is structural (see module header) and ignores arguments.
evalMethod :: ByteString -> String -> [Integer] -> Either String OracleValue
evalMethod bs name args = do
  ds <- verifyDll bs
  runKernel bs ds name args

-- ---------------------------------------------------------------------------
-- Kernel dispatch
-- ---------------------------------------------------------------------------

-- | Run one kernel: structural proof for @hello@, interpretation for
-- everything else (first name match in row order wins).
runKernel :: ByteString -> DllSummary -> String -> [Integer]
  -> Either String OracleValue
runKernel raw ds name args
  | eqFoldCaseB9 name "hello" = checkHello raw ds
  | otherwise = do
      codes <- kernelBodies raw ds name
      tryEach codes
  where
    tryEach :: [MethodCode] -> Either String OracleValue
    tryEach [] = Left ("CilSimOracle: no method named " ++ name
      ++ " among: " ++ show (map fst (listMethods ds)))
    tryEach (code : rest) =
      case runBody raw ds code args of
        Right v -> Right v
        Left why -> case rest of
          [] -> Left ("CilSimOracle: kernel " ++ name ++ " failed: " ++ why)
          _ -> tryEach rest

-- | Structural proof for @hello@: some @hello@-named body must contain
-- @ldstr@ plus a @call@ to a @MemberRef@ named @WriteLine@.
checkHello :: ByteString -> DllSummary -> Either String OracleValue
checkHello raw ds = do
  _ <- kernelBodies raw ds "hello" `orCtx` "hello lookup"
  if any (bodyOk ds) [b | b <- dsMethodBodies ds, bodyNamed b]
    then Right (VStr "hello")
    else Left "CilSimOracle: hello has no ldstr+WriteLine body"
  where
    bodyNamed :: MethodBodyInfo -> Bool
    bodyNamed b = any (matchRva (mbiRva b)) (dsMethodDefs ds)
    matchRva :: Word32 -> (Int, Word32, Word32, String) -> Bool
    matchRva rva (_, r, _, nm) = r == rva && isHello nm
    isHello :: String -> Bool
    isHello nm = nm == "hello" || eqFoldCaseB9 nm "hello"
    bodyOk :: DllSummary -> MethodBodyInfo -> Bool
    bodyOk summ b =
      any ((== "ldstr") . diName) (mbiInstrs b)
        && any (isWriteLine summ) (mbiInstrs b)
    isWriteLine :: DllSummary -> DecodedInstr -> Bool
    isWriteLine summ i = diName i == "call" && case diToken i of
      Just tok | tok `shiftR` 24 == 0x0A ->
        memberName summ (fromIntegral (tok .&. 0x00FFFFFF)) == Just "WriteLine"
      _ -> False

-- | @MemberRef@ row name by row id.
memberName :: DllSummary -> Int -> Maybe String
memberName ds rid = case [nm | (r, _, _, nm) <- dsMemberRefs ds, r == rid] of
  (nm : _) -> Just nm
  [] -> Nothing

-- ---------------------------------------------------------------------------
-- Method table: decoded code + signature shape
-- ---------------------------------------------------------------------------

-- | Calling-convention shape parsed from a @MethodDefSig@ blob header.
data SigInfo = SigInfo
  { sigHasThis :: Bool
  , sigParamCount :: Int
  , sigRetVoid :: Bool
  } deriving (Eq, Show)

-- | One decoded EH catch clause: try and handler ranges as
-- absolute body offsets plus lengths, and the catch class token.
-- Only flags-0 (typed catch) clauses decode; filter\/finally\/
-- fault clauses fail closed in 'parseEhClause' (see Note [EH
-- Clause Validation] in "PeCliVerifier" for the full gate).
data EhClause = EhClause
  { ehTryOff :: Int
  , ehTryLen :: Int
  , ehHandlerOff :: Int
  , ehHandlerLen :: Int
  , ehClass :: Word32
  } deriving (Eq, Show)

-- | One decoded method: offset -> (op, instruction size), body size,
-- signature shape, and decoded EH clauses. Branch targets are
-- absolute body offsets.
data MethodCode = MethodCode
  { mcOps :: IntMap.IntMap (Op, Int)
  , mcSize :: Int
  , mcSig :: SigInfo
  , mcEh :: [EhClause]
  } deriving (Eq, Show)

-- | Decode every @MethodDef@ row with a matching name (exact, then
-- case-insensitive), in row order.
kernelBodies :: ByteString -> DllSummary -> String
  -> Either String [MethodCode]
kernelBodies raw ds name = mapM load rows
  where
    rows = [(rva, sigI) | (_, rva, sigI, nm) <- dsMethodDefs ds, matchName nm]
    matchName :: String -> Bool
    matchName nm = nm == name || eqFoldCaseB9 nm name
    load :: (Word32, Word32) -> Either String MethodCode
    load (rva, sigI) = do
      sig <- parseSigHeader (dsBlobHeap ds) sigI name
      decodeMethodCode raw ds rva sig

-- | Parse a @MethodDefSig@ blob header: calling convention byte, then
-- the compressed parameter count, then the return-type lead byte
-- (@0x01@ means @void@). Custom modifiers are not expected in Day-1
-- kernel signatures and are rejected.
parseSigHeader :: ByteString -> Word32 -> String -> Either String SigInfo
parseSigHeader blob sigI ctx = do
  pay <- blobPayload blob sigI ("signature of " ++ ctx)
  if BS.length pay < 2
    then Left ("CilSimOracle: signature of " ++ ctx ++ " is truncated")
    else Right ()
  let cc = BS.index pay 0
  (nparams, p1) <- readCompressedBS pay 1
  if nparams > 64
    then Left ("CilSimOracle: insane parameter count in signature of " ++ ctx)
    else Right ()
  retB <- getAt pay p1 ("signature return type of " ++ ctx)
  if retB == 0x1F || retB == 0x20
    then Left ("CilSimOracle: custom modifiers unsupported in signature of " ++ ctx)
    else Right ()
  Right (SigInfo (cc .&. 0x20 /= 0) (fromIntegral nparams) (retB == 0x01))

-- | Raw payload bytes of one #Blob-heap entry.
blobPayload :: ByteString -> Word32 -> String -> Either String ByteString
blobPayload heap idx ctx = do
  (len, p) <- readCompressedBS heap (fromIntegral idx) `orCtx` ctx
  let endP = p + fromIntegral len
  if endP > BS.length heap
    then Left ("CilSimOracle: " ++ ctx ++ " overruns the #Blob heap")
    else Right (BS.take (fromIntegral len) (BS.drop p heap))

-- | Attach context to an error.
orCtx :: Either String a -> String -> Either String a
orCtx (Left why) ctx = Left ("CilSimOracle: " ++ ctx ++ ": " ++ why)
orCtx ok _ = ok

-- ---------------------------------------------------------------------------
-- Byte readers (total; every failure is Left)
-- ---------------------------------------------------------------------------

getAt :: ByteString -> Int -> String -> Either String Word8
getAt bs o ctx
  | o < 0 || o >= BS.length bs =
      Left ("CilSimOracle: " ++ ctx ++ " offset " ++ show o
        ++ " out of range (size " ++ show (BS.length bs) ++ ")")
  | otherwise = Right (BS.index bs o)

-- | ECMA-335 II.23.2 compressed unsigned integer.
readCompressedBS :: ByteString -> Int -> Either String (Word32, Int)
readCompressedBS bs o = do
  b0 <- getAt bs o "compressed integer"
  if b0 .&. 0x80 == 0
    then Right (fromIntegral b0, o + 1)
    else if b0 .&. 0xC0 == 0x80
      then do
        b1 <- getAt bs (o + 1) "compressed integer"
        Right ((fromIntegral (b0 .&. 0x3F) `shiftL` 8) .|. fromIntegral b1, o + 2)
      else if b0 .&. 0xE0 == 0xC0
        then do
          b1 <- getAt bs (o + 1) "compressed integer"
          b2 <- getAt bs (o + 2) "compressed integer"
          b3 <- getAt bs (o + 3) "compressed integer"
          Right ((fromIntegral (b0 .&. 0x1F) `shiftL` 24)
            .|. (fromIntegral b1 `shiftL` 16)
            .|. (fromIntegral b2 `shiftL` 8)
            .|. fromIntegral b3, o + 4)
        else Left ("CilSimOracle: bad compressed integer lead byte at offset "
          ++ show o)

-- | Map an RVA to a file offset using raw-data-backed section bytes.
rvaToFile :: [SectionInfo] -> Word32 -> Either String Int
rvaToFile secs rva = case filter inRange secs of
  [] -> Left ("CilSimOracle: RVA 0x" ++ showHex32 rva ++ " is not inside any section")
  (s : _) ->
    let delta = rva - secRva s
    in if delta >= secRawSize s
      then Left ("CilSimOracle: RVA 0x" ++ showHex32 rva ++ " lies beyond raw data")
      else Right (fromIntegral (secRawPtr s) + fromIntegral delta)
  where
    inRange :: SectionInfo -> Bool
    inRange s =
      let top = secRva s + max (secVSize s) (secRawSize s)
      in rva >= secRva s && rva < top

showHex32 :: Word32 -> String
showHex32 w = replicate (8 - length s) '0' ++ s
  where
    s = showHexW w ""

showHexW :: Word32 -> String -> String
showHexW 0 acc = if null acc then "0" else acc
showHexW w acc = showHexW (w `shiftR` 4) (hexDigit (w .&. 0xF) : acc)
  where
    hexDigit :: Word32 -> Char
    hexDigit d
      | d < 10 = toEnum (fromIntegral d + fromEnum '0')
      | otherwise = toEnum (fromIntegral d - 10 + fromEnum 'a')

readU16At :: ByteString -> Int -> String -> Either String Word32
readU16At bs o ctx = do
  b0 <- getAt bs o ctx
  b1 <- getAt bs (o + 1) ctx
  Right (fromIntegral b0 .|. (fromIntegral b1 `shiftL` 8))

readU32At :: ByteString -> Int -> String -> Either String Word32
readU32At bs o ctx = do
  b0 <- getAt bs o ctx
  b1 <- getAt bs (o + 1) ctx
  b2 <- getAt bs (o + 2) ctx
  b3 <- getAt bs (o + 3) ctx
  Right (fromIntegral b0 .|. (fromIntegral b1 `shiftL` 8)
    .|. (fromIntegral b2 `shiftL` 16) .|. (fromIntegral b3 `shiftL` 24))

-- ---------------------------------------------------------------------------
-- CIL decoder (Day-1 subset; opcode bytes mirror CilDllWriter)
-- ---------------------------------------------------------------------------

-- | One decoded instruction with immediates resolved.
data Op
  = ONop
  | OLdcI4 Integer
  | OLdcI8 Integer
  | OLdcR8 Double
  | OLdStr Word32
  | OLdNull
  | OLdArg Word32
  | OStArg Word32
  | OLdLoc Word32
  | OStLoc Word32
  | OCall Word32
  | OCallVirt Word32
  | ONewObj Word32
  | ORet
  | OAdd | OSub | OMul | ODiv | ODivUn | ORem | ORemUn
  | OAddOvf | OSubOvf | OMulOvf | OAddOvfUn | OSubOvfUn | OMulOvfUn
  | OConvOvfI4 | OConvOvfU4 | OConvOvfI8 | OConvOvfU8
  | OConvOvfI4Un | OConvOvfU4Un | OConvOvfI8Un | OConvOvfU8Un
  | OAnd | OOr | OXor | OShl | OShr | OShrUn | ONeg | ONot
  | OCeq | OCgt | OCgtUn | OClt | OCltUn
  | OConvI | OConvI1 | OConvI2 | OConvI4 | OConvU1 | OConvU2 | OConvU4 | OConvR
  | OBr Int | OBrTrue Int | OBrFalse Int
  | OBeq Int | OBge Int | OBgeUn Int | OBgt Int | OBgtUn Int
  | OBle Int | OBleUn Int | OBlt Int | OBltUn Int | OBneUn Int
  | OSwitch [Int]
  | ODup | OPop
  | OBox Word32
  | OUnboxAny Word32
  | OLdFld Word32
  | OStFld Word32
  | OLdSFld Word32
  | OStSFld Word32
  | OIsInst Word32
  | OCastClass Word32
  | ONewArr Word32
  | OLdLen
  | OLdElem
  | OStElem
  | OThrow
  | OLeave Int
  deriving (Eq, Show)

-- | Decode one full method body: map the RVA, parse the Tiny\/Fat
-- header, slice the code, and decode every instruction.
decodeMethodCode :: ByteString -> DllSummary -> Word32 -> SigInfo
  -> Either String MethodCode
decodeMethodCode raw ds rva sig = do
  foff <- rvaToFile (dsSections ds) rva
  hdr <- getAt raw foff "method header"
  (codeOff, codeSize, clauses) <-
    if hdr .&. 0x3 == 0x2
      then Right (foff + 1, fromIntegral (hdr `shiftR` 2), [])
      else if hdr .&. 0x3 == 0x3
        then do
          flags <- readU16At raw foff "fat flags"
          if flags .&. 0x3 /= 0x3
            then Left "CilSimOracle: bad fat method header format bits"
            else Right ()
          -- Mask out the header-size nibble (bits 12-15): it is
          -- layout, not flags (ECMA-335 II.25.4.3).
          if (flags .&. 0x0FFF) .&. complement 0x1B /= 0
            then Left "CilSimOracle: unknown fat method header flags"
            else Right ()
          cszW <- readU32At raw (foff + 4) "fat code size"
          let csz = fromIntegral cszW :: Int
          ehs <- if flags .&. 0x08 /= 0
            then parseEhSections raw (align4 (foff + 12 + csz)) csz
            else Right []
          Right (foff + 12, csz, ehs)
        else Left "CilSimOracle: bad method header flags"
  code <- sliceCode raw codeOff codeSize
  pairs <- decodeLoop code codeSize 0 []
  Right (MethodCode (IntMap.fromList pairs) codeSize sig clauses)

-- | Align up to a 4-byte boundary (method data sections start
-- 4-aligned after the code, ECMA-335 II.25.4.4).
align4 :: Int -> Int
align4 n = ((n + 3) `div` 4) * 4

-- | Parse the @MoreSects@ data sections after a fat body: EH-table
-- sections (small or fat clauses, chained by the more-sections
-- bit) only; anything else fails closed. Mirrors the section
-- grammar of "PeCliVerifier" (see Note [EH Clause Validation]
-- there) with the oracle's diagnostic prefix.
parseEhSections :: ByteString -> Int -> Int -> Either String [EhClause]
parseEhSections raw pos codeSize = do
  kind <- getAt raw pos "EH section kind"
  if kind .&. 0x3F /= 0x01
    then Left ("CilSimOracle: unknown method data section kind 0x"
      ++ showHex32 (fromIntegral kind) ++ " at offset " ++ show pos)
    else Right ()
  let isFat = kind .&. 0x40 /= 0
      more = kind .&. 0x80 /= 0
  dataSize <- if isFat
    then do
      b1 <- getAt raw (pos + 1) "EH section size"
      b2 <- getAt raw (pos + 2) "EH section size"
      b3 <- getAt raw (pos + 3) "EH section size"
      Right (fromIntegral b1 + fromIntegral b2 * 256
        + fromIntegral b3 * 65536 :: Int)
    else do
      b1 <- getAt raw (pos + 1) "EH section size"
      Right (fromIntegral b1 :: Int)
  if dataSize < 4 || pos + dataSize > BS.length raw
    then Left ("CilSimOracle: EH section at offset " ++ show pos
      ++ " has bad size " ++ show dataSize)
    else Right ()
  let clauseSize = if isFat then 24 else 12
      area = dataSize - 4
  if area `mod` clauseSize /= 0
    then Left ("CilSimOracle: EH clause area " ++ show area
      ++ " is not a multiple of " ++ show clauseSize)
    else Right ()
  mine <- mapM (\i -> parseEhClause raw isFat
    (pos + 4 + i * clauseSize) codeSize) [0 .. area `div` clauseSize - 1]
  if more
    then do
      rest <- parseEhSections raw (align4 (pos + dataSize)) codeSize
      Right (mine ++ rest)
    else Right mine

-- | Parse one EH clause (12-byte small or 24-byte fat form):
-- flags must be 0 (typed catch -- filter\/finally\/fault refuse
-- here and stay verifier-only), ranges non-empty and in bounds.
parseEhClause :: ByteString -> Bool -> Int -> Int -> Either String EhClause
parseEhClause raw isFat pos codeSize = do
  (flags, tryOff, tryLen, handlerOff, handlerLen, cls) <- if isFat
    then do
      f <- readU32At raw pos "EH clause flags"
      t <- readU32At raw (pos + 4) "EH clause try offset"
      tl <- readU32At raw (pos + 8) "EH clause try length"
      h <- readU32At raw (pos + 12) "EH clause handler offset"
      hl <- readU32At raw (pos + 16) "EH clause handler length"
      c <- readU32At raw (pos + 20) "EH clause class token"
      Right ((fromIntegral f, fromIntegral t, fromIntegral tl
        , fromIntegral h, fromIntegral hl, c) :: (Int, Int, Int, Int, Int, Word32))
    else do
      f <- readU16At raw pos "EH clause flags"
      t <- readU16At raw (pos + 2) "EH clause try offset"
      tlW <- getAt raw (pos + 4) "EH clause try length"
      h <- readU16At raw (pos + 5) "EH clause handler offset"
      hlW <- getAt raw (pos + 7) "EH clause handler length"
      c <- readU32At raw (pos + 8) "EH clause class token"
      Right ((fromIntegral f, fromIntegral t, fromIntegral tlW
        , fromIntegral h, fromIntegral hlW, c) :: (Int, Int, Int, Int, Int, Word32))
  if flags /= 0
    then Left ("CilSimOracle: unsupported EH clause flags " ++ show flags
      ++ " at offset " ++ show pos ++ " (only typed catch decodes)")
    else Right ()
  if tryLen <= 0 || handlerLen <= 0
    || tryOff < 0 || handlerOff < 0
    || tryOff + tryLen > codeSize || handlerOff + handlerLen > codeSize
    then Left ("CilSimOracle: EH clause range out of bounds at offset "
      ++ show pos)
    else Right (EhClause tryOff tryLen handlerOff handlerLen cls)

sliceCode :: ByteString -> Int -> Int -> Either String ByteString
sliceCode bs off size
  | off < 0 || size < 0 || off + size > BS.length bs =
      Left "CilSimOracle: method code range out of file"
  | otherwise = Right (BS.take size (BS.drop off bs))

-- | Decode the whole code range into (offset, (op, size)) pairs.
decodeLoop :: ByteString -> Int -> Int -> [(Int, (Op, Int))]
  -> Either String [(Int, (Op, Int))]
decodeLoop code size off acc
  | off == size = Right (reverse acc)
  | off > size = Left "CilSimOracle: decode offset overshoot"
  | otherwise = do
      (op, total) <- decodeOne code size off
      decodeLoop code size (off + total) ((off, (op, total)) : acc)

-- | Decode one instruction at the given offset; returns (op, size).
decodeOne :: ByteString -> Int -> Int -> Either String (Op, Int)
decodeOne code size off = do
  b <- getAt code off "opcode"
  if b == 0xFE
    then do
      b2 <- getAt code (off + 1) "two-byte opcode"
      decodeTwo b2 (off + 2)
    else decodeSingle b
  where
    need :: Int -> Int -> Either String ()
    need p n =
      if p + n <= size
        then Right ()
        else Left ("CilSimOracle: truncated operand at offset " ++ show p)
    u8 :: Int -> Either String Word32
    u8 p = do
      _ <- need p 1
      v <- getAt code p "operand"
      Right (fromIntegral v)
    i8 :: Int -> Either String Integer
    i8 p = do
      _ <- need p 1
      v <- getAt code p "operand"
      Right (if v < 128 then fromIntegral v else fromIntegral v - 256)
    u16 :: Int -> Either String Word32
    u16 p = do
      _ <- need p 2
      lo <- getAt code p "operand"
      hi <- getAt code (p + 1) "operand"
      Right (fromIntegral lo .|. (fromIntegral hi `shiftL` 8))
    i32 :: Int -> Either String Integer
    i32 p = do
      _ <- need p 4
      b0 <- getAt code p "operand"
      b1 <- getAt code (p + 1) "operand"
      b2 <- getAt code (p + 2) "operand"
      b3 <- getAt code (p + 3) "operand"
      let w = fromIntegral b0 .|. (fromIntegral b1 `shiftL` 8)
            .|. (fromIntegral b2 `shiftL` 16)
            .|. (fromIntegral b3 `shiftL` 24) :: Word32
      Right (if w < 0x80000000 then fromIntegral w else fromIntegral w - 4294967296)
    -- | Little-endian 64-bit two's complement: byte @k@ holds bits
    -- @8*k@ (ECMA-335 immediates are little-endian). A big-endian
    -- fold here decoded @ldc.i8 1@ as 2^56, so every nonzero 64-bit
    -- literal missed its comparison arm (fib(1) fell through to
    -- fib(-1) and descended until the depth guard's @newobj@ fired).
    i64 :: Int -> Either String Integer
    i64 p = do
      _ <- need p 8
      ws <- mapM (\k -> getAt code (p + k) "operand") [0 .. 7]
      let mag = sum (zipWith (\v k -> fromIntegral v `shiftL` (8 * k)) ws [0 :: Int ..])
      Right (if mag < 9223372036854775808 then mag else mag - 18446744073709551616)
    tok :: Int -> Either String Word32
    tok p = do
      _ <- need p 4
      readU32At code p "token"
    br8 :: Int -> Either String Int
    br8 p = do
      d <- i8 p
      Right (off + 2 + fromIntegral d)
    br32 :: Int -> Either String Int
    br32 p = do
      d <- i32 p
      Right (off + 5 + fromIntegral d)
    -- | Single-byte opcodes (bytes mirror CilDllWriter.encodeInstr).
    decodeSingle :: Word8 -> Either String (Op, Int)
    decodeSingle ob = case ob of
      0x00 -> Right (ONop, 1)
      0x02 -> Right (OLdArg 0, 1)
      0x03 -> Right (OLdArg 1, 1)
      0x04 -> Right (OLdArg 2, 1)
      0x05 -> Right (OLdArg 3, 1)
      0x06 -> Right (OLdLoc 0, 1)
      0x07 -> Right (OLdLoc 1, 1)
      0x08 -> Right (OLdLoc 2, 1)
      0x09 -> Right (OLdLoc 3, 1)
      0x0A -> Right (OStLoc 0, 1)
      0x0B -> Right (OStLoc 1, 1)
      0x0C -> Right (OStLoc 2, 1)
      0x0D -> Right (OStLoc 3, 1)
      0x0E -> do
        v <- u8 (off + 1)
        Right (OLdArg v, 2)
      0x10 -> do
        v <- u8 (off + 1)
        Right (OStArg v, 2)
      0x11 -> do
        v <- u8 (off + 1)
        Right (OLdLoc v, 2)
      0x13 -> do
        v <- u8 (off + 1)
        Right (OStLoc v, 2)
      0x14 -> Right (OLdNull, 1)
      0x15 -> Right (OLdcI4 (-1), 1)
      0x16 -> Right (OLdcI4 0, 1)
      0x17 -> Right (OLdcI4 1, 1)
      0x18 -> Right (OLdcI4 2, 1)
      0x19 -> Right (OLdcI4 3, 1)
      0x1A -> Right (OLdcI4 4, 1)
      0x1B -> Right (OLdcI4 5, 1)
      0x1C -> Right (OLdcI4 6, 1)
      0x1D -> Right (OLdcI4 7, 1)
      0x1E -> Right (OLdcI4 8, 1)
      0x1F -> do
        v <- i8 (off + 1)
        Right (OLdcI4 v, 2)
      0x20 -> do
        v <- i32 (off + 1)
        Right (OLdcI4 v, 5)
      0x21 -> do
        v <- i64 (off + 1)
        Right (OLdcI8 v, 9)
      0x25 -> Right (ODup, 1)
      0x26 -> Right (OPop, 1)
      0x28 -> do
        t <- tok (off + 1)
        Right (OCall t, 5)
      0x2A -> Right (ORet, 1)
      0x2B -> OBr <$> br8 (off + 1) >>= \t -> Right (t, 2)
      0x2C -> OBrFalse <$> br8 (off + 1) >>= \t -> Right (t, 2)
      0x2D -> OBrTrue <$> br8 (off + 1) >>= \t -> Right (t, 2)
      0x2E -> OBeq <$> br8 (off + 1) >>= \t -> Right (t, 2)
      0x2F -> OBge <$> br8 (off + 1) >>= \t -> Right (t, 2)
      0x30 -> OBgt <$> br8 (off + 1) >>= \t -> Right (t, 2)
      0x31 -> OBle <$> br8 (off + 1) >>= \t -> Right (t, 2)
      0x32 -> OBlt <$> br8 (off + 1) >>= \t -> Right (t, 2)
      0x33 -> OBneUn <$> br8 (off + 1) >>= \t -> Right (t, 2)
      0x34 -> OBgeUn <$> br8 (off + 1) >>= \t -> Right (t, 2)
      0x35 -> OBgtUn <$> br8 (off + 1) >>= \t -> Right (t, 2)
      0x36 -> OBleUn <$> br8 (off + 1) >>= \t -> Right (t, 2)
      0x37 -> OBltUn <$> br8 (off + 1) >>= \t -> Right (t, 2)
      0x38 -> OBr <$> br32 (off + 1) >>= \t -> Right (t, 5)
      0x39 -> OBrFalse <$> br32 (off + 1) >>= \t -> Right (t, 5)
      0x3A -> OBrTrue <$> br32 (off + 1) >>= \t -> Right (t, 5)
      0x3B -> OBeq <$> br32 (off + 1) >>= \t -> Right (t, 5)
      0x3C -> OBge <$> br32 (off + 1) >>= \t -> Right (t, 5)
      0x3D -> OBgt <$> br32 (off + 1) >>= \t -> Right (t, 5)
      0x3E -> OBle <$> br32 (off + 1) >>= \t -> Right (t, 5)
      0x3F -> OBlt <$> br32 (off + 1) >>= \t -> Right (t, 5)
      0x40 -> OBneUn <$> br32 (off + 1) >>= \t -> Right (t, 5)
      0x41 -> OBgeUn <$> br32 (off + 1) >>= \t -> Right (t, 5)
      0x42 -> OBgtUn <$> br32 (off + 1) >>= \t -> Right (t, 5)
      0x43 -> OBleUn <$> br32 (off + 1) >>= \t -> Right (t, 5)
      0x44 -> OBltUn <$> br32 (off + 1) >>= \t -> Right (t, 5)
      0x45 -> decodeSwitch
      0x22 -> do
        _ <- need (off + 1) 4
        w <- readU32At code (off + 1) "operand"
        Right (OLdcR8 (realToFrac (castWord32ToFloat w)), 5)
      0x23 -> do
        _ <- need (off + 1) 8
        ws <- mapM (\k -> getAt code (off + 1 + k) "operand") [0 .. 7]
        let mag = sum (zipWith (\v k -> fromIntegral v `shiftL` (8 * k)) ws [0 :: Int ..])
        Right (OLdcR8 (castWord64ToDouble mag), 9)
      0x58 -> Right (OAdd, 1)
      0x59 -> Right (OSub, 1)
      0x5A -> Right (OMul, 1)
      0x5B -> Right (ODiv, 1)
      0x5C -> Right (ODivUn, 1)
      0x5D -> Right (ORem, 1)
      0x5E -> Right (ORemUn, 1)
      0x5F -> Right (OAnd, 1)
      0x60 -> Right (OOr, 1)
      0x61 -> Right (OXor, 1)
      0x62 -> Right (OShl, 1)
      0x63 -> Right (OShr, 1)
      0x64 -> Right (OShrUn, 1)
      0x65 -> Right (ONeg, 1)
      0x66 -> Right (ONot, 1)
      0x67 -> Right (OConvI1, 1)
      0x68 -> Right (OConvI2, 1)
      0x69 -> Right (OConvI4, 1)
      0x6A -> Right (OConvI, 1)
      0x6B -> Right (OConvR, 1)
      0x6C -> Right (OConvR, 1)
      0x6D -> Right (OConvU4, 1)
      0x6E -> Right (OConvI, 1)
      0x6F -> do
        t <- tok (off + 1)
        Right (OCallVirt t, 5)
      0x72 -> do
        t <- tok (off + 1)
        Right (OLdStr t, 5)
      0x73 -> do
        t <- tok (off + 1)
        Right (ONewObj t, 5)
      0x74 -> do
        t <- tok (off + 1)
        Right (OCastClass t, 5)
      0x75 -> do
        t <- tok (off + 1)
        Right (OIsInst t, 5)
      0x7A -> Right (OThrow, 1)
      0xDD -> OLeave <$> br32 (off + 1) >>= \t -> Right (t, 5)
      0xDE -> OLeave <$> br8 (off + 1) >>= \t -> Right (t, 2)
      0x7B -> do
        t <- tok (off + 1)
        Right (OLdFld t, 5)
      0x7D -> do
        t <- tok (off + 1)
        Right (OStFld t, 5)
      0x76 -> Right (OConvR, 1)
      0x7E -> do
        t <- tok (off + 1)
        Right (OLdSFld t, 5)
      0x80 -> do
        t <- tok (off + 1)
        Right (OStSFld t, 5)
      0x8C -> do
        t <- tok (off + 1)
        Right (OBox t, 5)
      0x8D -> do
        t <- tok (off + 1)
        Right (ONewArr t, 5)
      0x8E -> Right (OLdLen, 1)
      -- | Complete typed element families (ECMA-335 III): every
      -- @ldelem.*@ short form decodes to 'OLdElem' and every
      -- @stelem.*@ short form to 'OStElem'. The heap stores uniform
      -- 'OracleValue's (integers are unbounded with an int64 guard),
      -- so sub-@int32@ widths are modeled without truncation,
      -- consistent with the rest of the oracle's integer model;
      -- @int32@\/@int64@\/@native int@\/reference widths are exact.
      b | b >= 0x90 && b <= 0x9A -> Right (OLdElem, 1)
      b | b >= 0x9B && b <= 0xA2 -> Right (OStElem, 1)
      0xA5 -> do
        t <- tok (off + 1)
        Right (OUnboxAny t, 5)
      0xD1 -> Right (OConvU2, 1)
      0xD2 -> Right (OConvU1, 1)
      0xD6 -> Right (OAddOvf, 1)
      0xD7 -> Right (OAddOvfUn, 1)
      0xD8 -> Right (OMulOvf, 1)
      0xD9 -> Right (OMulOvfUn, 1)
      0xDA -> Right (OSubOvf, 1)
      0xDB -> Right (OSubOvfUn, 1)
      0xB7 -> Right (OConvOvfI4, 1)
      0xB8 -> Right (OConvOvfU4, 1)
      0xB9 -> Right (OConvOvfI8, 1)
      0xBA -> Right (OConvOvfU8, 1)
      0x84 -> Right (OConvOvfI4Un, 1)
      0x88 -> Right (OConvOvfU4Un, 1)
      0x85 -> Right (OConvOvfI8Un, 1)
      0x89 -> Right (OConvOvfU8Un, 1)
      _ -> Left ("CilSimOracle: unsupported opcode 0x" ++ showHex32 (fromIntegral ob)
        ++ " at offset " ++ show off)
    -- | @switch@: u32 count followed by count i32 deltas; targets are
    -- relative to the end of the instruction.
    decodeSwitch :: Either String (Op, Int)
    decodeSwitch = do
      let p = off + 1
      _ <- need p 4
      nW <- readU32At code p "switch count"
      if nW > 0x10000
        then Left "CilSimOracle: insane switch case count"
        else Right ()
      let n = fromIntegral nW :: Int
      _ <- need (p + 4) (n * 4)
      let base = off + 1 + 4 + n * 4
      deltas <- mapM (\k -> i32 (p + 4 + k * 4)) [0 .. n - 1]
      Right (OSwitch (map (\d -> base + fromIntegral d) deltas), 1 + 4 + n * 4)
    -- | Two-byte @0xFE@ opcodes.
    decodeTwo :: Word8 -> Int -> Either String (Op, Int)
    decodeTwo b2 p = case b2 of
      0x01 -> Right (OCeq, 2)
      0x02 -> Right (OCgt, 2)
      0x03 -> Right (OCgtUn, 2)
      0x04 -> Right (OClt, 2)
      0x05 -> Right (OCltUn, 2)
      0x09 -> do
        v <- u16 p
        Right (OLdArg v, 4)
      0x0A -> Left "CilSimOracle: ldarga (managed pointers) unsupported"
      0x0B -> do
        v <- u16 p
        Right (OStArg v, 4)
      0x0C -> do
        v <- u16 p
        Right (OLdLoc v, 4)
      0x0D -> Left "CilSimOracle: ldloca (managed pointers) unsupported"
      0x0E -> do
        v <- u16 p
        Right (OStLoc v, 4)
      0x12 -> Left "CilSimOracle: unaligned. prefix unsupported"
      0x13 -> skipPrefix "volatile."
      0x14 -> skipPrefix "tail."
      0x16 -> skipPrefix "constrained."
      0x19 -> skipPrefix "no."
      0x1E -> skipPrefix "readonly."
      _ -> Left ("CilSimOracle: unsupported two-byte opcode 0xFE"
        ++ showHex32 (fromIntegral b2) ++ " at offset " ++ show off)
      where
        -- | Prefix: decode the following instruction at @p@; it runs
        -- with identical result semantics (tail calls included).
        skipPrefix :: String -> Either String (Op, Int)
        skipPrefix _ = do
          (op, total) <- decodeOne code size p
          Right (op, total + 2)

-- ---------------------------------------------------------------------------
-- Interpreter (explicit frame stack; constant host stack)
-- ---------------------------------------------------------------------------

-- | One interpreter frame. 'frThis' holds the instance reference
-- for instance methods (slot 0); 'frIsCtor' marks frames entered by
-- 'ONewObj' and names the allocated reference, which a void return
-- delivers to the caller (a plain void call pushes nothing, per CIL).
data Frame = Frame
  { frCode :: MethodCode
  , frPc :: Int
  , frStack :: [OracleValue]
  , frLocals :: IntMap.IntMap OracleValue
  , frArgs :: IntMap.IntMap OracleValue
  , frHasThis :: Bool
  , frThis :: Maybe OracleValue
  , frIsCtor :: Maybe Int
  } deriving (Eq, Show)

-- | Static-field store (token -> value), threaded through the machine.
type FieldStore = IntMap.IntMap OracleValue

-- | Run one decoded body with the given integer arguments.
runBody :: ByteString -> DllSummary -> MethodCode -> [Integer]
  -> Either String OracleValue
runBody raw ds code args = do
  env <- buildEnv raw ds
  let sig = mcSig code
      argc = sigParamCount sig
  if length args < argc
    then Left ("CilSimOracle: need " ++ show argc ++ " argument(s), got "
      ++ show (length args))
    else Right ()
  let argMap = IntMap.fromList (zip [0 ..] (map VInt args))
  machine fuelBound env ds IntMap.empty emptyHeap
    [Frame code 0 [] IntMap.empty argMap (sigHasThis sig) Nothing Nothing]

-- | Decode every @MethodDef@ body once: row id -> code. Bodies
-- outside the decoded subset (RTS helpers using managed-pointer or
-- indirect opcodes such as @ldflda@\/@stind@, or generic external
-- calls) are skipped here; calling one fails loudly at execution
-- instead. Kernel entry bodies are always decoded strictly by
-- 'kernelBodies' first, so a kernel that itself leaves the subset
-- still fails loudly.
buildEnv :: ByteString -> DllSummary -> Either String (IntMap.IntMap MethodCode)
buildEnv raw ds = do
  pairLists <- mapM load (dsMethodDefs ds)
  Right (IntMap.fromList (concat pairLists))
  where
    load :: (Int, Word32, Word32, String) -> Either String [(Int, MethodCode)]
    load (rid, rva, sigI, nm) = do
      sig <- parseSigHeader (dsBlobHeap ds) sigI nm
      case decodeMethodCode raw ds rva sig of
        Left _ -> Right []
        Right code -> Right [(rid, code)]

-- | Trampoline: strict fuel, explicit frame list, threaded static
-- fields and object heap. Everything is tail-called, so host-stack
-- use stays constant no matter how deep the kernels recurse.
machine :: Int -> IntMap.IntMap MethodCode -> DllSummary -> FieldStore
  -> Heap -> [Frame] -> Either String OracleValue
machine fuel env ds store heap frames
  | fuel <= 0 = Left "CilSimOracle: fuel exhausted"
  | otherwise = case frames of
      [] -> Left "CilSimOracle: fell off the frame stack"
      (fr : rest) -> stepOne env ds store heap fr rest fuel

-- | Execute one instruction.
stepOne :: IntMap.IntMap MethodCode -> DllSummary -> FieldStore -> Heap
  -> Frame -> [Frame] -> Int -> Either String OracleValue
stepOne env ds store heap fr rest fuel = do
  let code = frCode fr
      fuel1 = fuel - 1
  (op, isize) <- case IntMap.lookup (frPc fr) (mcOps code) of
    Nothing -> Left ("CilSimOracle: no instruction at offset "
      ++ show (frPc fr))
    Just pair -> Right pair
  let next :: Frame -> [Frame] -> Either String OracleValue
      next fr2 rest2 = machine fuel1 env ds store heap (fr2 : rest2)
      nextStore :: FieldStore -> Frame -> [Frame] -> Either String OracleValue
      nextStore store2 fr2 rest2 = machine fuel1 env ds store2 heap (fr2 : rest2)
      nextHeap :: Heap -> Frame -> [Frame] -> Either String OracleValue
      nextHeap heap2 fr2 rest2 = machine fuel1 env ds store heap2 (fr2 : rest2)
      advance :: [OracleValue] -> Either String OracleValue
      advance stack2 = next (fr { frPc = frPc fr + isize, frStack = stack2 }) rest
      jumpTo :: Int -> [OracleValue] -> Either String OracleValue
      jumpTo t stack2 =
        if IntMap.member t (mcOps (frCode fr))
          then next (fr { frPc = t, frStack = stack2 }) rest
          else Left ("CilSimOracle: branch target " ++ show t
            ++ " is not an instruction boundary")
      condJump :: Int -> [OracleValue]
        -> (OracleValue -> Either String Bool) -> Int -> Int
        -> Either String OracleValue
      condJump pc stack test t isize2 = do
        (v, stack2) <- pop1 stack pc "brcond"
        taken <- test v
        if taken
          then jumpTo t stack2
          else next (fr { frPc = pc + isize2, frStack = stack2 }) rest
      condJump2 :: Int -> [OracleValue] -> (Integer -> Integer -> Bool) -> Int
        -> Int -> Bool -> Either String OracleValue
      condJump2 pc stack test t isize2 isUn = do
        (b, stack2) <- popInt stack pc "brcond2"
        (a, stack3) <- popInt stack2 pc "brcond2"
        let ok = if isUn then test (toU64 a) (toU64 b) else test a b
        if ok
          then jumpTo t stack3
          else next (fr { frPc = pc + isize2, frStack = stack3 }) rest
      doCall :: Word32 -> Either String OracleValue
      doCall callee = do
        let table = callee `shiftR` 24
            rid = fromIntegral (callee .&. 0x00FFFFFF) :: Int
        case table of
          0x06 -> case IntMap.lookup rid env of
            Nothing -> doByteArrayAtomic rid
            Just calleeCode -> do
              let sig = mcSig calleeCode
                  pops = sigParamCount sig + (if sigHasThis sig then 1 else 0)
              (revArgs, stack2) <- popN pops (frStack fr) (frPc fr) "call"
              let argVals = reverse revArgs
                  params = if sigHasThis sig then drop 1 argVals else argVals
              thisV <- case (sigHasThis sig, argVals) of
                (False, _) -> Right Nothing
                (True, t : _) -> case t of
                  VRef _ -> Right (Just t)
                  VNull -> Left ("CilSimOracle: null 'this' at call to row "
                    ++ show rid ++ " (offset " ++ show (frPc fr) ++ ")")
                  _ -> Left ("CilSimOracle: instance call needs an object "
                    ++ "reference, found " ++ show t
                    ++ " (offset " ++ show (frPc fr) ++ ")")
                (True, []) -> Left "CilSimOracle: internal empty instance call"
              if length params /= sigParamCount sig
                then Left "CilSimOracle: internal argument count mismatch"
                else Right ()
              mname <- methodDefName ds rid
              let parent = shortParent (lookupParent ds rid)
              intercepted <- nativeRtsCall parent mname params heap store
                (frPc fr)
              case intercepted of
                Just (heap2, store2, mret) -> do
                  let caller = fr { frPc = frPc fr + isize
                    , frStack = maybe stack2 (: stack2) mret }
                  machine fuel1 env ds store2 heap2 (caller : rest)
                Nothing -> do
                  let argMap = IntMap.fromList (zip [0 ..] params)
                      calleeFr = Frame calleeCode 0 [] IntMap.empty argMap
                        (sigHasThis sig) thisV Nothing
                      caller = fr { frPc = frPc fr + isize, frStack = stack2 }
                  machine fuel1 env ds store heap (calleeFr : caller : rest)
          0x0A -> doFrameworkLeaf rid
          _ -> Left ("CilSimOracle: external call to token 0x"
            ++ showHex32 callee
            ++ " is unsupported (Day-1 kernels call only same-DLL methods)")
      -- | The 'GhcByteArray' word-lane atomics have bodies outside the
      -- decoded subset (managed pointers), so they are absent from
      -- the method environment; model them natively here, falling
      -- through to 'doThunkNative' for every other body-less callee.
      doByteArrayAtomic :: Int -> Either String OracleValue
      doByteArrayAtomic rid = do
        mname <- methodDefName ds rid
        let parent = shortParent (lookupParent ds rid)
            arity = case mname of
              "AtomicRead" -> 2
              "AtomicWrite" -> 3
              _ -> 4 :: Int
        if parent /= "GhcByteArray" || mname `notElem` byteArrayAtomics
          then doThunkNative rid
          else do
            (revArgs, stack2) <- popN arity (frStack fr) (frPc fr) "call"
            (heap2, _, mret) <- nativeByteArrayAtomic mname (reverse revArgs)
              heap store (frPc fr)
            nextHeap heap2 (fr { frPc = frPc fr + isize
              , frStack = maybe stack2 (: stack2) mret }) rest
      doThunkNative :: Int -> Either String OracleValue
      doThunkNative rid = do
        mname <- methodDefName ds rid
        case mname of
          "Publish" -> do
            (val, s2) <- pop1 (frStack fr) (frPc fr) "Thunk.Publish"
            (o, s3) <- pop1 s2 (frPc fr) "Thunk.Publish"
            r <- asRef o (frPc fr) "Thunk.Publish"
            obj <- heapLookup heap r (frPc fr) "Thunk.Publish"
            let fkey = case IntMap.keys (soFields obj) of
                  (k : _) -> k
                  [] -> 0
                obj2 = obj { soFields = IntMap.insert fkey val (soFields obj) }
                heap2 = heap { hpObjs = IntMap.insert r obj2 (hpObjs heap) }
            nextHeap heap2 (fr { frPc = frPc fr + isize, frStack = s3 }) rest
          "Evaluate" -> do
            (o, s2) <- pop1 (frStack fr) (frPc fr) "Thunk.Evaluate"
            r <- asRef o (frPc fr) "Thunk.Evaluate"
            obj <- heapLookup heap r (frPc fr) "Thunk.Evaluate"
            case IntMap.elems (soFields obj) of
              (val : _) -> next (fr { frPc = frPc fr + isize, frStack = val : s2 }) rest
              [] -> Left "CilSimOracle: Thunk.Evaluate on uninitialized Thunk"
          _ -> Left ("CilSimOracle: call to unknown MethodDef row " ++ show rid)
      -- | Framework synchronization leaves (see Note [Blocking MVar
      -- Takes] in 'GhcClrRtsGen'): the single-threaded oracle holds
      -- no lock, so 'Enter'/'Exit'/'Pulse'/'PulseAll' are no-ops and
      -- 'Wait' reports an immediate spurious wakeup ('VInt 1'); the
      -- caller's recheck loop decides. 'Yield' (zero arguments, bool
      -- result) reports @1@ and 'Sleep' (one int argument, void) is
      -- an immediate return: the oracle has no wall clock, so pacing
      -- never changes the observed value. Matching is exact on method
      -- name, arity, and voidness; anything else falls through to
      -- 'doBaseCtor' and its loud refusal.
      doFrameworkLeaf :: Int -> Either String OracleValue
      doFrameworkLeaf rid = do
        (_, sigI, mname) <- memberRefRow ds rid
        case mname of
          _ | mname `elem` ["Enter", "Exit", "Pulse", "PulseAll"] -> do
            sig <- parseSigHeader (dsBlobHeap ds) sigI
              ("framework leaf MemberRef " ++ show rid)
            if sigParamCount sig /= 1 || not (sigRetVoid sig)
              then doBaseCtor rid
              else do
                (_, stack2) <- popN 1 (frStack fr) (frPc fr) "call"
                next (fr { frPc = frPc fr + isize, frStack = stack2 }) rest
          "Wait" -> do
            sig <- parseSigHeader (dsBlobHeap ds) sigI
              ("framework leaf MemberRef " ++ show rid)
            if sigParamCount sig /= 1 || sigRetVoid sig
              then doBaseCtor rid
              else do
                (_, stack2) <- popN 1 (frStack fr) (frPc fr) "call"
                next (fr { frPc = frPc fr + isize
                  , frStack = VInt 1 : stack2 }) rest
          "Yield" -> do
            sig <- parseSigHeader (dsBlobHeap ds) sigI
              ("framework leaf MemberRef " ++ show rid)
            if sigParamCount sig /= 0 || sigRetVoid sig
              then doBaseCtor rid
              else next (fr { frPc = frPc fr + isize
                , frStack = VInt 1 : frStack fr }) rest
          "Sleep" -> do
            sig <- parseSigHeader (dsBlobHeap ds) sigI
              ("framework leaf MemberRef " ++ show rid)
            if sigParamCount sig /= 1 || not (sigRetVoid sig)
              then doBaseCtor rid
              else do
                (_, stack2) <- popN 1 (frStack fr) (frPc fr) "call"
                next (fr { frPc = frPc fr + isize, frStack = stack2 }) rest
          _ -> doBaseCtor rid
      -- | An external @.ctor@ call is a base-constructor no-op: Day-1
      -- @.ctor@ bodies only chain to @System.Object@\/@System.Exception@
      -- (zero arguments), which initialize nothing the oracle reads.
      -- Any other external call, and any external constructor taking
      -- arguments, fails loudly.
      doBaseCtor :: Int -> Either String OracleValue
      doBaseCtor rid = do
        (_, sigI, mname) <- memberRefRow ds rid
        if mname /= ".ctor"
          then Left ("CilSimOracle: external call to token 0x"
            ++ showHex32 (0x0A000000 .|. fromIntegral rid)
            ++ " is unsupported (Day-1 kernels call only same-DLL methods)")
          else do
            sig <- parseSigHeader (dsBlobHeap ds) sigI
              ("base constructor MemberRef " ++ show rid)
            if sigParamCount sig /= 0
              then Left ("CilSimOracle: external constructor with arguments "
                ++ "is unsupported (MemberRef " ++ show rid ++ ")")
              else Right ()
            let pops = sigParamCount sig + (if sigHasThis sig then 1 else 0)
            (_, stack2) <- popN pops (frStack fr) (frPc fr) "call"
            next (fr { frPc = frPc fr + isize, frStack = stack2 }) rest
      -- | Allocate a fresh heap object and run its constructor:
      -- same-DLL @.ctor@ bodies execute with @this@ bound to the new
      -- reference (a void return delivers the reference, not 'VUnit');
      -- external @.ctor@ sentinels (the Day-1 zero-argument
      -- @System.Object@\/@System.Exception@ bases) allocate an empty
      -- object with no code to run. Anything else fails loudly.
      doNewObj :: Word32 -> Either String OracleValue
      doNewObj token = do
        let table = token `shiftR` 24
            rid = fromIntegral (token .&. 0x00FFFFFF) :: Int
        case table of
          0x06 -> do
            calleeCode <- case IntMap.lookup rid env of
              Nothing -> Left ("CilSimOracle: newobj to unknown MethodDef row "
                ++ show rid)
              Just c -> Right c
            mname <- methodDefName ds rid
            if mname /= ".ctor"
              then Left ("CilSimOracle: newobj to non-constructor MethodDef "
                ++ show rid ++ " (" ++ mname ++ ")")
              else Right ()
            let sig = mcSig calleeCode
            if not (sigHasThis sig) || not (sigRetVoid sig)
              then Left ("CilSimOracle: newobj target has a bad shape "
                ++ "(MethodDef " ++ show rid ++ ")")
              else Right ()
            (revArgs, stack2) <- popN (sigParamCount sig)
              (frStack fr) (frPc fr) "newobj"
            let (r, heap2) = allocObj
                  ("MethodDef " ++ show rid ++ " " ++ mname) heap
                argMap = IntMap.fromList (zip [0 ..] (reverse revArgs))
                ctorFr = Frame calleeCode 0 [] IntMap.empty argMap
                  True (Just (VRef r)) (Just r)
                caller = fr { frPc = frPc fr + isize, frStack = stack2 }
            machine fuel1 env ds store heap2 (ctorFr : caller : rest)
          0x0A -> do
            (_, sigI, mname) <- memberRefRow ds rid
            if mname /= ".ctor"
              then Left ("CilSimOracle: newobj to non-constructor MemberRef "
                ++ show rid ++ " (" ++ mname ++ ")")
              else Right ()
            sig <- parseSigHeader (dsBlobHeap ds) sigI
              ("newobj MemberRef " ++ show rid)
            if sigParamCount sig /= 0
              then Left ("CilSimOracle: external constructor with arguments "
                ++ "is unsupported (MemberRef " ++ show rid ++ ")")
              else Right ()
            let (r, heap2) = allocObj
                  ("MemberRef " ++ show rid ++ " " ++ mname) heap
                caller = fr { frPc = frPc fr + isize
                  , frStack = VRef r : frStack fr }
            nextHeap heap2 caller rest
          _ -> Left ("CilSimOracle: newobj token 0x" ++ showHex32 token
            ++ " is not a MethodDef/MemberRef token")
      -- Top-level audit: a return that leaks catch\/mask frames
      -- strands explicit-Haskell-stack state the caller can never
      -- pop; that is a lowering bug, never a pass.
      checkTop :: Either String ()
      checkTop =
        let rts = hpRts heap
            nc = length (rtsCatchStack rts)
            nm = length (rtsMaskStack rts)
        in if nc == 0 && nm == 0 then Right ()
           else Left ("CilSimOracle: unbalanced explicit Haskell stack"
             ++ " at top-level return (catch frames=" ++ show nc
             ++ ", mask frames=" ++ show nm ++ ")")
      -- | Explicit-stack EH unwind (INV-STACK-001\/005): pop the
      -- thrown value, then walk the frame list innermost-first --
      -- a tail loop over the heap-resident frames, never the host
      -- call stack -- looking for the innermost clause whose try
      -- range contains the faulting offset (the @throw@ offset in
      -- the top frame; the last call-instruction byte @pc-1@ in
      -- caller frames, whose @pc@ already points past the call).
      -- The handler starts with the thrown value as its only stack
      -- entry (writer-seeded depth 1); exhausted frames are loud.
      -- RTS serial stacks (catch\/mask) are not auto-popped: the
      -- handler pops them explicitly, and 'checkTop' still audits
      -- the balance at a top-level return.
      doThrow :: Either String OracleValue
      doThrow = do
        (v, _) <- pop1 (frStack fr) (frPc fr) "throw"
        unwind v True (fr : rest)
        where
          unwind :: OracleValue -> Bool -> [Frame]
            -> Either String OracleValue
          unwind _ _ [] = Left ("CilSimOracle: uncaught throw of "
            ++ "value with no enclosing EH clause")
          unwind v isTop (f : fs) = case innermost (faultPc isTop f) (mcEh (frCode f)) of
            Just c
              | IntMap.member (ehHandlerOff c) (mcOps (frCode f)) ->
                  machine fuel1 env ds store heap
                    (f { frPc = ehHandlerOff c, frStack = [v] } : fs)
              | otherwise -> Left ("CilSimOracle: EH handler offset "
                ++ show (ehHandlerOff c)
                ++ " is not an instruction boundary")
            Nothing -> unwind v False fs
          faultPc :: Bool -> Frame -> Int
          faultPc True f = frPc f
          faultPc False f = frPc f - 1
          innermost :: Int -> [EhClause] -> Maybe EhClause
          innermost pc = foldl step Nothing
            where
              step :: Maybe EhClause -> EhClause -> Maybe EhClause
              step acc c
                | ehTryOff c <= pc && pc < ehTryOff c + ehTryLen c =
                    case acc of
                      Just a | ehTryLen a <= ehTryLen c -> Just a
                      _ -> Just c
                | otherwise = acc
      doReturn :: Either String OracleValue
      doReturn = do
        let wantVoid = sigRetVoid (mcSig (frCode fr))
        case (wantVoid, frStack fr) of
          (True, []) -> case frIsCtor fr of
            Just r -> deliver (VRef r)
            -- A plain void call pushes nothing (CIL fidelity): resuming
            -- the caller with an extra unit would unbalance every
            -- caller, including void-to-void chains like
            -- @SetByte@-into-@SetWord@. Only a top-level void entry
            -- reports 'VUnit'.
            Nothing -> case rest of
              [] -> checkTop >> Right VUnit
              (caller : rest2) ->
                machine fuel1 env ds store heap (caller : rest2)
          (False, [v]) -> deliver v
          (True, stackV) -> Left ("CilSimOracle: void ret with "
            ++ show (length stackV) ++ " value(s) on the stack")
          (False, stackV) -> Left ("CilSimOracle: ret with "
            ++ show (length stackV) ++ " value(s) on the stack (need 1)")
      deliver :: OracleValue -> Either String OracleValue
      deliver v = do
        _ <- case v of
          VInt a -> intGuard a
          _ -> Right 0
        case rest of
          [] -> checkTop >> Right v
          (caller : rest2) ->
            machine fuel1 env ds store heap
              (caller { frStack = v : frStack caller } : rest2)
  case op of
    ONop -> advance (frStack fr)
    OLdcI4 v -> advance (VInt v : frStack fr)
    OLdcI8 v -> advance (VInt v : frStack fr)
    OLdcR8 v -> advance (VDouble v : frStack fr)
    OLdStr _ -> Left "CilSimOracle: ldstr outside hello is unsupported"
    OLdNull -> advance (VNull : frStack fr)
    OLdArg i -> do
      v <- lookupArg fr (frPc fr) i
      advance (v : frStack fr)
    OStArg i -> do
      (v, stack2) <- pop1 (frStack fr) (frPc fr) "starg"
      if frHasThis fr && i == 0
        then next (fr { frPc = frPc fr + isize, frStack = stack2
          , frThis = Just v }) rest
        else next (fr { frPc = frPc fr + isize, frStack = stack2
          , frArgs = IntMap.insert (fromIntegral (if frHasThis fr then i - 1 else i))
              v (frArgs fr) }) rest
    OLdLoc i -> do
      let v = IntMap.findWithDefault (VInt 0) (fromIntegral i) (frLocals fr)
      advance (v : frStack fr)
    OStLoc i -> do
      (v, stack2) <- pop1 (frStack fr) (frPc fr) "stloc"
      next (fr { frPc = frPc fr + isize, frStack = stack2
               , frLocals = IntMap.insert (fromIntegral i) v (frLocals fr) }) rest
    OCall callee -> doCall callee
    OCallVirt callee -> doCall callee
    ONewObj token -> doNewObj token
    OThrow -> doThrow
    -- ECMA-335 @leave@: branch with the operand stack cleared; the
    -- writer's region shape keeps live results in locals, so the
    -- cleared depth is the depth every merge at the target expects.
    OLeave t -> jumpTo t []
    ORet -> doReturn
    OAdd -> wrapArith advance (frPc fr) (frStack fr) (+) (+) "add"
    OSub -> wrapArith advance (frPc fr) (frStack fr) (-) (-) "sub"
    OMul -> mulWrap advance (frPc fr) (frStack fr)
    OAddOvf -> checkedArith advance (frPc fr) (frStack fr) True (+) "add.ovf"
    OSubOvf -> checkedArith advance (frPc fr) (frStack fr) True (-) "sub.ovf"
    OMulOvf -> checkedArith advance (frPc fr) (frStack fr) True (*) "mul.ovf"
    OAddOvfUn -> checkedArith advance (frPc fr) (frStack fr) False (+) "add.ovf.un"
    OSubOvfUn -> checkedArith advance (frPc fr) (frStack fr) False (-) "sub.ovf.un"
    OMulOvfUn -> checkedArith advance (frPc fr) (frStack fr) False (*) "mul.ovf.un"
    OConvOvfI4 -> checkedConvD advance (frPc fr) (frStack fr) 32 True False "conv.ovf.i4"
    OConvOvfU4 -> checkedConvD advance (frPc fr) (frStack fr) 32 False False "conv.ovf.u4"
    OConvOvfI8 -> checkedConvD advance (frPc fr) (frStack fr) 64 True False "conv.ovf.i8"
    OConvOvfU8 -> checkedConvD advance (frPc fr) (frStack fr) 64 False False "conv.ovf.u8"
    OConvOvfI4Un -> checkedConvD advance (frPc fr) (frStack fr) 32 True True "conv.ovf.i4.un"
    OConvOvfU4Un -> checkedConvD advance (frPc fr) (frStack fr) 32 False True "conv.ovf.u4.un"
    OConvOvfI8Un -> checkedConvD advance (frPc fr) (frStack fr) 64 True True "conv.ovf.i8.un"
    OConvOvfU8Un -> checkedConvD advance (frPc fr) (frStack fr) 64 False True "conv.ovf.u8.un"
    ODiv -> guardedDivD advance (frPc fr) (frStack fr) quot (/) "div"
    ODivUn -> divUn advance (frPc fr) (frStack fr) quot "div.un"
    ORem -> guardedDiv advance (frPc fr) (frStack fr) rem "rem"
    ORemUn -> divUn advance (frPc fr) (frStack fr) rem "rem.un"
    OAnd -> arith advance (frPc fr) (frStack fr) (.&.) "and"
    OOr -> arith advance (frPc fr) (frStack fr) (.|.) "or"
    OXor -> arith advance (frPc fr) (frStack fr) xorI "xor"
    OShl -> shiftWrap advance (frPc fr) (frStack fr) "shl"
    OShr -> shift advance (frPc fr) (frStack fr) shiftR "shr"
    OShrUn -> shiftUn advance (frPc fr) (frStack fr) "shr.un"
    ONeg -> do
      (v, stack2) <- pop1 (frStack fr) (frPc fr) "neg"
      w <- case v of
        VInt a -> Right (VInt (fromU64 (toU64 (negate a))))  -- wraps: neg minBound
        VDouble a -> Right (VDouble (negate a))
        _ -> Left ("CilSimOracle: neg needs a number, found "
          ++ show v ++ " (offset " ++ show (frPc fr) ++ ")")
      advance (w : stack2)
    ONot -> do
      (a, stack2) <- popInt (frStack fr) (frPc fr) "not"
      g <- intGuard (complementI a)
      advance (VInt g : stack2)
    -- | Reference equality shares the instruction: equal integers,
    -- identical references, and null-against-null compare true; a null
    -- against a live reference compares false. Mixed integer\/reference
    -- comparisons fail loudly (Day-1 kernels never mix them).
    OCeq -> do
      (b, s2) <- pop1 (frStack fr) (frPc fr) "ceq"
      (a, s3) <- pop1 s2 (frPc fr) "ceq"
      r <- ceqVals a b (frPc fr)
      advance (VInt r : s3)
    OCgt -> cmpD advance (frPc fr) (frStack fr) (>) (>) "cgt"
    OCgtUn -> cmpUn advance (frPc fr) (frStack fr) (>) "cgt.un"
    OClt -> cmpD advance (frPc fr) (frStack fr) (<) (<) "clt"
    OCltUn -> cmpUn advance (frPc fr) (frStack fr) (<) "clt.un"
    OConvI -> do
      -- Full-width integer conversion: identity on integers (the guard
      -- keeps the int64 range exact); doubles truncate toward zero.
      (v, stack2) <- pop1 (frStack fr) (frPc fr) "conv"
      w <- case v of
        VInt a -> VInt <$> intGuard a
        VDouble a -> VInt <$> intGuard (truncate a)
        _ -> Left ("CilSimOracle: conv needs a number, found "
          ++ show v ++ " (offset " ++ show (frPc fr) ++ ")")
      advance (w : stack2)
    -- Narrowing integer conversions truncate exactly like the host
    -- (see 'narrowConvD'): @conv.u1@ is @wordToWord8#@ mod 256.
    OConvI1 -> narrowConvD advance (frPc fr) (frStack fr) 8 True "conv.i1"
    OConvI2 -> narrowConvD advance (frPc fr) (frStack fr) 16 True "conv.i2"
    OConvI4 -> narrowConvD advance (frPc fr) (frStack fr) 32 True "conv.i4"
    OConvU1 -> narrowConvD advance (frPc fr) (frStack fr) 8 False "conv.u1"
    OConvU2 -> narrowConvD advance (frPc fr) (frStack fr) 16 False "conv.u2"
    OConvU4 -> narrowConvD advance (frPc fr) (frStack fr) 32 False "conv.u4"
    OConvR -> do
      -- Float conversion: integers widen exactly (kernel values are
      -- far below 2^53); doubles are identity.
      (v, stack2) <- pop1 (frStack fr) (frPc fr) "conv"
      w <- case v of
        VInt a -> Right (VDouble (fromIntegral a))
        VDouble a -> Right (VDouble a)
        _ -> Left ("CilSimOracle: conv needs a number, found "
          ++ show v ++ " (offset " ++ show (frPc fr) ++ ")")
      advance (w : stack2)
    OBr t -> jumpTo t (frStack fr)
    OBrTrue t -> condJump (frPc fr) (frStack fr)
      (\v -> brTruthy v (frPc fr) "brtrue") t isize
    OBrFalse t -> condJump (frPc fr) (frStack fr)
      (\v -> not <$> brTruthy v (frPc fr) "brfalse") t isize
    OBeq t -> condJump2 (frPc fr) (frStack fr) (==) t isize False
    OBge t -> condJump2 (frPc fr) (frStack fr) (>=) t isize False
    OBgeUn t -> condJump2 (frPc fr) (frStack fr) (>=) t isize True
    OBgt t -> condJump2 (frPc fr) (frStack fr) (>) t isize False
    OBgtUn t -> condJump2 (frPc fr) (frStack fr) (>) t isize True
    OBle t -> condJump2 (frPc fr) (frStack fr) (<=) t isize False
    OBleUn t -> condJump2 (frPc fr) (frStack fr) (<=) t isize True
    OBlt t -> condJump2 (frPc fr) (frStack fr) (<) t isize False
    OBltUn t -> condJump2 (frPc fr) (frStack fr) (<) t isize True
    OBneUn t -> condJump2 (frPc fr) (frStack fr) (/=) t isize True
    OSwitch targets -> do
      -- See Note [Total List Indexing]: the bounds check and the
      -- partial indexing fuse into one total lookup; an out-of-range
      -- selector falls through instead of throwing.
      (a, stack2) <- popInt (frStack fr) (frPc fr) "switch"
      case indexList targets a of
        Just t -> jumpTo t stack2
        Nothing -> advance stack2
    ODup -> do
      (v, _) <- pop1 (frStack fr) (frPc fr) "dup"
      advance (v : frStack fr)
    OPop -> do
      (_, stack2) <- pop1 (frStack fr) (frPc fr) "pop"
      advance stack2
    OBox _ -> do
      -- Erasure: box is a pass-through (Day-2 pairs box integers and
      -- doubles into the 'ValueTuple2' object lanes; boxing a
      -- reference or null is the CLR no-op).
      (v, stack2) <- pop1 (frStack fr) (frPc fr) "box"
      case v of
        VStr _ -> Left ("CilSimOracle: box needs a value, found "
          ++ show v ++ " (offset " ++ show (frPc fr) ++ ")")
        VUnit -> Left ("CilSimOracle: box needs a value, found "
          ++ show v ++ " (offset " ++ show (frPc fr) ++ ")")
        _ -> advance (v : stack2)
    OUnboxAny _ -> do
      -- Unbox is the inverse pass-through; unboxing null fails loudly.
      -- References and BigNat carriers also pass through: emitted
      -- @coerceTo@ lanes unbox object-valued pair\/cell projections
      -- (for example a 'ValueTuple2' item read back as a value lane),
      -- exactly mirroring the @box@ erasure above, which accepts every
      -- non-string\/unit value. A carrier later consumed as a number
      -- still fails loudly at the arithmetic lane that demands one.
      (v, stack2) <- pop1 (frStack fr) (frPc fr) "unbox.any"
      case v of
        VInt _ -> advance (v : stack2)
        VDouble _ -> advance (v : stack2)
        VRef _ -> advance (v : stack2)
        VBigNat _ -> advance (v : stack2)
        _ -> Left ("CilSimOracle: unbox.any needs a value, found "
          ++ show v ++ " (offset " ++ show (frPc fr) ++ ")")
    OLdFld f -> do
      (v, stack2) <- pop1 (frStack fr) (frPc fr) "ldfld"
      r <- asRef v (frPc fr) "ldfld"
      obj <- heapLookup heap r (frPc fr) "ldfld"
      case IntMap.lookup (fromIntegral f) (soFields obj) of
        Just val -> advance (val : stack2)
        Nothing -> Left ("CilSimOracle: uninitialized instance field 0x"
          ++ showHex32 f ++ " on " ++ soType obj
          ++ " (offset " ++ show (frPc fr) ++ ")")
    OStFld f -> do
      (v, s2) <- pop1 (frStack fr) (frPc fr) "stfld"
      (o, s3) <- pop1 s2 (frPc fr) "stfld"
      r <- asRef o (frPc fr) "stfld"
      obj <- heapLookup heap r (frPc fr) "stfld"
      let obj2 = obj { soFields = IntMap.insert (fromIntegral f) v (soFields obj) }
          heap2 = heap { hpObjs = IntMap.insert r obj2 (hpObjs heap) }
      nextHeap heap2 (fr { frPc = frPc fr + isize, frStack = s3 }) rest
    OLdSFld f -> do
      let v = IntMap.findWithDefault (VInt 0) (fromIntegral f) store
      advance (v : frStack fr)
    OStSFld f -> do
      (v, stack2) <- pop1 (frStack fr) (frPc fr) "stsfld"
      nextStore (IntMap.insert (fromIntegral f) v store)
        (fr { frPc = frPc fr + isize, frStack = stack2 }) rest
    -- | Reference casts are identity on Day-1 paths: 'castclass' keeps
    -- a live reference (or null), and 'isinst' keeps a live reference
    -- of the tested family (or null). Day-1 assemblies contain no
    -- failing cast, so no hierarchy check can observe a difference.
    -- BigNat carriers pass through identically: they are
    -- genuinely-typed RTS identities (object lanes round-trip them
    -- through 'castclass' back to the carrier type), never a failing
    -- cast; casting an integer fails loudly instead.
    OIsInst _ -> do
      (v, stack2) <- pop1 (frStack fr) (frPc fr) "isinst"
      -- CLI semantics: a non-reference (boxed scalar) is never an
      -- instance of a reference type, so 'isinst' yields null rather
      -- than refusing (the 'finalizeWeak#' Pap guard relies on it).
      case v of
        VRef _ -> advance (v : stack2)
        VBigNat _ -> advance (v : stack2)
        _ -> advance (VNull : stack2)
    OCastClass _ -> do
      (v, stack2) <- pop1 (frStack fr) (frPc fr) "castclass"
      case v of
        VNull -> advance (VNull : stack2)
        VRef _ -> advance (v : stack2)
        VBigNat _ -> advance (v : stack2)
        _ -> Left ("CilSimOracle: castclass needs a reference, found "
          ++ show v ++ " (offset " ++ show (frPc fr) ++ ")")
    ONewArr _ -> do
      (v, stack2) <- pop1 (frStack fr) (frPc fr) "newarr"
      n <- asInt v (frPc fr) "newarr"
      if n < 0 || n > 2147483647
        then Left ("CilSimOracle: array length out of range at newarr "
          ++ "(offset " ++ show (frPc fr) ++ ")")
        else do
          let (r, heap2) = allocArr "newarr" (fromIntegral n) heap
          nextHeap heap2 (fr { frPc = frPc fr + isize
            , frStack = VRef r : stack2 }) rest
    OLdLen -> do
      (v, stack2) <- pop1 (frStack fr) (frPc fr) "ldlen"
      r <- asRef v (frPc fr) "ldlen"
      obj <- heapLookup heap r (frPc fr) "ldlen"
      case soArray obj of
        Just arr -> advance (VInt (fromIntegral (saLen arr)) : stack2)
        Nothing -> Left ("CilSimOracle: ldlen on a non-array "
          ++ soType obj ++ " (offset " ++ show (frPc fr) ++ ")")
    OLdElem -> do
      (ix, s2) <- pop1 (frStack fr) (frPc fr) "ldelem"
      (v, s3) <- pop1 s2 (frPc fr) "ldelem"
      n <- asInt ix (frPc fr) "ldelem"
      r <- asRef v (frPc fr) "ldelem"
      obj <- heapLookup heap r (frPc fr) "ldelem"
      case soArray obj of
        Nothing -> Left ("CilSimOracle: ldelem on a non-array "
          ++ soType obj ++ " (offset " ++ show (frPc fr) ++ ")")
        Just arr
          | n < 0 || n >= fromIntegral (saLen arr) ->
              Left ("CilSimOracle: array index out of range at ldelem "
                ++ "(offset " ++ show (frPc fr) ++ ")")
          | otherwise -> advance
              (IntMap.findWithDefault VNull (fromIntegral n) (saElems arr) : s3)
    OStElem -> do
      (v, s2) <- pop1 (frStack fr) (frPc fr) "stelem"
      (ix, s3) <- pop1 s2 (frPc fr) "stelem"
      (o, s4) <- pop1 s3 (frPc fr) "stelem"
      n <- asInt ix (frPc fr) "stelem"
      r <- asRef o (frPc fr) "stelem"
      obj <- heapLookup heap r (frPc fr) "stelem"
      case soArray obj of
        Nothing -> Left ("CilSimOracle: stelem on a non-array "
          ++ soType obj ++ " (offset " ++ show (frPc fr) ++ ")")
        Just arr
          | n < 0 || n >= fromIntegral (saLen arr) ->
              Left ("CilSimOracle: array index out of range at stelem "
                ++ "(offset " ++ show (frPc fr) ++ ")")
          | otherwise ->
              let arr2 = arr { saElems = IntMap.insert (fromIntegral n) v (saElems arr) }
                  obj2 = obj { soArray = Just arr2 }
                  heap2 = heap { hpObjs = IntMap.insert r obj2 (hpObjs heap) }
              in nextHeap heap2 (fr { frPc = frPc fr + isize, frStack = s4 }) rest

-- | Argument lookup with the instance-@this@ shift: slot 0 of an
-- instance method is @this@ (bound by 'ONewObj'\/instance calls),
-- the rest shift down by one.
lookupArg :: Frame -> Int -> Word32 -> Either String OracleValue
lookupArg fr pc i
  | frHasThis fr && i == 0 = case frThis fr of
      Just v -> Right v
      Nothing -> Left ("CilSimOracle: missing 'this' (offset "
        ++ show pc ++ ")")
  | otherwise = do
      let j = if frHasThis fr then i - 1 else i
      case IntMap.lookup (fromIntegral j) (frArgs fr) of
        Just v -> Right v
        Nothing -> Left ("CilSimOracle: argument index " ++ show i
          ++ " out of range (offset " ++ show pc ++ ")")

-- ---------------------------------------------------------------------------
-- Stack helpers
-- ---------------------------------------------------------------------------

-- | Pop one value.
pop1 :: [OracleValue] -> Int -> String -> Either String (OracleValue, [OracleValue])
pop1 [] pc what = Left ("CilSimOracle: stack underflow at " ++ what
  ++ " (offset " ++ show pc ++ ")")
pop1 (v : vs) _ _ = Right (v, vs)

-- | Pop one integer.
popInt :: [OracleValue] -> Int -> String -> Either String (Integer, [OracleValue])
popInt stack pc what = do
  (v, rest) <- pop1 stack pc what
  a <- asInt v pc what
  Right (a, rest)

-- | Project an integer value.
asInt :: OracleValue -> Int -> String -> Either String Integer
asInt (VInt a) _ _ = Right a
asInt v pc what = Left ("CilSimOracle: " ++ what ++ " needs an integer, found "
  ++ show v ++ " (offset " ++ show pc ++ ")")

-- | CIL @brtrue@/@brfalse@ truthiness: nonzero integers are true;
-- null references are false and live references true (ECMA-335
-- III.1.8.1.3.4 branches on zero-or-null). Anything else is loud:
-- the mask-queue null test rides this rule, while arithmetic
-- conditions stay integer-only through 'condJump2'.
brTruthy :: OracleValue -> Int -> String -> Either String Bool
brTruthy (VInt a) _ _ = Right (a /= 0)
brTruthy VNull _ _ = Right False
brTruthy (VRef _) _ _ = Right True
brTruthy v pc what = Left ("CilSimOracle: " ++ what
  ++ " needs an integer or reference, found " ++ show v
  ++ " (offset " ++ show pc ++ ")")

-- | Pop N values (head-first).
popN :: Int -> [OracleValue] -> Int -> String
  -> Either String ([OracleValue], [OracleValue])
popN 0 stack _ _ = Right ([], stack)
popN n stack pc what
  | n < 0 = Left "CilSimOracle: internal negative pop"
  | otherwise = do
      (v, rest) <- pop1 stack pc what
      (vs, rest2) <- popN (n - 1) rest pc what
      Right (v : vs, rest2)

-- | Reject integers outside @int64@ instead of silently wrapping.
-- Unbounded arithmetic is exact for Day-1 kernels (all intermediates
-- stay within @int32@); this guard turns any breach into @Left@.
-- @mul@ is exempt and wraps instead (see 'mulWrap'): the software
-- population-count widening multiply overflows by construction.
intGuard :: Integer -> Either String Integer
intGuard v
  | v < -9223372036854775808 || v > 9223372036854775807 =
      Left "CilSimOracle: integer outside int64 range"
  | otherwise = Right v

-- | 64-bit wraparound for unsigned operations.
toU64 :: Integer -> Integer
toU64 v = v `mod` 18446744073709551616

-- | Bitwise complement: @(-1) - v@.
complementI :: Integer -> Integer
complementI v = (-1) - v

-- | Bitwise xor from or\/and (exact: @and@ is a submask of @or@).
xorI :: Integer -> Integer -> Integer
xorI a b = (a .|. b) - (a .&. b)

-- | Narrowing integer conversion with ECMA-335 truncation semantics:
-- the low @bits@ are kept, unsigned for @conv.u*@ and sign-extended
-- for @conv.i*@ (@conv.u1@ is @wordToWord8#@ mod 256). Doubles truncate
-- toward zero first, matching the host. Full-width @conv.i8@/@conv.u8@
-- stay on the identity 'OConvI' arm.
narrowConvD :: ([OracleValue] -> Either String OracleValue) -> Int -> [OracleValue]
  -> Int -> Bool -> String -> Either String OracleValue
narrowConvD advance pc stack bits signed what = do
  (v, stack2) <- pop1 stack pc what
  w <- case v of
    VInt a -> VInt <$> intGuard (narrowInt bits signed a)
    VDouble a -> VInt <$> intGuard (narrowInt bits signed (truncate a))
    _ -> Left ("CilSimOracle: " ++ what ++ " needs a number, found "
      ++ show v ++ " (offset " ++ show pc ++ ")")
  advance (w : stack2)

-- | Keep the low @bits@ of an integer: unsigned @mod 2^bits@, or
-- sign-extended into @[-2^(bits-1), 2^(bits-1))@ when @signed@.
narrowInt :: Int -> Bool -> Integer -> Integer
narrowInt bits signed v =
  let m = v `mod` (2 ^ bits)
  in if signed && m >= 2 ^ (bits - 1) then m - 2 ^ bits else m

-- | Binary integer arithmetic with the int64 guard.
arith :: ([OracleValue] -> Either String OracleValue) -> Int -> [OracleValue]
  -> (Integer -> Integer -> Integer) -> String -> Either String OracleValue
arith advance pc stack f what = do
  (b, s2) <- popInt stack pc what
  (a, s3) <- popInt s2 pc what
  g <- intGuard (f a b)
  advance (VInt g : s3)

-- | Wrapping 64-bit @add@/@sub@ for the integer lane (ECMA-335
-- III.1.5: the unchecked forms the backend emits wrap). The software
-- 128-bit multiply carry chain ('timesInt2Core' in 'JstgToCil') and
-- the bit deposit\/extract loops add unsigned limb values whose sums
-- exceed @int64@ by construction, exactly like 'mulWrap'; doubles
-- stay exact and mixed operands fail loudly.
wrapArith :: ([OracleValue] -> Either String OracleValue) -> Int
  -> [OracleValue] -> (Integer -> Integer -> Integer)
  -> (Double -> Double -> Double) -> String -> Either String OracleValue
wrapArith advance pc stack fi fd what = do
  (b, s2) <- pop1 stack pc what
  (a, s3) <- pop1 s2 pc what
  case (a, b) of
    (VInt x, VInt y) -> advance (VInt (fromU64 (toU64 (fi x y))) : s3)
    (VDouble x, VDouble y) -> advance (VDouble (fd x y) : s3)
    _ -> Left ("CilSimOracle: " ++ what ++ " needs two integers or two "
      ++ "doubles, found " ++ show a ++ " and " ++ show b
      ++ " (offset " ++ show pc ++ ")")

-- | Wrapping 64-bit multiply for the integer lane (ECMA-335 III.1.5:
-- @mul@ wraps in the unchecked context the backend emits). The
-- software population-count widening multiply overflows @int64@ by
-- construction ('lowerPopCnt64' in 'JstgToCil'), so a range guard
-- here would refuse exact code; doubles stay exact and mixed
-- operands fail loudly.
mulWrap :: ([OracleValue] -> Either String OracleValue) -> Int -> [OracleValue]
  -> Either String OracleValue
mulWrap advance pc stack = do
  (b, s2) <- pop1 stack pc "mul"
  (a, s3) <- pop1 s2 pc "mul"
  case (a, b) of
    (VInt x, VInt y) -> advance (VInt (fromU64 (toU64 (x * y))) : s3)
    (VDouble x, VDouble y) -> advance (VDouble (x * y) : s3)
    _ -> Left ("CilSimOracle: mul needs two integers or two doubles, found "
      ++ show a ++ " and " ++ show b ++ " (offset " ++ show pc ++ ")")

-- | Checked-overflow binary arithmetic (ECMA-335 III @*.ovf@):
-- exact 'Integer' result range-checked against the signed or
-- unsigned 64-bit lane; out-of-range refuses with an overflow
-- 'Left' (the simulator analog of @OverflowException@), never a
-- wrap. Unsigned operands read through 'toU64';
-- the result rides the signed carrier via 'fromU64'.
checkedArith :: ([OracleValue] -> Either String OracleValue) -> Int
  -> [OracleValue] -> Bool -> (Integer -> Integer -> Integer) -> String
  -> Either String OracleValue
checkedArith advance pc stack signed f what = do
  (b, s2) <- popInt stack pc what
  (a, s3) <- popInt s2 pc what
  let (x, y) = if signed then (a, b) else (toU64 a, toU64 b)
      r = f x y
      (lo, hi) = if signed
        then (-9223372036854775808, 9223372036854775807)
        else (0, 18446744073709551615)
  if r < lo || r > hi
    then Left ("CilSimOracle: overflow at " ++ what ++ " (offset " ++ show pc ++ ")")
    else advance (VInt (if signed then r else fromU64 r) : s3)

-- | Checked narrowing\/widening conversion (@conv.ovf.*@): the
-- source reads signed (or unsigned via 'toU64' for @.un@ forms;
-- doubles truncate toward zero first), then must land in the
-- target lane range or the step refuses with overflow. Unsigned
-- results ride the signed carrier via 'fromU64' at 64 bits.
checkedConvD :: ([OracleValue] -> Either String OracleValue) -> Int
  -> [OracleValue] -> Int -> Bool -> Bool -> String
  -> Either String OracleValue
checkedConvD advance pc stack bits tgtSigned srcUn what = do
  (v, stack2) <- pop1 stack pc what
  src <- case v of
    VInt a -> Right (if srcUn then toU64 a else a)
    VDouble d -> Right (truncate d)
    _ -> Left ("CilSimOracle: " ++ what ++ " needs a number, found "
      ++ show v ++ " (offset " ++ show pc ++ ")")
  let (lo, hi) = if tgtSigned
        then (-(2 ^ (bits - 1)), 2 ^ (bits - 1) - 1)
        else (0, 2 ^ bits - 1)
  if src < lo || src > hi
    then Left ("CilSimOracle: overflow at " ++ what ++ " (offset " ++ show pc ++ ")")
    else advance (VInt (if not tgtSigned && bits == 64 then fromU64 src else src) : stack2)

-- | Division\/remainder dispatching on operand type with a
-- divide-by-zero report in both domains.
guardedDivD :: ([OracleValue] -> Either String OracleValue) -> Int -> [OracleValue]
  -> (Integer -> Integer -> Integer) -> (Double -> Double -> Double)
  -> String -> Either String OracleValue
guardedDivD advance pc stack fi fd what = do
  (b, s2) <- pop1 stack pc what
  (a, s3) <- pop1 s2 pc what
  case (a, b) of
    (VInt x, VInt y)
      | y == 0 -> Left ("CilSimOracle: division by zero at " ++ what
          ++ " (offset " ++ show pc ++ ")")
      | otherwise -> do
          g <- intGuard (fi x y)
          advance (VInt g : s3)
    (VDouble x, VDouble y)
      | y == 0 -> Left ("CilSimOracle: division by zero at " ++ what
          ++ " (offset " ++ show pc ++ ")")
      | otherwise -> advance (VDouble (fd x y) : s3)
    _ -> Left ("CilSimOracle: " ++ what ++ " needs two integers or two "
      ++ "doubles, found " ++ show a ++ " and " ++ show b
      ++ " (offset " ++ show pc ++ ")")

-- | Division\/remainder with a divide-by-zero report.
guardedDiv :: ([OracleValue] -> Either String OracleValue) -> Int -> [OracleValue]
  -> (Integer -> Integer -> Integer) -> String -> Either String OracleValue
guardedDiv advance pc stack f what = do
  (b, s2) <- popInt stack pc what
  if b == 0
    then Left ("CilSimOracle: division by zero at " ++ what
      ++ " (offset " ++ show pc ++ ")")
    else do
      (a, s3) <- popInt s2 pc what
      g <- intGuard (f a b)
      advance (VInt g : s3)

-- | Unsigned division\/remainder through 64-bit wraparound.
divUn :: ([OracleValue] -> Either String OracleValue) -> Int -> [OracleValue]
  -> (Integer -> Integer -> Integer) -> String -> Either String OracleValue
divUn advance pc stack f what = do
  (b, s2) <- popInt stack pc what
  (a, s3) <- popInt s2 pc what
  let ub = toU64 b
  if ub == 0
    then Left ("CilSimOracle: division by zero at " ++ what
      ++ " (offset " ++ show pc ++ ")")
    else advance (VInt (fromU64 (f (toU64 a) ub)) : s3)

-- | Back from 64-bit wraparound to signed 'Integer'.
fromU64 :: Integer -> Integer
fromU64 v
  | v >= 9223372036854775808 = v - 18446744073709551616
  | otherwise = v

-- | Equality shared by integers, doubles, and references (see
-- 'OCeq').
ceqVals :: OracleValue -> OracleValue -> Int -> Either String Integer
ceqVals (VInt a) (VInt b) _ = Right (if a == b then 1 else 0)
ceqVals (VDouble a) (VDouble b) _ = Right (if a == b then 1 else 0)
ceqVals VNull VNull _ = Right 1
ceqVals (VRef x) (VRef y) _ = Right (if x == y then 1 else 0)
ceqVals VNull (VRef _) _ = Right 0
ceqVals (VRef _) VNull _ = Right 0
ceqVals a b pc = Left ("CilSimOracle: ceq needs two integers, two "
  ++ "doubles, or two references, found " ++ show a ++ " and " ++ show b
  ++ " (offset " ++ show pc ++ ")")

-- | Signed comparison dispatching on operand type.
cmpD :: ([OracleValue] -> Either String OracleValue) -> Int -> [OracleValue]
  -> (Integer -> Integer -> Bool) -> (Double -> Double -> Bool)
  -> String -> Either String OracleValue
cmpD advance pc stack ti td what = do
  (b, s2) <- pop1 stack pc what
  (a, s3) <- pop1 s2 pc what
  case (a, b) of
    (VInt x, VInt y) ->
      advance (VInt (if ti x y then 1 else 0) : s3)
    (VDouble x, VDouble y) ->
      advance (VInt (if td x y then 1 else 0) : s3)
    _ -> Left ("CilSimOracle: " ++ what ++ " needs two integers or two "
      ++ "doubles, found " ++ show a ++ " and " ++ show b
      ++ " (offset " ++ show pc ++ ")")

-- | Unsigned comparison pushing 0\/1.
cmpUn :: ([OracleValue] -> Either String OracleValue) -> Int -> [OracleValue]
  -> (Integer -> Integer -> Bool) -> String -> Either String OracleValue
cmpUn advance pc stack test what = do
  (b, s2) <- popInt stack pc what
  (a, s3) <- popInt s2 pc what
  advance (VInt (if test (toU64 a) (toU64 b) then 1 else 0) : s3)

-- | Shift with a non-negative count guard.
shift :: ([OracleValue] -> Either String OracleValue) -> Int -> [OracleValue]
  -> (Integer -> Int -> Integer) -> String -> Either String OracleValue
shift advance pc stack f what = do
  (b, s2) <- popInt stack pc what
  if b < 0
    then Left ("CilSimOracle: negative shift count at " ++ what)
    else do
      (a, s3) <- popInt s2 pc what
      g <- intGuard (f a (fromIntegral b))
      advance (VInt g : s3)

-- | Left shift with 64-bit wraparound. CIL @shl@ keeps the low 64
-- bits without faulting, so legitimate bit patterns (e.g.
-- @255 << 56@ in the byte-array word packing) routinely exceed the
-- signed range; guarding them would reject correct programs.
shiftWrap :: ([OracleValue] -> Either String OracleValue) -> Int
  -> [OracleValue] -> String -> Either String OracleValue
shiftWrap advance pc stack what = do
  (b, s2) <- popInt stack pc what
  if b < 0
    then Left ("CilSimOracle: negative shift count at " ++ what)
    else do
      (a, s3) <- popInt s2 pc what
      advance (VInt (fromU64 ((toU64 a `shiftL` fromIntegral b)
        `mod` 18446744073709551616)) : s3)

-- | Logical right shift through 64-bit wraparound.
shiftUn :: ([OracleValue] -> Either String OracleValue) -> Int -> [OracleValue]
  -> String -> Either String OracleValue
shiftUn advance pc stack what = do
  (b, s2) <- popInt stack pc what
  if b < 0
    then Left ("CilSimOracle: negative shift count at " ++ what)
    else do
      (a, s3) <- popInt s2 pc what
      advance (VInt (fromU64 (toU64 a `shiftR` fromIntegral b)) : s3)
