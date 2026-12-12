{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Phase B: post-unarise JSTG directly to structured LLVM SSA bitcode.
--
-- 'lowerDoc' lowers a normalized, versioned JSTG document (after STG
-- unarisation, before any Cmm) straight to an 'LlvmModule' built from
-- 'LlvmBitcodeAst' and serialized with the pure-Haskell
-- 'LlvmBitcodeWriter'. No @.ll@ text is produced at any stage. The
-- lowering contract is JSTG @2.2-draft@; 'normalizeDocVersion' admits
-- the current frontend's @2.3-draft@ under the Revision-4 V-opt rule.
--
-- Supported fragment (first-order strict code plus memoized thunks):
--
-- * Top-level closures with arguments become @tailcc@ LLVM functions
--   (See Note [W273 Tailcc Mutual Recursion and Frame Invariants] in
--   'MstgToLlvm'; runtime helpers stay @fastcc@). Scalar and ADT
--   worker functions from the benchmark set (fib, tak, collatz,
--   nqueens helpers, red-black-tree operations) lower to direct
--   @tailcc@ recursive calls.
-- * Self-tail-recursive functions lower to SSA phi backedge loops: the
--   loop header carries one 'IPhi' per parameter (entry value plus one
--   backedge value per tail-call site) and tail self-calls become
--   branches to the header instead of calls. Non-tail recursion stays
--   a direct call, which is always correct.
-- * Every other tail-position direct call carries @musttail@ or a
--   @tail@ hint by shape: uniform register-only signatures lower to
--   @musttail@; register-only callees with differing parameters,
--   same-layout spilling callees (via the caller's incoming
--   @%overflow@ slot), and heap-allocated spilling shapes lower to
--   @musttail@ wherever the counts verify and to @tail@ otherwise
--   (See Note [Tail-Call Fastcc Continuation Jumps]), so direct
--   self/mutual/worker-loop tail recursion holds O(1) native stack
--   at any depth. Closure dispatches (whose tail-mode arms return
--   directly) and apply trampolines carry @tail@.
-- * Nullary closures (thunks and top-level constructor RHSs) are
--   allocated once as typed fat-slot heap objects ('objType') and
--   memoized: the first @case@ on one calls @mstg.forceThunk ::
--   ptr (ptr, ptr)@, which blackholes the object ('bhTag', see Note
--   [Thunk Blackholing and Update Frames]), evaluates the uniform
--   @ptr (ptr, ptr)@ code function (heap object, then the forwarded
--   '%cap') once and updates the object tag to indirection; forcing
--   a blackholed object aborts (@<<loop>>@). Sharing is by
--   single allocation. Thunk code always returns a WHNF object
--   pointer (heap references are entered before returning, so a thunk
--   never evaluates to another thunk); the forcer is single-step.
--   Closures with formals keep STG's zero-width @void@ formal, which
--   carries no information and is never inspected: it lowers to a
--   dummy word slot ('argRepType'), the compiler-known void reference
--   (@void#@ or the frontend's @(##)@ spelling) lowers to a dummy
--   word constant ('isVoidPrim'), and a
--   void-formal @main@ entry receives dummy actuals. An all-void
--   formal list never collapses into a thunk: functions stay direct
--   calls, no-formal closures stay memoized.
-- * Data constructors allocate typed fat-slot objects through a
--   fresh @call noalias@ heap allocator; @case@ on algebraic values
--   loads the tag and switches on it, binding fields from payload
--   slots at their declared binder types. @tagToEnum#@ allocates the
--   constructor for a dynamic tag.
--
-- Fat-slot heap model and zero-cast contract (see the Mandatory IR
-- Quality Contract in
-- @docs/architecture/LLVM-BITCODE-AND-POST-STG-BACKEND-PLAN.md@):
--
-- * Every heap object is @{ i64 tag, (i64 word, ptr link) x N }@:
--   payload @k@ occupies fields @(1+2k, 2+2k)@. Integers, words and
--   float\/double bits ride the word lane (numeric float conversions
--   use 'CBitCast', which is not a pointer cast); heap references
--   ride the pointer lane as first-class opaque 'TyPtr'. The idle lane
--   is zeroed, so uninitialized nursery-slab memory is never observable
--   (every slab and large object comes from zeroed 'calloc').
-- * No instruction or constant ever converts between pointers and
--   integers for heap traffic: 'CPtrToInt'\/'CIntToPtr' survive only in
--   the explicit user-primop paths (@minusAddr#@, @addr2Int#@,
--   @int2Addr#@) and fire only when such a primop occurs in source.
--   For the supported fragment the emitted bitcode contains zero
--   @ptrtoint@, zero @inttoptr@ and zero pointer @bitcast@s.
-- * 'mstg.forceThunk' takes @(ptr, ptr cap)@ and returns opaque
--   'TyPtr'; thunk code is the uniform @TyFun { i64, ptr }
--   [TyPtr, TyPtr]@. A code pointer stored in a payload is loaded as
--   'TyPtr' and called indirectly with exactly that type, so no cast
--   ever materializes.
-- * Whole-module prototypes: 'rtsInterface' pins the exact prototype
--   of every runtime\/external symbol before any body is lowered
--   ('ctxProtos'), direct calls assert against it ('directCall'), and
--   the finished module is rewritten with 'canonicalizeModule' plus
--   'eliminateCastSoup' and verified with 'auditModuleQualityWith'
--   (zero-cast, prototype-agreement gate, exempting only the three
--   Note [Address Escape Lowering] helpers) inside 'lowerDocWith'.
--   Lowering fails loudly if the gate reports anything.
-- * Multi-value primop results and unboxed tuples (@(# a, b #)@,
--   including @quotRemInt#@, divMod-style and state pairs) lower to
--   anonymous struct returns; producers build them with @insertvalue@
--   chains and @MultiAlt@ cases bind components with @extractvalue@.
-- * Strict noalias soundness: @noalias@ appears ONLY on fresh
--   heap-allocation call returns ('ICall' return group, via the
--   writer's call-attribute split) and on the allocator declarations
--   themselves. It is NEVER placed on closure or constructor
--   parameters, and no @invariant.load@ metadata is ever emitted (the
--   writer drops metadata entirely); pre-evaluation thunks are loaded
--   with plain typed loads after forcing.
--
-- Supported base-library fragment (exact, verified by differential
-- execution against native GHC): 'hPutStr2' writes on the 'stdout'
-- handle, on the 'stderr' handle, and on 'withFile1' file handles
-- (any other handle refused); 'runMainIO1' sequences an action;
-- 'itos', its specialized copy, 'showWord' and the specialized 'show'
-- for 'Int' render exact decimal digits; tuple 'showsPrec' fragment
-- lists apply with @\',\'@ separators; specialized 'sshowSignedFloat'
-- for 'Double' renders via shortest-round-trip 'ecvt' plus exact
-- 'FFGeneric' layout; 'reverse1' reverses spine-strictly;
-- 'unpackCString#'/'unpackCStringUtf8#' and their appending counterparts
-- unpack NUL-terminated C strings into genuine @C#@-boxed @[Char]@
-- spines (Latin-1 and validated UTF-8 respectively);
-- 'getForeignEncoding' materializes the synthetic foreign
-- 'TextEncoding' and '$wwithCString'/'withCString' bracket a
-- UTF-8-packed 'CString' around a known action (the
-- 'puts'/'write' foreign-IO shape, See Note [Foreign Text
-- Encoding]); 'eqString'
-- compares @[Char]@ spines exactly; 'zip' pairs two lifted spines;
-- 'lookup' searches an assoc list with structural key equality (See Note [Structural Assoc Lookup]);
-- 'map' applies a lifted-to-lifted function over a lifted spine
-- (strict spine, See Note [Strict Higher-Order List Combinators]);
-- 'fst' projects the first component of a lifted pair (only as a
-- 'map' function argument, see Note [Strict Higher-Order List
-- Combinators]); 'getArgs' (the @allocaBytesAligned#@\/@getArgs2@
-- combination, See Note [Program Arguments]) materializes the program
-- argument vector as a @[String]@ spine skipping @argv[0]@;
-- 'withFile1' opens, brackets, and closes a file handle (see Note
-- [Harness File Writes]); 'ByteArray#'/'MutableByteArray#' are zeroed
-- 'calloc' buffers with exact byte-count headers ('sizeofByteArray#',
-- 'sizeofMutableByteArray#', 'getSizeofMutableByteArray#',
-- 'resizeMutableByteArray#' copying, 'shrinkMutableByteArray#'
-- restamping, See Note [Byte-Array Sizes and Typed Element Lanes]),
-- a word lane ('newByteArray#', 'readWordArray#', 'writeWordArray#',
-- 'indexWordArray#', 'readIntArray#', 'writeIntArray#',
-- 'indexIntArray#', 'readAddrArray#', 'writeAddrArray#',
-- 'indexAddrArray#', plus the fixed-width 'Int64# '/'Word64#'
-- siblings), narrow lanes ('Char#' as bytes, 'Int8# '/'Word8#',
-- 'Int16# '/'Word16#', 'Int32# '/'Word32#'), float\/double lanes
-- ('Float#'\/'Double#', bits preserved exactly), and bulk operations
-- ('copyByteArray#', 'copyMutableByteArray#',
-- 'compareByteArrays#', 'setByteArray#' over the libc
-- 'memmove'/'memcmp'/'memset' family, see Note [Byte-Array Bulk
-- Operations]); freezing is identity (same pointer, no copy),
-- 'MutVar#' cells are single fresh words, and 'MVar#' cells are a
-- full\/empty flag plus one value slot (See Note [MVar Cells]);
-- 'TVar#' cells are single fresh words with single-threaded STM
-- semantics (See Note [TVar Cells]); 'dataToTagSmall#' and
-- 'dataToTagLarge#' read the 0-based constructor tag (See Note
-- [Data-Tag Small\/Large Lowering]); 'yield#' yields the timeslice
-- (See Note [Scheduler Yield]), 'delay#' sleeps via @nanosleep@ and
-- 'mkWeak#'\/'deRefWeak#' ride a three-slot weak cell (See Note
-- [W279 RTS Concurrency and Weak/Stable Hooks]); full-word
-- address atomics ('atomicReadWordAddr#', 'atomicWriteWordAddr#',
-- 'atomicCasWordAddr#', 'atomicExchangeWordAddr#' and the
-- 'fetch*WordAddr#' family) are sequentially consistent machine-word
-- operations at a raw 'Addr#' (See Note [Atomic Address Words]);
-- 'noDuplicate#' on an erased state token is identity.
-- State tokens are operationally null: every effect is plain memory
-- sequencing, which is exactly what the LLVM optimizer observes.
--
-- Loud refusals (returned as 'Left', never silent miscompilation):
-- higher-order values (closures with arguments used as values or
-- passed as arguments, except 'ShowS'-shaped functions captured in
-- constructor fragments and the strict 'map'\/'fst' combinator
-- fragment of See Note [Strict Higher-Order List Combinators]),
-- partial application and arity mismatches,
-- foreign imports (other than the admitted monotonic-clock family;
-- See Note [Monotonic Clock Foreign Calls]), primcalls, vector
-- representations, multi-value
-- thunks, recursive constructor RHSs, primops outside the
-- implemented integer/word/address/float/double/tag/state-token set
-- (now including the symbol 'Int#' comparisons, 'Int#'/'Word#'
-- conversions, word bitwise operations, the stateful
-- buffer/cell/byte-lane/bulk-array primops, and the exact
-- byte-count header with its size primops plus the complete typed
-- element lanes), unrecognized base calls
-- or handles, and
-- unknown identifiers (unknown identifiers are refused rather than
-- invented as external symbols).
module MstgToLlvmBitcode
  ( lowerDoc
  , lowerDocWith
  , lowerDocWithLayout
  , lowerDocWithLayoutAndProtos
  , lowerDocWithLayoutTarget
  , docInterfaceProtos
  , docInterfaceProtosFor
  , docSigMap
  , docSigMapFor
  , coalesceAllocSlabsFunc
  , isDirectWorkerSig
  , resolveTailCalleeCc
  , keepMusttailForFrame
  , wordPowLoopTailSeq
  , resolveTargetLayout
  , targetDataLayout
  , targetFastccGprLimit
  , stripDeadMetadataBinds
  , rtsInterface
  , normalizeDocVersion
  , readAstDocBytes
  , InfoLayout (..)
  , parseInfoLayout
  ) where

import Jstg.Ast
import Jstg.Json (JVal (..), parseJson)
import LlvmBitcodeAst
import LlvmCastEliminator (eliminateCastSoup)
import LlvmIrQualityAudit (auditModuleQualityWith, exemptNames)
import MstgToLlvm
  ( BoundAction (..)
  , CallClass (..)
  , FfiSafety (..)
  , ForeignCall (..)
  , DirectWorkerSpec (..)
  , StackBound (..)
  , TailSite (..)
  , defaultStackLimit
  , lowerStackBoundSeq
  , stackBoundAction
  , stackDepthGlobalName
  , stackLimitGlobalName
  , auditFloatHeapClosureCc
  , auditGepPhiInst
  , auditSymbolUniqueness
  , byteArrayPrimopByName
  , directWorkerTyOk
  , lowerDirectWorkerSeq
  , foreignPtrCall
  , handlerFrameType
  , lowerArrayLoad
  , lowerArrayStore
  , lowerByteArrayContents
  , lowerMutVarRead
  , lowerMutVarWrite
  , lowerSwitchJumpTable
  , lowerTagPrimop
  , validateArrayElemType
  , validateByteArrayPrimop
  , validateCatchHandlerArity
  , validateCellType
  , validateRaiseArity
  , validateUnboxedSumLayout
  , validateUnboxedSumTag
  , intPrimopFlags
  , rtsHookPrimopByName
  , validateRtsHookPrimop
  , weakCellBytes
  , weakCellSlot
  )
import LlvmTypedClosureBuilder (Cb, gepField, runCbFrom)
import LlvmProtoTable
  ( CanonicalFuncProto (..)
  , InterfaceProtoMap
  , ProtoTable
  , canonicalizeModule
  , protoFuncType
  )

import qualified Data.ByteString as BS
import Data.Char (isAlpha, isAlphaNum, isDigit, ord)
import Debug.Trace (trace)
import Data.List (find, isInfixOf, isPrefixOf, isSuffixOf, sortBy)
import Data.Maybe (fromMaybe)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word32, Word64)
import GHC.Float (castWord32ToFloat, castWord64ToDouble)
import Numeric (readHex, showHex)

-- ---------------------------------------------------------------------------
-- * Small utilities
-- ---------------------------------------------------------------------------

i64, i32, i1 :: LlvmType
i64 = TyInt 64
i32 = TyInt 32
i1 = TyInt 1

-- | Fresh-heap thunk tag (unevaluated) and indirection tag (evaluated).
thunkTag, indTag :: Integer
thunkTag = 0
indTag = -1

-- | First-class function-closure tag (see Note [First-Class Function
-- Values]): disjoint from every tag the backend produces (@0@
-- thunk, @-1@ indirection, @-2@ file handle, positive data tags).
-- 'mstg.forceThunk' passes it through (it acts only on @0@\/@-1@),
-- so forcing a function value is identity.
funTag :: Integer
funTag = -3

-- | Black-hole tag: written by 'mstg.forceThunk' on entry to a thunk
-- under evaluation and replaced by the indirection tag on completion
-- (See Note [Thunk Blackholing and Update Frames]). Disjoint from
-- every other tag (including the @-5@ parser token, see
-- 'readTokTag'), so no existing tag switch can observe it: the
-- only path that reads it aborts the program deterministically.
bhTag :: Integer
bhTag = -4

-- | Keep letters, digits and a few GHC/LLVM-friendly symbols; escape
-- everything else deterministically so mangled names are stable.
sanitize :: String -> String
sanitize = concatMap escape
  where
    escape c
      | isAlphaNum c || c `elem` ("_.$" :: String) = [c]
      | otherwise = "_x" ++ showHex (ord c) "" ++ "_"

-- | Deterministic global name for a top-level binder.
mangleTop :: AstIdent -> String
mangleTop ident =
  "mstg."
    ++ maybe "" (++ ".") (identUnit ident)
    ++ maybe "" (++ ".") (identModule ident)
    ++ sanitize (identName ident)
    ++ maybe "" (("ord" ++) . show) (identOrdinal ident)

-- | Map one representation spelling to its LLVM type. @lifted@,
-- @boxed@ and @unlifted@ are all opaque heap pointers; the state
-- token (@unlifted@ in practice) threads through as an opaque null
-- pointer and is never inspected.
repType :: AstRep -> Either String LlvmType
repType (AstRep r) = case r of
  "lifted" -> Right TyPtr
  "boxed" -> Right TyPtr
  "unlifted" -> Right TyPtr
  "addr" -> Right TyPtr
  "int" -> Right i64
  "word" -> Right i64
  "int8" -> Right (TyInt 8)
  "int16" -> Right (TyInt 16)
  "int32" -> Right i32
  "int64" -> Right i64
  "word8" -> Right (TyInt 8)
  "word16" -> Right (TyInt 16)
  "word32" -> Right i32
  "word64" -> Right i64
  "char" -> Right i32
  "float" -> Right TyFloat
  "double" -> Right TyDouble
  _ -> Left ("MstgToLlvmBitcode: unsupported representation: " ++ r)

-- | A binder list that must denote exactly one value type.
singleRepType :: [AstRep] -> Either String LlvmType
singleRepType [r] = repType r
singleRepType rs =
  Left ("MstgToLlvmBitcode: expected exactly one rep, got: " ++ show rs)

-- | Decode an even-length lowercase hex string to bytes.
hexDecode :: String -> Either String [Int]
hexDecode [] = Right []
hexDecode [_] = Left "MstgToLlvmBitcode: odd-length hex string"
hexDecode (a : b : rest) = case readHex [a, b] of
  [(byte, "")] -> (byte :) <$> hexDecode rest
  _ -> Left ("MstgToLlvmBitcode: invalid hex pair: " ++ [a, b])

parseNum :: String -> Either String Integer
parseNum text = case reads text of
  [(n, "")] -> Right n
  _ -> Left ("MstgToLlvmBitcode: bad numeric literal: " ++ text)

-- ---------------------------------------------------------------------------
-- * Literals
-- ---------------------------------------------------------------------------

-- | LLVM type of a literal.
litType :: AstLiteral -> Either String LlvmType
litType lit = case lit of
  NumberLiteral typ _ -> case typ of
    "int" -> Right i64
    "word" -> Right i64
    "int8" -> Right (TyInt 8)
    "int16" -> Right (TyInt 16)
    "int32" -> Right i32
    "int64" -> Right i64
    "word8" -> Right (TyInt 8)
    "word16" -> Right (TyInt 16)
    "word32" -> Right i32
    "word64" -> Right i64
    _ -> Left ("MstgToLlvmBitcode: unsupported number literal: " ++ typ)
  CharLiteral _ -> Right i32
  StringLiteral _ -> Right TyPtr
  NullAddrLiteral -> Right TyPtr
  FloatBits _ -> Right TyFloat
  DoubleBits _ -> Right TyDouble
  RubbishLiteral [r] -> repType r
  RubbishLiteral rs ->
    Left ("MstgToLlvmBitcode: multi-rep rubbish: " ++ show rs)
  LabelLiteral _ _ -> Right TyPtr

-- | Constant for a literal that needs no heap allocation. String
-- literals are heap globals and are handled by the caller.
litConst :: AstLiteral -> Either String (LlvmValue, LlvmType)
litConst lit = case lit of
  NumberLiteral _ text -> do
    n <- parseNum text
    t <- litType lit
    Right (ValConst (ConstInt t n), t)
  CharLiteral text -> do
    n <- parseNum text
    Right (ValConst (ConstInt i32 n), i32)
  NullAddrLiteral -> Right (ValConstTy TyPtr ConstNull, TyPtr)
  FloatBits hex -> case readHex hex of
    [(w, "")] ->
      let f = castWord32ToFloat (fromInteger w :: Word32)
       in Right (ValConst (ConstFloat f), TyFloat)
    _ -> Left "MstgToLlvmBitcode: bad float bits"
  DoubleBits hex -> case readHex hex of
    [(w, "")] ->
      let d = castWord64ToDouble (fromInteger w :: Word64)
       in Right (ValConst (ConstDouble d), TyDouble)
    _ -> Left "MstgToLlvmBitcode: bad double bits"
  RubbishLiteral _ -> do
    t <- litType lit
    Right (ValConstTy t ConstUndef, t)
  LabelLiteral name _ -> Right (ValGlobal name, TyPtr)
  StringLiteral _ ->
    Left "MstgToLlvmBitcode: internal: string literal needs a global"

-- ---------------------------------------------------------------------------
-- * Lowering monad
-- ---------------------------------------------------------------------------

-- | Function signature (register parameter types plus return type).
-- 'sigCap' marks a leading @ptr noalias nonnull %cap@ 'Capability'
-- parameter (ADR 0033 mitigation 2: runtime-aware workers take the
-- capability first, pure arithmetic workers omit it). 'sigOverflow'
-- holds unarised worker parameters past the target's @fastcc@ GPR
-- budget ('targetFastccGprLimit'): they travel in a packed
-- caller-allocated struct behind the final @ptr %overflow@ register
-- parameter (ADR 0033 mitigation 4), never in C-stack spill slots.
data Sig = Sig
  { sigParams :: [LlvmType]
  , sigRet :: LlvmType
  , sigCap :: !Bool
  , sigOverflow :: [LlvmType]
  } deriving (Eq, Show)

-- | Register parameters of a call, excluding the leading '%cap'
-- (present iff 'sigCap'). Used wherever call-site actuals are
-- compared positionally against the callee signature.
sigCallParams :: Sig -> [LlvmType]
sigCallParams sig
  | sigCap sig = drop 1 (sigParams sig)
  | otherwise = sigParams sig

-- | User-slot register parameters: 'sigCallParams' minus the trailing
-- @ptr %overflow@ slot (when packed). Call-site user actuals
-- (captures plus explicit arguments) line up against
-- @sigUserRegs sig ++ sigOverflow sig@.
-- | Whether a signature is an unboxed direct worker (See Note [W278
-- Direct Fastcc Workers] in 'MstgToLlvm'): register-only (no packed
-- @%overflow@, no leading @%cap@ pointer) with every parameter lane
-- and the result unboxed scalar. User functions keep their @tailcc@
-- emission (See Note [W273 Tailcc Mutual Recursion and Frame
-- Invariants] in 'MstgToLlvm'); the predicate pins which of them
-- are closure-free arithmetic workers whose uniform tail jumps may
-- carry @musttail@, and the @fastcc@ runtime helpers below emit
-- those jumps through 'lowerDirectWorkerSeq' directly.
isDirectWorkerSig :: Sig -> Bool
isDirectWorkerSig sig =
  null (sigOverflow sig)
    && all directWorkerTyOk (sigParams sig)
    && (sigRet sig == TyVoid || directWorkerTyOk (sigRet sig))

sigUserRegs :: Sig -> [LlvmType]
sigUserRegs sig
  | null (sigOverflow sig) = sigCallParams sig
  -- See Note [Total Indexing] in 'LlvmBitcodeAst': 'take' with a
  -- negative count yields '[]' (matching the old empty case) and drops
  -- the trailing packed-overflow slot otherwise.
  | otherwise = take (length (sigCallParams sig) - 1) (sigCallParams sig)

-- | Environment values: plain SSA values, local function references
-- (outlined @let@ functions applied to their captured free-variable
-- values), and string globals (which need a GEP at every use).
data EnvVal
  = EVVal LlvmValue LlvmType
  | EVFun String Sig [(LlvmValue, LlvmType)]
  | EVStr String Int
  deriving (Eq, Show)

-- | Active phi-backedge loop (one per function body at most).
data LoopInfo = LoopInfo
  { liHdr :: String
  , liEntry :: String
  , liPhis :: [Int]
  , liPTys :: [LlvmType]
  , liSelf :: AstIdent
  } deriving (Eq, Show)

-- | First-class-apply registry entry (see Note [First-Class Function
-- Values]): the outlined code label, its full signature, and its
-- capture slot types in order. The explicit parameter types are the
-- trailing user slots ('sigUserRegs' plus 'sigOverflow' minus the
-- capture prefix).
data ClosureSite = ClosureSite
  { csCode :: String
  , csSig :: Sig
  , csCapSlots :: [LlvmType]
  } deriving (Eq, Show)

-- | Combined function-local and module-level lowering state.
-- 'stTriple' is the module target triple (packing budgets derive
-- from it via 'targetFastccGprLimit'). 'stCap' is the current
-- function's '%cap' value for forwarding ('Nothing' outside a
-- capability-carrying function). 'stBswap' accumulates the
-- @llvm.bswap.iN@ widths used by the module, 'stBitIntrin'
-- accumulates the exact canonical bit-manipulation intrinsic names
-- (See Note [Canonical Bit-Manipulation Lowering] and See Note [Canonical Carry Lowering]), and 'stIntrins' accumulates the
-- boxed-dictionary count intrinsics ('ICtpop'/'ICtlz'/'ICttz') so
-- their declarations can be emitted once. 'stClosures' accumulates every outlined
-- function (top-level, local, rec-group member) as a generic-apply
-- candidate (See Note [First-Class Function Values]). 'stCode' is
-- the dedicated module-level code-label counter: outlining sites
-- ('freshCode') draw from it, so dispatch and helper emission
-- (which draw from 'stFresh') can never shift an outlined label
-- (See Note [Closure Registry Pre-Pass]).
--
-- Note [Float Inequality Is Unordered]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- GHC lowers @/=##@, @neDouble#@ and @neFloat#@ to C's @!=@, which is
-- true when either operand is NaN (@NaN /= NaN@ is 'True'). LLVM's
-- ordered @fcmp one@ is false on NaN, so the three primops use the
-- unordered @fcmp une@ ('FCmpUne'). The other comparisons stay
-- ordered: @==@, @<@, @<=@, @>@ and @>=@ are all false on NaN in GHC
-- too. Found by the sqrt(-1) / NaN probe in
-- tests/foundation/test_mb_w179_llvm_bitcast_triad.py.
--
-- Note [IEEE Decode Lowering]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @decodeDouble_Int64#@ and @decodeFloat_Int#@ return GHC's
-- @(mantissa, exponent)@ with @x = mantissa * 2^exponent@ and a
-- 53-bit (24-bit) normalised mantissa carrying the sign. They are
-- lowered branch-free from the bit pattern, mirroring the RTS
-- @__decodeDouble_Int64@: a normal number sets the hidden bit and has
-- exponent @e - bias@ (1075 / 150); a denormal is shifted left by
-- @ctlz(frac) - (w - fracBits - 1)@ so its top bit lands on the hidden
-- bit, with exponent @1 - bias - shift@; a zero (either sign) gives
-- @(0, 0)@; the sign negates the mantissa. NaN and infinity follow the
-- same formula (exponent field 2047 / 255), exactly like GHC's C
-- helper. The 32-bit float results are sign-extended to 'Int#'.
-- See 'lowerPrimop' @decodeIeee@ and
-- tests/foundation/test_mb_w179_llvm_bitcast_triad.py.
--
-- Note [IEEE Encode Lowering]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @encodeDouble#@\/@encodeDouble_Int64#@ (@Int#@\/@Int64#@ mantissa,
-- @Int#@ exponent, @Double#@ result) and @encodeFloat#@ (@Int#@,
-- @Int#@, @Float#@) compute @mantissa * 2^exponent@ with the exact
-- pinned semantics of the RTS helpers @__int_encodeDouble@ and
-- @__int_encodeFloat@ (@rts\/StgPrimFloat.c@, GHC 9.14): the absolute
-- value of the mantissa (a wrapping @0 - m@ select, the same wrap the
-- C @__abs@ exhibits in practice), one correctly-rounded @SIToFP@
-- conversion, scaling by @llvm.ldexp.f64@\/@llvm.ldexp.f32@, and a
-- final exact negation when the mantissa is negative. The exponent
-- is clamped to @i32@ range exactly like @truncExponent@ (saturating,
-- never wrapping), so huge exponents overflow to @+/-Inf@ and huge
-- negative exponents underflow to @+/-0@ instead of wrapping to a
-- small exponent. @ldexp@ scaling itself is exact: normals stay
-- exact, zeros stay @+0@, subnormal results round correctly to the
-- nearest denormal (ties to even), and overflow gives @+/-Inf@ with
-- the mantissa sign; negative mantissas are sign-symmetric with the
-- positive lane. The lowering is FFM-clean (one intrinsic call, no
-- libm dependency) and branch-free (icmp\/select only).
--
-- Two pinned-9.14 facts bound the differential scope (see
-- tests/foundation/test_mb_w182_llvm_encode_ieee_triad.py). First,
-- none of these spellings exists in pinned @GHC.Prim@: the 9.14
-- frontend never emits them (the lanes are compat spellings, kept
-- like the legacy @plusDouble#@ family), and the @.hs@ oracle goes
-- through @GHC.Float.encodeFloat@. That wrapper bypasses the RTS
-- helper only for a zero exponent (@int2Double#@ directly), which
-- differs from @__int_encodeDouble@ at exactly one point,
-- @(minBound, 0)@ (wrapper: @-2^63@; helper: @+2^63@ through the
-- abs wrap); every other @(mantissa, exponent)@ agrees. Second, the
-- @Float@ wrapper double-rounds (@double2Float#@ of the @Double@
-- result) while @__int_encodeFloat@ rounds once; the two agree for
-- every @|mantissa| <= 2^53@, which covers all our @Float#@ vectors.
-- See 'lowerPrimop' @encodeIeee@.
--
-- Note [B3 LLVM Emit Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~
-- The lowering state accumulates blocks, functions, globals,
-- backedges and declaration uses across a whole module, so naive
-- snoc (@xs ++ [x]@) costs O(n^2) total and naive membership scans
-- (@elem@, 'nub', association-list 'lookup') cost O(n) per use. The
-- discipline below keeps total emission O(n log n) with output
-- bytes bit-identical to the naive formulation:
--
-- * Order-preserving accumulators ('stDone', 'stFuncs',
--   'stGlobals', 'stBack') are stored newest-first (cons) and
--   reversed exactly once at consumption ('withFuncBody' block
--   lists, backedge lists, module seal). Every intermediate
--   operation (backedge retargeting, helper-existence scans) is
--   order-preserving, so the reversal restores exact emission
--   order.
-- * Repeatedly probed duplicate-suppression lists ('stIntrins',
--   'stBswap', 'stBitIntrin', 'stForeign') keep their
--   first-use-order lists for deterministic declaration emission
--   and gain strict 'Set'\/'Map' indexes ('stIntrinSet',
--   'stBswapSet', 'stBitIntrinSet', 'stForeignMap') for O(log n)
--   membership tests.
-- * Capture analysis ('completedNames', 'keepDeclared',
--   'groupSharedCaps', 'expandRecFree') computes each body's free
--   variables once and tests membership against strict 'Set's
--   keyed by 'show' (the established 'identKey' idiom: 'AstIdent'
--   has no 'Ord' instance and lives outside this slice), instead
--   of recomputing 'nub' per consumer and scanning with 'elem'.
-- * Constructor-table queries ('findCon', box tags, layout rows)
--   resolve through per-module 'Map's ('ctxConMap') built once in
--   'lowerDocWithLayoutTarget', instead of a linear table scan per
--   literal, case alternative or coercion.
-- * Slab-coalescing collection ('coalesceAllocSlabsFunc') threads
--   its pending size\/gap runs as difference lists, so splicing a
--   merged allocation is O(1) per run instead of O(runs) per step.
data St = St
  { stNext :: !Int
  , stDone :: [LlvmBlock]
  , stCur :: String
  , stRev :: [LlvmInst]
  , stEnv :: [(AstIdent, EnvVal)]
  , stLoop :: Maybe LoopInfo
  , stBack :: [(String, [LlvmValue])]
  , stFresh :: !Int
  , stCode :: !Int
  , stFuncs :: [LlvmFunc]
  , stGlobals :: [LlvmGlobal]
  , stStrs :: [(String, String)]
  , stTriple :: String
  , stCap :: Maybe LlvmValue
  , stBswap :: [Int]
  , stBitIntrin :: [String]
  , stIntrins :: [UsedIntrinsic]
  , stClosures :: [ClosureSite]
  , stForeign :: [(String, LlvmType, [LlvmType])]
  -- See Note [B3 LLVM Emit Perf]: 'Set'\/'Map' membership indexes
  -- shadowing the order-preserving lists above. The lists keep
  -- first-use emission order (output bytes are unchanged); the
  -- indexes make every duplicate-suppression test O(log n).
  , stIntrinSet :: !(Set.Set UsedIntrinsic)
  , stBswapSet :: !(Set.Set Int)
  , stBitIntrinSet :: !(Set.Set String)
  , stForeignMap :: !(Map.Map String (LlvmType, [LlvmType]))
  -- See Note [B3 LLVM Emit Perf]: per-module constructor indexes
  -- (the old 'stCons' linear scans are gone). 'stConMap' resolves
  -- full identifiers to (tag, arity); 'stBoxMap' resolves
  -- constructor names to table-ordered (position, tag) hits, so
  -- multi-name box queries keep exact table order without
  -- rescanning.
  , stConMap :: !(Map.Map String (Integer, Integer))
  , stBoxMap :: !(Map.Map String [(Int, Integer)])
  }

newtype M a = M { unM :: St -> Either String (a, St) }

instance Functor M where
  fmap f (M g) = M $ \st -> case g st of
    Left err -> Left err
    Right (a, st') -> Right (f a, st')

instance Applicative M where
  pure a = M $ \st -> Right (a, st)
  M f <*> M g = M $ \st -> case f st of
    Left err -> Left err
    Right (h, st') -> case g st' of
      Left err -> Left err
      Right (a, st'') -> Right (h a, st'')

instance Monad M where
  M g >>= k = M $ \st -> case g st of
    Left err -> Left err
    Right (a, st') -> unM (k a) st'

lowerFail :: String -> M a
lowerFail err = M $ \_ -> Left err

fresh :: String -> M String
fresh base = M $ \st ->
  let n = stFresh st
   in Right (base ++ "." ++ show n, st { stFresh = n + 1 })

-- | Module-level code labels for outlined functions ('let.fun',
-- 'let.rec', 'let.thunk'): drawn from the dedicated 'stCode'
-- counter, never from 'stFresh', so registry-dependent emission
-- (dispatch arms, trampolines, helpers) cannot shift them between
-- the registry pre-pass and the real pass (see Note [Closure
-- Registry Pre-Pass]). Labels produced here become module-global
-- function symbols; every other 'fresh' label is function-local.
freshCode :: String -> M String
freshCode base = M $ \st ->
  let n = stCode st
   in Right (base ++ "." ++ show n, st { stCode = n + 1 })

bindEnv :: AstIdent -> EnvVal -> M ()
bindEnv ident val = M $ \st ->
  Right ((), st { stEnv = (ident, val) : stEnv st })

lookupEnv :: AstIdent -> M (Maybe EnvVal)
lookupEnv ident = M $ \st ->
  Right (lookup ident (stEnv st), st)

-- | Register an outlined function as a generic-apply candidate (See Note [First-Class Function Values]). Idempotent per code label:
-- re-registering replaces the entry, so shared outlining paths can
-- register without coordination.
registerClosure :: String -> Sig -> [LlvmType] -> M ()
registerClosure code sig capSlots = M $ \st ->
  Right
    ( ()
    , st
        { stClosures =
            ClosureSite code sig capSlots
              : filter ((/= code) . csCode) (stClosures st)
        }
    )

-- | Generic-apply candidates registered so far, in first-registration
-- order (callers sort deterministically by code label).
getClosures :: M [ClosureSite]
getClosures = M $ \st -> Right (stClosures st, st)

-- Note [Closure Registry Pre-Pass]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Generic-apply dispatch ('dispatchApply', see Note [First-Class
-- Function Values]) filters the accumulated closure registry
-- ('stClosures') by the site's explicit representations, so the
-- true callee must be registered no matter which module or binder
-- outlines it. Bodies lower in link order, so a single pass leaves
-- later-outlined local closures invisible to earlier dispatch
-- sites: a benchmark kernel closure built by a later module (such
-- as a @Main@ @prepare@ lambda) and applied by an earlier harness
-- loop then falls through every emitted arm to the default trap at
-- runtime -- a miscompile, not a loud refusal.
--
-- 'collectClosureRegistry' restores the documented invariant by
-- replaying exactly the body-lowering actions (runtime helpers via
-- 'emitRtHelpers' plus 'lowerTopBind' over every kept binder, the
-- sole registration source during body lowering; 'lowerMain' only
-- builds the @C@ entry wrapper and registers nothing) in a scratch
-- state, and the caller seeds the real pass with the complete
-- registry before any body lowers. Label stability across the two
-- passes rests on the two-counter discipline: outlined code labels
-- ('freshCode' from 'stCode') are drawn from a dedicated counter
-- that registry-dependent emission (dispatch arms, trampolines,
-- helpers, all on 'stFresh') never touches, so the pre-pass and
-- the real pass assign identical code labels even though dispatch
-- emission differs between them; 'withFuncBody' propagates both
-- counters. The replay is otherwise deterministic (the lowering
-- monad is pure state over the same context and starting state),
-- idempotent ('registerClosure' replaces per code label), and
-- side-effect free (scratch functions, globals, and string slots
-- are discarded; only 'stClosures' survives). A pre-pass failure is
-- a genuine fragment gap: it replays the same actions in the same
-- order, so the single pass would refuse at the same site. Seeding
-- can only add candidates; a site whose surviving candidates then
-- disagree on the result type refuses loudly per the contract in
-- See Note [First-Class Function Values].
-- See Note [First-Class Function Values] at 'dispatchApply' and
-- 'registerClosure'.
collectClosureRegistry :: Ctx -> [AstBind] -> M [ClosureSite]
collectClosureRegistry ctx binds = M $ \st ->
  case unM (emitRtHelpers ctx >> mapM_ (lowerTopBind ctx) binds >> getClosures) st of
    Left err -> Left err
    Right (closures, _) -> Right (closures, st)

-- | Whether an instruction produces an SSA value.
produces :: LlvmInst -> Bool
produces inst = case inst of
  IBinop {} -> True
  IFNeg {} -> True
  ICast {} -> True
  ICmp {} -> True
  FCmp {} -> True
  ISelect {} -> True
  IAlloca {} -> True
  IGetElementPtr {} -> True
  ILoad {} -> True
  ILoadAtomic {} -> True
  ICmpXchg {} -> True
  IAtomicRMW {} -> True
  IPhi {} -> True
  IExtractValue {} -> True
  IInsertValue {} -> True
  IExtractElement {} -> True
  IInsertElement {} -> True
  IShuffleVector {} -> True
  ICall _ _ ft _ _ _ -> funRetOf ft /= TyVoid
  IRet {} -> False
  IBr {} -> False
  ICondBr {} -> False
  ISwitch {} -> False
  IStore {} -> False
  IStoreAtomic {} -> False
  IFence {} -> False
  IUnreachable -> False

funRetOf :: LlvmType -> LlvmType
funRetOf (TyFun r _ _) = r
funRetOf t = error ("MstgToLlvmBitcode: not a function type: " ++ show t)

-- | Emit an instruction, returning its value when it produces one.
emit :: LlvmInst -> M (Maybe LlvmValue)
emit inst = M $ \st ->
  if produces inst
    then
      let k = stNext st
       in Right
            ( Just (ValTmp k)
            , st { stNext = k + 1, stRev = inst : stRev st }
            )
    else Right (Nothing, st { stRev = inst : stRev st })

-- | Emit an instruction that must produce a value.
emitV :: LlvmInst -> M LlvmValue
emitV inst = do
  result <- emit inst
  case result of
    Just val -> pure val
    Nothing -> lowerFail "MstgToLlvmBitcode: expected a value-producing instruction"

-- | Splice a 'Cb' typed-closure builder sequence into 'M': the builder
-- mints 'ValTmp' indices from the current 'stNext', and 'emit'
-- assigns exactly those indices back (identical producer discipline
-- on both sides: result producers bump, stores and terminators do
-- not), so spliced sequences keep dense numbering by construction.
-- Single source of truth for typed field emission stays in
-- 'LlvmTypedClosureBuilder' ('gepField' and friends); the emitted
-- instruction stream is unchanged.
emitCb :: Cb a -> M a
emitCb cb = do
  base <- M $ \st -> Right (stNext st, st)
  let (result, insts) = runCbFrom base cb
  mapM_ emit insts
  pure result

-- | Finish the current block and start a named one.
--
-- 'stDone' is stored newest-first (see Note [B3 LLVM Emit Perf]):
-- 'withFuncBody' reverses it once per function.
beginBlock :: String -> M ()
beginBlock name = M $ \st ->
  let block = LlvmBlock (stCur st) (reverse (stRev st))
   in Right ((), st { stDone = block : stDone st, stCur = name, stRev = [] })

-- | Run a sub-computation with a fresh function body context,
-- keeping only module-level state (fresh counters, functions,
-- globals, strings, intrinsic uses) on return. The module triple
-- carries through; the function-local '%cap' resets. Both the
-- block-label counter ('stFresh') and the code-label counter
-- ('stCode') propagate: nested outlining inside a body must draw
-- globally unique code labels (see Note [Closure Registry
-- Pre-Pass]).
withFuncBody
  :: String -> [(AstIdent, EnvVal)] -> M a -> M (a, [LlvmBlock], [(String, [LlvmValue])])
withFuncBody entry env (M g) = M $ \st ->
  let local = st
        { stNext = 0
        , stDone = []
        , stCur = entry
        , stRev = []
        , stEnv = env
        , stLoop = Nothing
        , stBack = []
        , stCap = Nothing
        }
   in case g local of
        Left err -> Left err
        Right (a, local') ->
          let current = LlvmBlock (stCur local') (reverse (stRev local'))
              -- 'stDone' is newest-first: one reversal restores
              -- emission order (see Note [B3 LLVM Emit Perf]).
              blocks = reverse (current : stDone local')
              kept =
                st
                  { stFresh = stFresh local'
                  , stCode = stCode local'
                  , stFuncs = stFuncs local'
                  , stGlobals = stGlobals local'
                  , stStrs = stStrs local'
                  , stBswap = stBswap local'
                  , stBitIntrin = stBitIntrin local'
                  , stIntrins = stIntrins local'
                  , stClosures = stClosures local'
                  , stForeign = stForeign local'
                  , stIntrinSet = stIntrinSet local'
                  , stBswapSet = stBswapSet local'
                  , stBitIntrinSet = stBitIntrinSet local'
                  , stForeignMap = stForeignMap local'
                  }
           -- 'stBack' is newest-first: one reversal restores
              -- recording order (see Note [B3 LLVM Emit Perf]).
           in Right ((a, blocks, reverse (stBack local')), kept)

-- | Accumulate one finished function, newest-first; the module
-- seal reverses once (see Note [B3 LLVM Emit Perf]).
addFunc :: LlvmFunc -> M ()
addFunc func = M $ \st -> Right ((), st { stFuncs = func : stFuncs st })

-- | Accumulate one module global, newest-first; the module seal
-- reverses once (see Note [B3 LLVM Emit Perf]).
addGlobal :: LlvmGlobal -> M ()
addGlobal glob = M $ \st -> Right ((), st { stGlobals = glob : stGlobals st })

addString :: String -> String -> M ()
addString bytes name = M $ \st ->
  Right ((), st { stStrs = (bytes, name) : stStrs st })

findString :: String -> M (Maybe String)
findString bytes = M $ \st -> Right (lookup bytes (stStrs st), st)

-- | Record one loop backedge, newest-first; 'withFuncBody'
-- reverses once (see Note [B3 LLVM Emit Perf]).
recordBackedge :: String -> [LlvmValue] -> M ()
recordBackedge block vals = M $ \st ->
  Right ((), st { stBack = (block, vals) : stBack st })

getLoop :: M (Maybe LoopInfo)
getLoop = M $ \st -> Right (stLoop st, st)

setLoop :: Maybe LoopInfo -> M ()
setLoop loop = M $ \st -> Right ((), st { stLoop = loop })

-- ---------------------------------------------------------------------------
-- * Compilation context and signatures
-- ---------------------------------------------------------------------------

-- | Module-level context: per-binder top-level references, result
-- types for inference, the constructor table, and the pre-computed
-- whole-module prototype table (top-level functions plus every
-- runtime\/external symbol) that 'directCall' asserts against.
data Ctx = Ctx
  { ctxTops :: [(AstIdent, EnvVal)]
  , ctxTopTypes :: [(AstIdent, [LlvmType])]
  , ctxCons :: [AstConstructor]
  , ctxTycons :: [AstTycon]
  , ctxProtos :: ProtoTable
  , ctxExternal :: InterfaceProtoMap
  , ctxSigMap :: Map.Map String Sig
  -- See Note [B3 LLVM Emit Perf]: per-module constructor indexes
  -- built once at the single construction site, so layout and
  -- tag queries stop scanning the table per use site.
  , ctxConLayoutMap :: !(Map.Map String ConstructorLayout)
  , ctxTyconConMap :: !(Map.Map String [(Integer, Integer)])
  }

-- | Authoritative prototypes of every runtime and external symbol
-- the backend emits calls to. This is the "imported externals plus
-- @mstg.*@ helpers" half of the whole-module table: definitions the
-- backend itself emits are authoritative and must spell these exact
-- types, and 'canonicalizeModule' resolves any residual mismatch
-- against them.
rtsInterface :: InterfaceProtoMap
rtsInterface = Map.fromList
  [ entry "malloc" TyPtr [i64] CCC
  , entry "calloc" TyPtr [i64, i64] CCC
  , entry "clock_gettime" i32 [i32, TyPtr] CCC
  , entry "putchar" i32 [i32] CCC
  , entry "write" i64 [i32, TyPtr, i64] CCC
  , entry "exit" TyVoid [i32] CCC
  , entry "ecvt" TyPtr [TyDouble, i32, TyPtr, TyPtr] CCC
  , entry "strtod" TyDouble [TyPtr, TyPtr] CCC
  , entry "llvm.trap" TyVoid [] CCC
  , entry "mstg.abort" TyVoid [] CCFast
  , entry "mstg.alloc" TyPtr [i64] CCFast
  , entry "mstg.allocSlow" TyPtr [i64] CCFast
  , entry "mstg.forceThunk" TyPtr [TyPtr, TyPtr] CCFast
  , entry "mstg.itos" TyPtr [i64, TyPtr] CCFast
  , entry "mstg.showWord" TyPtr [i64, TyPtr] CCFast
  , entry "mstg.consChars" TyPtr [TyPtr, i64, i64, TyPtr] CCFast
  , entry "mstg.intPartPad" TyPtr [i64, TyPtr, i64, i64, TyPtr] CCFast
  , entry "mstg.zerosFill" TyPtr [i64, TyPtr] CCFast
  , entry "mstg.showDouble" TyPtr [i64, TyPtr] CCFast
  , entry "mstg.tupleGo" TyPtr [TyPtr, TyPtr] CCFast
  , entry "mstg.putStr" (TyStruct False [TyPtr]) [TyPtr, i1] CCFast
  , entry "mstg.putErr" (TyStruct False [TyPtr]) [TyPtr, i1] CCFast
  , entry "mstg.revAppend" TyPtr [TyPtr, TyPtr] CCFast
  , entry "mstg.index" TyPtr [TyPtr, i64] CCFast
  , entry "mstg.unsafeTake" TyPtr [i64, TyPtr] CCFast
  , entry "mstg.lenAcc" i64 [TyPtr, i64] CCFast
  , entry "mstg.unpackAppendCString" TyPtr [TyPtr, TyPtr] CCFast
  , entry "mstg.unpackAppendCStringUtf8" TyPtr [TyPtr, TyPtr] CCFast
  , entry "mstg.consChar" TyPtr [i64, TyPtr] CCFast
  , entry "mstg.eqString" i1 [TyPtr, TyPtr] CCFast
  , entry "mstg.zip" TyPtr [TyPtr, TyPtr] CCFast
  , entry "mstg.fst" TyPtr [TyPtr] CCFast
  , entry "mstg.getArgs" TyPtr [] CCFast
  , entry "mstg.packCString" TyPtr [TyPtr] CCFast
  , entry "mstg.packCStringUtf8" TyPtr [TyPtr] CCFast
  , entry "mstg.putFile" (TyStruct False [TyPtr]) [TyPtr, TyPtr, i1] CCFast
  , entry "fopen" TyPtr [TyPtr, TyPtr] CCC
  , entry "fclose" i32 [TyPtr] CCC
  , entry "fwrite" i64 [TyPtr, i64, i64, TyPtr] CCC
  , entry "fputc" i32 [i32, TyPtr] CCC
  , entry "strlen" i64 [TyPtr] CCC
  , entry "free" TyVoid [TyPtr] CCC
  , entry "memcmp" i32 [TyPtr, TyPtr, i64] CCC
  , entry "memmove" TyPtr [TyPtr, TyPtr, i64] CCC
  , entry "memset" TyPtr [TyPtr, i32, i64] CCC
  , entry "mstg.printU64" TyVoid [i64] CCFast
  , entry "mstg.printI64" TyVoid [i64] CCFast
  , entry "mstg.integerAdd" TyPtr [TyPtr, TyPtr] CCFast
  , entry "mstg.integerSub" TyPtr [TyPtr, TyPtr] CCFast
  , entry "mstg.integerMul" TyPtr [TyPtr, TyPtr] CCFast
  , entry "mstg.integerDivModQR" (TyStruct False [TyPtr, TyPtr])
      [TyPtr, TyPtr, i1] CCFast
  , entry "mstg.integerAbs" TyPtr [TyPtr] CCFast
  , entry "mstg.integerNegate" TyPtr [TyPtr] CCFast
  , entry "mstg.integerCmp" i64 [TyPtr, TyPtr] CCFast
  , entry "mstg.integerToInt" i64 [TyPtr] CCFast
  , entry "mstg.integerPow" TyPtr [TyPtr, i64] CCFast
  , entry "mstg.integerPowLoop" TyPtr [TyPtr, TyPtr, i64] CCFast
  , entry "mstg.wordPow" i64 [i64, i64] CCFast
  , entry "mstg.wordPowLoop" i64 [i64, i64, i64] CCFast
  , entry "mstg.integerGcd" TyPtr [TyPtr, TyPtr] CCFast
  , entry "mstg.integerBitwise" TyPtr [TyPtr, TyPtr, i64] CCFast
  , entry "mstg.integerBitwiseLoop" TyVoid
      [TyPtr, TyPtr, TyPtr, i64, i64] CCFast
  , entry "mstg.integerNegateBuf" i64 [TyPtr, i64, i64] CCFast
  , entry "mstg.ratioReduce" (TyStruct False [TyPtr, TyPtr])
      [TyPtr, TyPtr] CCFast
  , entry "mstg.ratioPercent" (TyStruct False [TyPtr, TyPtr])
      [TyPtr, TyPtr] CCFast
  , entry "mstg.ratioPlus" (TyStruct False [TyPtr, TyPtr])
      [TyPtr, TyPtr, TyPtr, TyPtr] CCFast
  , entry "mstg.integerNormN" i64 [TyPtr, i64] CCFast
  , entry "mstg.integerCopyDown" TyVoid [TyPtr, TyPtr, i64] CCFast
  , entry "mstg.integerCmpMag" i64 [i64, TyPtr, i64, TyPtr] CCFast
  , entry "mstg.integerCmpScan" i64 [TyPtr, TyPtr, i64] CCFast
  , entry "mstg.integerAddMag" i64 [TyPtr, TyPtr, TyPtr, i64, i64, i64] CCFast
  , entry "mstg.integerSubMag" i64 [TyPtr, TyPtr, TyPtr, i64, i64, i64] CCFast
  , entry "mstg.integerMulMag" TyVoid
      [TyPtr, TyPtr, i64, TyPtr, i64] CCFast
  , entry "mstg.integerMulOuter" TyVoid
      [TyPtr, TyPtr, i64, TyPtr, i64, i64] CCFast
  , entry "mstg.integerMulInner" TyVoid
      [TyPtr, TyPtr, TyPtr, i64, i64, i64, i64] CCFast
  , entry "mstg.integerMulProp" TyVoid [TyPtr, i64, i64] CCFast
  , entry "mstg.integerShl1" i64 [TyPtr, TyPtr, i64, i64, i64] CCFast
  , entry "mstg.integerDivMag" TyVoid
      [TyPtr, i64, TyPtr, i64, TyPtr, TyPtr, i64] CCFast
  , entry "mstg.readSkipWs" TyPtr [TyPtr] CCFast
  , entry "mstg.readHead" i64 [TyPtr] CCFast
  , entry "mstg.readDigits" (TyStruct False [i64, i64, TyPtr])
      [TyPtr, i64, i64, i64] CCFast
  , entry "mstg.readIntRun" TyPtr [TyPtr, TyPtr] CCFast
  , entry "mstg.readIntDigits" (TyStruct False [i64, i64, TyPtr])
      [TyPtr, i64, i64, i64] CCFast
  , entry "mstg.readEitherFull" TyPtr [TyPtr] CCFast
  ]
  where
    entry name ret params cc =
      (name, CanonicalFuncProto ret params False cc)

-- | Prototype table entries for top-level functions (mutual and
-- forward references resolve through the module instead of guessing
-- at the first call site).
topProtos :: [(AstIdent, EnvVal)] -> ProtoTable
topProtos tops =
  Map.fromList
    [ (code, CanonicalFuncProto (sigRet sig) (sigParams sig) False CCTail)
    | (_, EVFun code sig _) <- tops
    ]

-- | Prototype table entries from full capability/overflow-aware
-- signatures: register parameters (which include a leading '%cap'
-- and a trailing @ptr %overflow@ exactly as emitted) are the
-- 'TyFun' 'directCall' asserts against, so cross-module calls to
-- capability-carrying or packed workers verify instead of drifting.
sigmapProtos :: Map.Map String Sig -> ProtoTable
sigmapProtos sigmap =
  Map.map
    (\sig -> CanonicalFuncProto (sigRet sig) (sigParams sig) False CCTail)
    sigmap

-- ---------------------------------------------------------------------------
-- * ADR 0033 stock fastcc target support
-- ---------------------------------------------------------------------------

-- | Target-aware @fastcc@ GPR budget: the number of general-purpose
-- argument registers stock LLVM @fastcc@ passes on each target
-- (@%r2..%r6@ on @s390x@, @%rdi..%r9@ on @x86_64@, @x0..x7@ on
-- @aarch64@). A leading '%cap' counts against the budget. Unknown
-- triples conservatively take the @s390x@ minimum (5): over-packing
-- only costs codegen quality, never soundness.
targetFastccGprLimit :: String -> Int
targetFastccGprLimit triple
  | "s390x" `isPrefixOf` triple = 5
  | "x86_64" `isPrefixOf` triple = 6
  | "aarch64" `isPrefixOf` triple = 8
  | "arm64" `isPrefixOf` triple = 8
  | otherwise = 5

-- | Authoritative target @(triple, datalayout)@ registry, captured
-- from @clang --target=<triple> -S -emit-llvm@ (LLVM 21). An
-- explicit '--target' that names no registered triple fails closed:
-- silently emitting the little-endian host layout for a big-endian
-- target (notably @s390x-ibm-linux-gnu@, @E-m:e-...@,
-- @ELFDATA2MSB@) would miscompile every multi-byte load and store.
targetDataLayout :: String -> Either String (String, String)
targetDataLayout triple = case triple of
  "s390x-ibm-linux-gnu" ->
    Right
      ( triple
      , "E-m:e-i1:8:16-i8:8:16-i64:64-f128:64-v128:64-a:8:16-n32:64"
      )
  "aarch64-unknown-linux-gnu" ->
    Right
      ( triple
      , "e-m:e-p270:32:32-p271:32:32-p272:64:64-i8:8:32-i16:16:32-i64:64-i128:128-n32:64-S128-Fn32"
      )
  "x86_64-unknown-linux-gnu" ->
    Right
      ( triple
      , "e-m:e-p270:32:32-p271:32:32-p272:64:64-i64:64-i128:128-f80:128-n8:16:32:64-S128"
      )
  "arm64-apple-macosx" ->
    Right (triple, hostDataLayout)
  "aarch64-apple-darwin" ->
    Right ("arm64-apple-macosx", hostDataLayout)
  _ ->
    Left
      ("MstgToLlvmBitcode: unknown target triple (fail closed): "
         ++ triple
         ++ " (registered: s390x-ibm-linux-gnu, aarch64-unknown-linux-gnu,"
         ++ " x86_64-unknown-linux-gnu, arm64-apple-macosx,"
         ++ " aarch64-apple-darwin)"
      )

-- | Canonical host datalayout (matches the pinned clang 21
-- @-target arm64-apple-macosx -emit-llvm@ output exactly).
hostDataLayout :: String
hostDataLayout =
  "e-m:o-p270:32:32-p271:32:32-p272:64:64-i64:64-i128:128-n32:64-S128-Fn32"

-- | Resolve the module @(triple, datalayout)@: 'Nothing' keeps the
-- host default (byte-identical to historical output); @Just triple@
-- consults the registry and fails closed on unknown triples.
resolveTargetLayout :: Maybe String -> Either String (String, String)
resolveTargetLayout Nothing = Right (mstgTriple, mstgDataLayout)
resolveTargetLayout (Just triple) = targetDataLayout triple

-- | The 'Capability' token type: an opaque pointer. Runtime-aware
-- workers take it as leading @ptr noalias nonnull %cap@ (parameter
-- 0 on every target, since '%cap' occupies the first @fastcc@ GPR).
capTy :: LlvmType
capTy = TyPtr

-- | The root capability object: @Capability { directDepth :: i64 }@.
-- Cap-less entry points (the @C@ @main@ wrappers) pass its address;
-- capability-carrying functions forward their own '%cap'.
capGlobalName :: String
capGlobalName = "mstg.cap"

-- | In-flight exception slot and handler-depth counter for the
-- status-return @catch#@\/@raise#@ lowering (See Note
-- [Status-Return Exception Lowering]).
exceptionGlobalName, exceptionDepthName, exceptionFrameHeadName :: String
exceptionGlobalName = "mstg.exception"
exceptionDepthName = "mstg.exnDepth"
-- | Head of the explicit handler-frame linked list (See Note
-- [W275 Boxed Array and Explicit Handler Frames] in 'MstgToLlvm'
-- and Note [Explicit Handler Frames] below): 'null' when no
-- @catch#@ frame is live, else points at the nearest frame's
-- @{ prev, handler }@ @alloca@.
exceptionFrameHeadName = "mstg.exnFrameHead"

-- | Bounded direct-call fuel (ADR 0033 mitigation 1, tier 3):
-- decremented on every cross-signature tail-position direct call
-- that cannot carry @musttail@. A zero trip means the program must
-- bounce to the top-level RTS scheduler loop ('INV-STACK-001',
-- 'INV-STACK-004'); the scheduler loop itself is future work, so
-- the counter is accounting-only today and never gates codegen.
capDirectDepthInit :: Integer
capDirectDepthInit = 64

-- | The explicit Fiber root-spill slot ('INV-STACK-003'): every
-- semantic safe point that may suspend, relocate, or unwind (thunk
-- forcing) materializes the entered heap object here before the
-- call, so no live Haskell root exists solely in native registers
-- or LLVM stack slots across the safe point. A future precise
-- moving collector scans this rooted slot; nothing else is required
-- to relocate it (there is no moving GC today, so no reload is
-- emitted).
fiberRootName :: String
fiberRootName = "mstg.fiber.root"

-- | Primops that observe or mutate RTS-managed state (pinned-buffer
-- allocation and traffic, mutable cells, raising): functions whose
-- bodies mention them take '%cap'. Pure arithmetic, comparisons,
-- conversions, and pointer identities never do.
effectfulPrimops :: [String]
effectfulPrimops =
  [ "newByteArray#"
  , "readWordArray#"
  , "writeWordArray#"
  , "indexWordArray#"
  , "readIntArray#"
  , "writeIntArray#"
  , "indexIntArray#"
  , "readAddrArray#"
  , "writeAddrArray#"
  , "indexAddrArray#"
  , "indexWord8Array#"
  , "indexByteArray#"
  , "readWord8Array#"
  , "writeWord8Array#"
  , "sizeofByteArray#"
  , "sizeofMutableByteArray#"
  , "getSizeofMutableByteArray#"
  , "resizeMutableByteArray#"
  , "shrinkMutableByteArray#"
  , "indexCharArray#"
  , "readCharArray#"
  , "writeCharArray#"
  , "indexInt8Array#"
  , "readInt8Array#"
  , "writeInt8Array#"
  , "indexInt16Array#"
  , "readInt16Array#"
  , "writeInt16Array#"
  , "indexWord16Array#"
  , "readWord16Array#"
  , "writeWord16Array#"
  , "indexInt32Array#"
  , "readInt32Array#"
  , "writeInt32Array#"
  , "indexWord32Array#"
  , "readWord32Array#"
  , "writeWord32Array#"
  , "indexInt64Array#"
  , "readInt64Array#"
  , "writeInt64Array#"
  , "indexWord64Array#"
  , "readWord64Array#"
  , "writeWord64Array#"
  , "indexFloatArray#"
  , "readFloatArray#"
  , "writeFloatArray#"
  , "indexDoubleArray#"
  , "readDoubleArray#"
  , "writeDoubleArray#"
  , "indexWord8OffAddr#"
  , "readWord8OffAddr#"
  , "writeWord8OffAddr#"
  , "copyByteArray#"
  , "copyMutableByteArray#"
  , "copyAddrToByteArray#"
  , "compareByteArrays#"
  , "setByteArray#"
  , "unsafeFreezeByteArray#"
  , "newArray#"
  , "readArray#"
  , "writeArray#"
  , "indexArray#"
  , "sizeofArray#"
  , "sizeofMutableArray#"
  , "getSizeofMutableArray#"
  , "unsafeFreezeArray#"
  , "newMutVar#"
  , "readMutVar#"
  , "writeMutVar#"
  , "newTVar#"
  , "readTVar#"
  , "readTVarIO#"
  , "writeTVar#"
  , "sameTVar#"
  , "atomically#"
  , "catchSTM#"
  , "dataToTag#"
  , "dataToTagSmall#"
  , "dataToTagLarge#"
  , "yield#"
  , "delay#"
  , "makeStablePtr#"
  , "deRefStablePtr#"
  , "mkWeak#"
  , "deRefWeak#"
  , "keepAlive#"
  , "atomicSwapMutVar#"
  , "finalizeWeak#"
  , "newMVar#"
  , "newEmptyMVar#"
  , "takeMVar#"
  , "putMVar#"
  , "readMVar#"
  , "tryTakeMVar#"
  , "tryPutMVar#"
  , "sameMVar#"
  -- Thread and synchronization primops (see Note [Threads and
  -- Blocking MVars]): allocation, blocking, and atomics all cross
  -- threads, so every enclosing function keeps '%cap'.
  , "fork#"
  , "catch#"
  , "maskAsyncExceptions#"
  , "unmaskAsyncExceptions#"
  , "casIntArray#"
  , "casInt8Array#"
  , "casInt16Array#"
  , "casInt32Array#"
  , "casInt64Array#"
  , "fetchAddIntArray#"
  , "fetchSubIntArray#"
  , "fetchOrIntArray#"
  , "fetchAndIntArray#"
  , "fetchXorIntArray#"
  , "fetchNandIntArray#"
  , "atomicReadIntArray#"
  , "atomicWriteIntArray#"
  , "atomicReadWordAddr#"
  , "atomicWriteWordAddr#"
  , "atomicCasWordAddr#"
  , "atomicExchangeWordAddr#"
  , "fetchAddWordAddr#"
  , "fetchSubWordAddr#"
  , "fetchAndWordAddr#"
  , "fetchNandWordAddr#"
  , "fetchOrWordAddr#"
  , "fetchXorWordAddr#"
  , "newPinnedByteArray#"
  , "tagToEnum#"
  , "raise#"
  , "raiseIO#"
  , "throw#"
  ]

-- |Strict set over 'effectfulPrimops' for O(log n) probing per
-- primop use site (see Note [B3 LLVM Emit Perf]).
effectfulPrimopSet :: Set.Set String
effectfulPrimopSet = Set.fromList effectfulPrimops

-- | Whether an expression needs '%cap': heap allocation ('AstCon'),
-- possibly-forcing matches (any non-unboxed 'case'), effectful
-- primops, or anything nested inside them. Unboxed 'case'
-- ('PrimAlt'), pure primops, literals, and direct applications never
-- do on their own.
exprNeedsCap :: AstExpr -> Bool
exprNeedsCap expr = case expr of
  AstApp _ _ -> False
  AstLit _ -> False
  AstCon _ _ _ -> True
  AstOp (PrimOp name) _ _ _ -> Set.member name effectfulPrimopSet
  AstOp _ _ _ _ -> True
  AstCase _ _ alttype alts -> case alttype of
    PrimAlt _ -> any altNeedsCap alts
    _ -> True
  AstLet _ binds body ->
    any bindNeedsCap binds || exprNeedsCap body
  AstLetNoEscape _ binds body ->
    any bindNeedsCap binds || exprNeedsCap body
  AstTick _ body -> exprNeedsCap body
  where
    altNeedsCap (AstAlt _ _ body) = exprNeedsCap body
    bindNeedsCap (AstBind _ rhs) = rhsNeedsCap rhs

-- | Whether a right-hand side needs '%cap'.
rhsNeedsCap :: AstRhs -> Bool
rhsNeedsCap (AstClosure _ _ _ _ body _ _) = exprNeedsCap body
rhsNeedsCap (AstConRhs {}) = True

-- | Split a full parameter list into register parameters and packed
-- overflow parameters for the given GPR budget: at most @limit@
-- register parameters survive (the last of which is the @ptr
-- %overflow@ slot when anything spills); the rest travel in the
-- packed caller-allocated struct in declaration order.
splitOverflow :: Int -> [LlvmType] -> ([LlvmType], [LlvmType])
splitOverflow limit tys
  | length tys <= limit = (tys, [])
  | otherwise = (take (limit - 1) tys ++ [TyPtr], drop (limit - 1) tys)

-- | Build a worker 'Sig' for a parameter list (captures first, then
-- explicit arguments) under the module triple's GPR budget.
mkSig :: String -> Bool -> [LlvmType] -> LlvmType -> Sig
mkSig triple hasCap userTys ret =
  let full = (if hasCap then [capTy] else []) ++ userTys
      (kept, overflow) = splitOverflow (targetFastccGprLimit triple) full
   in Sig kept ret hasCap overflow

-- | The packed overflow struct type for a signature ('TyStruct' of
-- the spilled lanes in declaration order; 'TyVoid' never appears
-- here because void formals lower to dummy word slots).
overflowStructTy :: Sig -> LlvmType
overflowStructTy sig = TyStruct False (sigOverflow sig)

-- | Current module triple (packing budgets derive from it).
getTriple :: M String
getTriple = M $ \st -> Right (stTriple st, st)

-- | Current function's '%cap' value for forwarding ('Nothing'
-- outside a capability-carrying function).
getCap :: M (Maybe LlvmValue)
getCap = M $ \st -> Right (stCap st, st)

-- | Set the current function's '%cap' value.
setCap :: Maybe LlvmValue -> M ()
setCap cap = M $ \st -> Right ((), st { stCap = cap })

-- | The '%cap' actual for a call: forward the current function's
-- capability, or the root capability object at cap-less entry
-- points (the @C@ @main@ wrappers).
capActual :: M LlvmValue
capActual = do
  found <- getCap
  pure (maybe (ValGlobal capGlobalName) id found)

-- | LLVM bit-counting intrinsics the lowerings record for
-- once-only declaration emission: @llvm.bswap.iN@ widths plus the
-- fixed @llvm.ctpop.i64@, @llvm.ctlz.i64@ and @llvm.cttz.i64@
-- spellings behind the 'Bits Word64' methods.
data UsedIntrinsic
  = IBswap Int
  | ICtpop
  | ICtlz
  | ICttz
  deriving (Eq, Ord, Show)

-- | Record use of an intrinsic declaration.
--
-- Membership is tested against 'stIntrinSet' (O(log n)); the
-- first-use-order list is newest-first and reversed once at the
-- module seal (see Note [B3 LLVM Emit Perf]).
noteIntrinsic :: UsedIntrinsic -> M ()
noteIntrinsic intr = M $ \st ->
  Right
    ( ()
    , if Set.member intr (stIntrinSet st)
        then st
        else st
          { stIntrins = intr : stIntrins st
          , stIntrinSet = Set.insert intr (stIntrinSet st)
          }
    )

-- | Record use of an @llvm.bswap.iN@ intrinsic declaration.
--
-- Membership is tested against 'stBswapSet' (O(log n)); the
-- first-use-order list is newest-first and reversed once at the
-- module seal (see Note [B3 LLVM Emit Perf]).
noteBswap :: Int -> M ()
noteBswap width = M $ \st ->
  Right
    ( ()
    , if Set.member width (stBswapSet st)
        then st
        else st
          { stBswap = width : stBswap st
          , stBswapSet = Set.insert width (stBswapSet st)
          }
    )

-- | Record use of a bit-manipulation intrinsic declaration (see Note
-- [Canonical Bit-Manipulation Lowering]): the full intrinsic name
-- (e.g. @"llvm.ctpop.i64"@) is accumulated so its declaration can be
-- emitted once per module.
--
-- Membership is tested against 'stBitIntrinSet' (O(log n)); the
-- first-use-order list is newest-first and reversed once at the
-- module seal (see Note [B3 LLVM Emit Perf]).
noteBitIntrin :: String -> M ()
noteBitIntrin name = M $ \st ->
  Right
    ( ()
    , if Set.member name (stBitIntrinSet st)
        then st
        else st
          { stBitIntrin = name : stBitIntrin st
          , stBitIntrinSet = Set.insert name (stBitIntrinSet st)
          }
    )

-- | Record use of a general C foreign declaration (see Note
-- [General C Foreign Calls]): the @(label, return, parameters)@
-- triple is accumulated so the module emits exactly one @CCC@
-- declaration per label. Re-noting a label with a differing
-- prototype is a loud drift failure, never a silent merge: two call
-- sites disagreeing on one C symbol's ABI would miscompile one of
-- them.
noteForeignDecl :: String -> LlvmType -> [LlvmType] -> M ()
noteForeignDecl label ret params = M $ \st ->
  case Map.lookup label (stForeignMap st) of
    Nothing ->
      Right
        ( ()
        , st
            { stForeign = (label, ret, params) : stForeign st
            , stForeignMap =
                Map.insert label (ret, params) (stForeignMap st)
            }
        )
    Just (r0, ps0)
      | r0 == ret && ps0 == params -> Right ((), st)
      | otherwise ->
          Left
            ("MstgToLlvmBitcode: foreign prototype drift for " ++ label)

-- | Parameter attributes for a signature: the leading '%cap' (when
-- present) is @noalias nonnull@; every other parameter is plain.
sigParamAttrs :: Sig -> [(LlvmType, [LlvmAttr])]
sigParamAttrs sig =
  zip (sigParams sig) (map attrsFor [0 :: Int ..])
  where
    attrsFor i
      | sigCap sig && i == 0 = [ANoAlias, ANonNull]
      | otherwise = []

-- | The authoritative interface of one link-unit member: the
-- 'topProtos' of ALL its top-level function bindings (no
-- reachability pruning: an unused-today export is still part of the
-- interface). 'MstgLlvmMultiLink' unions these across members so
-- every caller lowers against the callee owner's exact prototype;
-- any collection failure is a loud refusal.
docInterfaceProtos :: AstDoc -> Either String InterfaceProtoMap
docInterfaceProtos = docInterfaceProtosFor (mstgTriple, mstgDataLayout)

-- | 'docInterfaceProtos' under an explicit @(triple, datalayout)@:
-- cross-module callers must lower against interfaces computed under
-- the same target (packing budgets change signatures).
docInterfaceProtosFor
  :: (String, String) -> AstDoc -> Either String InterfaceProtoMap
docInterfaceProtosFor (triple, _) doc = case unM collect initSt of
  Left err -> Left err
  Right (protos, _) -> Right protos
  where
    binds = [bind | AstBindGroup _ bs <- astItems doc, bind <- bs]
    initSt = St
      { stNext = 0
      , stDone = []
      , stCur = ""
      , stRev = []
      , stEnv = []
      , stLoop = Nothing
      , stBack = []
      , stFresh = 0
      , stCode = 0
      , stFuncs = []
      , stGlobals = []
      , stStrs = []
      , stTriple = triple
      , stCap = Nothing
      , stBswap = []
      , stBitIntrin = []
      , stIntrins = []
      , stClosures = []
      , stForeign = []
      , stIntrinSet = Set.empty
      , stBswapSet = Set.empty
      , stBitIntrinSet = Set.empty
      , stForeignMap = Map.empty
      , stConMap = Map.empty
      , stBoxMap = Map.empty
      }
    collect = do
      topTypes <- eitherFail
        (fixResultTypes [] [(binderIdent b, r) | AstBind b r <- binds])
      tops <- mapM (declareTop topTypes) binds
      pure (topProtos tops)

-- | First-wins identifier index over the constructor table (see
-- Note [B3 LLVM Emit Perf]): 'show' keys (the established
-- 'identKey' idiom), built once per module in 'lowerDocWithLayoutTarget'.
conTableMap :: [AstConstructor] -> Map.Map String (Integer, Integer)
conTableMap cons =
  Map.fromListWith (\_ old -> old)
    [(show con, (tag, arity)) | AstConstructor con _ tag arity _ <- cons]

-- | Constructor-name index over the table: each name maps to its
-- table-ordered @(position, tag)@ hits (see Note [B3 LLVM Emit
-- Perf]), so box-family queries keep exact table order over
-- duplicate names without rescanning.
conNameTagTableMap :: [AstConstructor] -> Map.Map String [(Int, Integer)]
conNameTagTableMap cons =
  Map.fromListWith (flip (++))
    [ (identName con, [(pos, tag)])
    | (pos, AstConstructor con _ tag _ _) <- zip [0 :: Int ..] cons
    ]

-- | Layout index over the table (first declaration wins, matching
-- the list-comprehension take-first in 'conLayoutOf').
conLayoutTableMap :: [AstConstructor] -> Map.Map String ConstructorLayout
conLayoutTableMap cons =
  Map.fromListWith (\_ old -> old)
    [(show con, lay) | AstConstructor con _ _ _ lay <- cons]

-- | Tycon-parent index over the table: each parent maps to the
-- table-ordered @(tag, arity)@ of its constructors.
tyconConTableMap :: [AstConstructor] -> Map.Map String [(Integer, Integer)]
tyconConTableMap cons =
  Map.fromListWith (flip (++))
    [ (show parent, [(tag, arity)])
    | AstConstructor _ parent tag arity _ <- cons
    ]

findCon :: Ctx -> AstIdent -> M (Integer, Integer)
findCon _ctx ident = do
  table <- M $ \st -> Right (stConMap st, st)
  case Map.lookup (show ident) table of
    Just (tag, arity) -> pure (tag, arity)
    Nothing ->
      lowerFail
        ("MstgToLlvmBitcode: constructor not in table: " ++ show ident)

-- | Version-tolerant constructor lookup for external (non-home-unit)
-- library constructors (See Note [ByteString Builder Workers]):
-- match by defining module and constructor name only, ignoring the
-- package\/unit (which pins the exact dependency version and rots
-- across pins). Prefers the linked document's own entry (tag and
-- arity); anything else is a loud refusal, never an invented layout.
findExtCon :: Ctx -> String -> String -> M (AstIdent, Integer, Integer)
findExtCon ctx modName conName =
  case filter isWanted (ctxCons ctx) of
    (AstConstructor con _ tag arity _ : _) -> pure (con, tag, arity)
    [] ->
      lowerFail
        ("MstgToLlvmBitcode: constructor not in table: "
          ++ modName ++ "." ++ conName)
  where
    isWanted (AstConstructor con _ _ _ _) =
      identEntity con == ConstructorEntity
        && identNamespace con == "d"
        && identModule con == Just modName
        && identName con == conName

-- | Version-tolerant constructor tag lookup through the linked
-- document's type-constructor table (see Note [ByteString Builder
-- Workers]): for sums whose constructors the home modules never
-- mention (no datacon entry), the tag still resolves from the tycon's
-- declaration order. Anything else is a loud refusal.
resolveExtTag :: Ctx -> String -> String -> String -> M Integer
resolveExtTag ctx modName tcName conName =
  case
    [ tag
    | AstTycon tcId entries <- ctxTycons ctx
    , identEntity tcId == TyconEntity
    , identModule tcId == Just modName
    , identName tcId == tcName
    , (conId, tag) <- entries
    , identName conId == conName
    ] of
    (tag : _) -> pure tag
    [] ->
      lowerFail
        ("MstgToLlvmBitcode: constructor tag not in table: "
          ++ modName ++ "." ++ tcName ++ "." ++ conName)

-- | Result types of a closure RHS: the declared @type_reps@, or a
-- syntactic inference for bodies missing the annotation. Local
-- bindings (let-bound functions) extend the known-type map.
rhsTypes :: Ctx -> AstIdent -> [(AstIdent, [LlvmType])] -> AstRhs -> M [LlvmType]
rhsTypes ctx binder locals rhs = case rhs of
  AstClosure _ _ _ _ _ (Just reps) _ -> mapM (eitherFail . repType) reps
  AstClosure _ _ _ _ body Nothing _ -> inferTypes ctx binder locals body
  AstConRhs {} -> pure [TyPtr]

-- | Syntactic result-type inference for annotation-free bodies.
-- The known map covers locals, everything already in scope, and
-- top-level result types; an application the pure pass cannot see
-- through resolves exactly like the call will (module signatures,
-- external prototypes, then base-library builtins), so inference
-- agrees with lowering on every well-typed program and only refuses
-- what lowering would refuse.
inferTypes :: Ctx -> AstIdent -> [(AstIdent, [LlvmType])] -> AstExpr -> M [LlvmType]
inferTypes ctx binder locals expr = do
  envKnown <- envResultTypes
  case inferTypesPure (locals ++ envKnown ++ ctxTopTypes ctx) expr of
    Just tys -> pure tys
    Nothing -> case expr of
      AstApp callee args -> appInferredType ctx binder callee args
      -- A case scrutinizes one value down every alternative, so all
      -- alternatives share the body's result type: resolve through
      -- the first one exactly like the pure pass does (a well-typed
      -- program's alternatives always agree, and lowering types the
      -- same alternative the same way). Ticks carry no type.
      AstCase _ _ _ (AstAlt _ _ rhs : _) -> inferTypes ctx binder locals rhs
      AstTick _ body -> inferTypes ctx binder locals body
      -- A let floats auxiliary bindings (notably the saturated
      -- bottom PAPs GHC floats out of hot call sites) around the
      -- body: resolve the locals exactly like the pure pass does,
      -- then resolve the body with them in scope.
      AstLet _ binds body ->
        inferLetTypes ctx binder locals envKnown binds body
      AstLetNoEscape _ binds body ->
        inferLetTypes ctx binder locals envKnown binds body
      _ ->
        lowerFail
          ("MstgToLlvmBitcode: cannot infer result type (type_reps missing) for: "
             ++ show binder ++ " at: " ++ take 160 (show expr)
          )

-- | Result types under floated let bindings: the locals resolve
-- exactly like 'inferBindPure' resolves them (a binding the pure
-- pass cannot see through refuses loudly here, just as it would at
-- lowering), then the body resolves with them in scope.
inferLetTypes
  :: Ctx
  -> AstIdent
  -> [(AstIdent, [LlvmType])]
  -> [(AstIdent, [LlvmType])]
  -> [AstBind]
  -> AstExpr
  -> M [LlvmType]
inferLetTypes ctx binder locals envKnown binds body =
  case mapM (inferBindPure (locals ++ envKnown ++ ctxTopTypes ctx)) binds of
    Just localTypes -> inferTypes ctx binder (localTypes ++ locals) body
    Nothing ->
      lowerFail
        ("MstgToLlvmBitcode: cannot infer result type (type_reps missing) for: "
           ++ show binder ++ " at: " ++ take 160 (show body)
        )

-- | Result lanes of everything already in scope: values carry their
-- type, functions their (un-tupled) result, strings are pointers.
envResultTypes :: M [(AstIdent, [LlvmType])]
envResultTypes = M $ \st ->
  Right ([entry | Just entry <- map known (stEnv st)], st)
  where
    known (ident, EVVal _ t) = Just (ident, [t])
    known (ident, EVFun _ sig _) = Just (ident, unTupleTy (sigRet sig))
    known (ident, EVStr _ _) = Just (ident, [TyPtr])

-- | Lane list of one result type: an anonymous struct spreads to its
-- lanes, anything else is its own single lane.
unTupleTy :: LlvmType -> [LlvmType]
unTupleTy (TyStruct False tys) = tys
unTupleTy t = [t]

-- | Result lanes of an application, mirroring call resolution
-- ('lowerAppPlain' then 'lowerBuiltinApp'): module signatures,
-- external prototypes, then the fixed-shape base-library builtins.
-- 'withFile1' resolves through its known-function action exactly
-- like lowering does; anything else refuses loudly.
appInferredType :: Ctx -> AstIdent -> AstIdent -> [AstArg] -> M [LlvmType]
appInferredType ctx binder callee args =
  case actArgOf callee args of
    -- Action-carrying builtins ('withFile1', '@$wwithCString@',
    -- 'withCString') take their result lanes from the known action
    -- signature, ahead of the external prototype (whose lifted
    -- result would lose the action's value lanes).
    Just f -> do
      found <- lookupEnv f
      mine <- case found of
        Just (EVFun _ sig _) -> pure (Just sig)
        _ -> case lookup f (ctxTops ctx) of
          Just (EVFun _ sig _) -> pure (Just sig)
          _ -> pure Nothing
      case mine of
        Just sig -> pure (unTupleTy (sigRet sig))
        Nothing -> refuse
    Nothing -> case Map.lookup (mangleTop callee) (ctxSigMap ctx) of
      Just sig -> pure (unTupleTy (sigRet sig))
      Nothing -> case Map.lookup (mangleTop callee) (ctxExternal ctx) of
        Just proto -> pure (unTupleTy (cfpRet proto))
        Nothing -> case builtinInferredType callee of
          Just tys -> pure tys
          Nothing -> refuse
  where
    refuse =
      lowerFail
        ("MstgToLlvmBitcode: cannot infer result type (type_reps missing) for: "
           ++ show binder ++ " callee: " ++ show callee
        )
    actArgOf c as
      | isBaseFn c "GHC.Internal.IO.Handle.FD" "withFile1"
      , [_, _, AstVar f, _] <- as = Just f
      | isBaseFn c "GHC.Internal.Foreign.C.String.Encoding"
          "$wwithCString"
      , [_, _, AstVar f, _] <- as = Just f
      | isBaseFn c "GHC.Internal.Foreign.C.String.Encoding" "withCString"
      , [_, AstVar f, _] <- as = Just f
      | otherwise = Nothing

-- | Result lanes of the fixed-shape base-library builtins (mirrors
-- 'lowerBuiltinApp', which produces these exact types; error-like
-- bottoms infer as pointers since their value never observes).
-- 'withFile1' resolves through its action in 'appInferredType', so
-- it maps to 'Nothing' here.
builtinInferredType :: AstIdent -> Maybe [LlvmType]
builtinInferredType callee
  | isBaseFn callee "GHC.Internal.IO.Handle.Text" "hPutStr2" =
      Just [TyStruct False [TyPtr]]
  | isBaseFn callee "GHC.Internal.TopHandler" "runMainIO1" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Show" "itos" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Show" "$fShowCallStack_itos'" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Show" "showWord" = Just [TyPtr]
  -- Boxed fixed-width byte swaps (See Note [Boxed Word Byte Swaps]):
  -- each takes and returns one boxed word.
  | isBaseFn callee "GHC.Internal.Word" "byteSwap16" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Word" "byteSwap32" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Word" "byteSwap64" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Show" "$fShowInt_$cshow" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Show" "$fShowTuple2_go" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Show" "$fShowTuple3_go" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Float" "$fShowDouble_$sshowSignedFloat" =
      Just [TyPtr]
  | isBaseFn callee "GHC.Internal.List" "reverse1" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Base" "eqString" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Base" "map" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.List" "zip" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.List" "lookup" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Word" "$fBitsWord64_$cpopCount" =
      Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Word" "$fFiniteBitsWord64_$ccountLeadingZeros" =
      Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Word" "$fFiniteBitsWord64_$ccountTrailingZeros" =
      Just [TyPtr]
  | isBaseFn callee "GHC.Internal.List" "$w!!" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.List" "$wunsafeTake" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.List" "iterate" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.List" "lvl" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.List" "$wlenAcc" = Just [i64]
  -- 'cycle1'\/'head1' take the call stack and never return (See Note [Empty-List Error Closures]): the value is unreachable, so
  -- the lifted spelling is never observed.
  | isBaseFn callee "GHC.Internal.List" "cycle1" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.List" "head1" = Just [TyPtr]
  -- General spine append returns a lifted list (see Note [List
  -- Append]).
  | isBaseFn callee "GHC.Internal.Base" "++" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Foreign.Marshal.Alloc" "$wallocaBytesAligned" =
      Just [TyStruct False [TyPtr]]
  | isBaseFn callee "GHC.Internal.Err" "error" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.System.Exit" "exitFailure" =
      Just [TyStruct False [TyPtr]]
  | isBaseFn callee "GHC.Internal.IO.Handle" "hSetBuffering1" =
      Just [TyStruct False [TyPtr]]
  | isBaseFn callee "GHC.Internal.CString" "unpackCString#" = Just [TyPtr]
  -- 'getForeignEncoding' returns the boxed 'MkSolo#' of the synthetic
  -- foreign 'TextEncoding' (See Note [Foreign Text Encoding]).
  | isBaseFn callee "GHC.Internal.IO.Encoding" "getForeignEncoding" =
      Just [TyStruct False [TyPtr]]
  | isBaseFn callee "GHC.Internal.CString" "unpackCStringUtf8#" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.CString" "unpackAppendCString#" =
      Just [TyPtr]
  | isBaseFn callee "GHC.Internal.CString" "unpackAppendCStringUtf8#" =
      Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Real" "overflowError" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Real" "divZeroError" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerAbs" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerNegate" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerAdd" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerSub" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerMul" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerDiv" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerMod" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerDivMod" =
      Just [TyStruct False [TyPtr, TyPtr]]
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerQuotRem" =
      Just [TyStruct False [TyPtr, TyPtr]]
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerNe" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerGe" = Just [TyPtr]
  -- Unboxed 'Integer' comparisons return a bare 'Int#' 0\/1 (See Note [Canonical Integer Bignum Lowering]).
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerEq#" = Just [i64]
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerNe#" = Just [i64]
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerLt#" = Just [i64]
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerLe#" = Just [i64]
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerGt#" = Just [i64]
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerGe#" = Just [i64]
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerQuotRem#" =
      Just [TyStruct False [TyPtr, TyPtr]]
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerDivMod#" =
      Just [TyStruct False [TyPtr, TyPtr]]
  -- 'Num Int' methods return boxed 'Int's (see Note [Num Int
  -- Methods]).
  | isBaseFn callee "GHC.Internal.Num" "$fNumInt_$c+" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Num" "$fNumInt_$c-" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Num" "$fNumInt_$c*" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Num" "$fNumInt_$cnegate" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Num" "$fNumInt_$cabs" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Num" "$fNumInt_$csignum" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Num" "$fNumInt_$cfromInteger" = Just [TyPtr]
  -- Class-op spellings (see Note [Num Int Class-Op Dictionary
  -- Application]): dictionary-gated at lowering; the boxed result
  -- lane is a heap pointer either way.
  | isBaseFn callee "GHC.Internal.Num" "+" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Num" "-" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Num" "*" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Num" "negate" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Num" "abs" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Num" "signum" = Just [TyPtr]
  -- Finalizer-list execution returns its unit through the
  -- single-field struct (See Note [ForeignPtr Finalizers]).
  | isBaseFn callee "GHC.Internal.ForeignPtr" "addForeignPtrConcFinalizer2" =
      Just [TyStruct False [TyPtr]]
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerAnd" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerOr" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerXor" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerToInt#" = Just [i64]
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerFromWord#" =
      Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerToWord#" =
      Just [i64]
  | isBaseFn callee "GHC.Internal.Real" "$w$spowImpl1" = Just [TyPtr]
  -- The @(^)@ specialization at @Integer -> Integer -> Integer@
  -- (See Note [Integer Big-Exponent Power]): the pinned oracle
  -- exposes no unfolding for the @USPEC powImpl @Integer @Integer@
  -- rule, so the call survives to the backend and lowers through
  -- 'mstg.integerPow' after an exact range check.
  | isBaseFn callee "GHC.Internal.Real" "powImpl_$spowImpl2" = Just [TyPtr]
  -- Unboxed @(^)@-at-machine-word worker (see Note [Word Power
  -- Worker]): same base name as the @Integer@ worker above under a
  -- different GHC unique, but a different shape: two bare words in,
  -- one bare word out.
  | isBaseFn callee "GHC.Internal.Real" "$w$spowImpl" = Just [i64]
  | isBaseFn callee "GHC.Internal.Real" "$w$s%" =
      Just [TyStruct False [TyPtr, TyPtr]]
  | isBaseFn callee "GHC.Internal.Real" "$w$sreduce" =
      Just [TyStruct False [TyPtr, TyPtr]]
  | isBaseFn callee "GHC.Internal.Real" "$w$s$c+" =
      Just [TyStruct False [TyPtr, TyPtr]]
  | isVersionedBaseFn "GHC.Internal.Read" "$w$sreadNumber" callee = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Text.ParserCombinators.ReadP" "run" =
      Just [TyPtr]
  | isSuffixedBaseFn "GHC.Internal.Text.Read" "readEither" callee = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Err" "errorWithoutStackTrace" =
      Just [TyPtr]
  -- Bottoms infer as pointers since their value never observes (See Note [Diagnostic Bottoms] and See Note [Frozen Call Stacks and IO Errors]): 'moduleError' and the 'ioError' family trap; the
  -- 'withFrozenCallStack' entry is only valid with the 'ioError'
  -- bodies its lowering accepts, so the approximation can never
  -- materialize a mistyped value.
  | isBaseFn callee "GHC.Internal.Control.Exception.Base" "patError" =
      Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Control.Monad.Fail" "$fMonadFailIO_$cfail" =
      Just [TyPtr]
  | isExtFn callee "Data.ByteString" "moduleError" = Just [TyPtr]
  | isIoErrorFn callee = Just [TyPtr]
  -- 'throwIO' never returns observably (see Note [Exceptions Are
  -- Uncatchable]), so it infers as a pointer like the other
  -- bottoms.
  | isBaseFn callee "GHC.Internal.IO" "throwIO" = Just [TyPtr]
  | isBaseFn callee "GHC.Internal.Stack" "withFrozenCallStack" =
      Just [TyPtr]
  -- The 'Show Integer' worker returns a '[Char]' spine (see Note
  -- [Integer ShowsPrec Worker]).
  | isSuffixedBaseFn "GHC.Internal.Show" "$w$cshowsPrec" callee =
      Just [TyPtr]
  | otherwise = Nothing

-- | Pure syntactic result-type inference. Returns 'Nothing' when the
-- type depends on a binding whose type is not in the known map
-- (the caller retries once more is known, else refuses loudly).
inferTypesPure :: [(AstIdent, [LlvmType])] -> AstExpr -> Maybe [LlvmType]
inferTypesPure known expr = case expr of
  AstLit lit -> (: []) <$> eitherToMaybe (litType lit)
  AstCon {} -> Just [TyPtr]
  -- A call the pure pass cannot see through (not a local, not yet
  -- in scope) resolves exactly like the call will: fixed-shape
  -- builtins — including bottoms, which infer as pointers since
  -- their value never observes — carry their lowering result type
  -- (see 'builtinInferredType'). Signature and external prototypes
  -- stay with 'appInferredType', which sees the full context.
  AstApp ident _ -> case lookup ident known of
    Just tys -> Just tys
    Nothing -> builtinInferredType ident
  AstOp _ _ reps _ -> eitherToMaybe (mapM repType reps)
  AstCase _ _ _ [] -> Nothing
  AstCase _ _ _ (AstAlt _ _ rhs : _) -> inferTypesPure known rhs
  AstLet _ binds body -> do
    localTypes <- mapM (inferBindPure known) binds
    inferTypesPure (localTypes ++ known) body
  AstLetNoEscape _ binds body -> do
    localTypes <- mapM (inferBindPure known) binds
    inferTypesPure (localTypes ++ known) body
  AstTick _ body -> inferTypesPure known body

-- | Result types of one binding for inference purposes.
inferBindPure
  :: [(AstIdent, [LlvmType])] -> AstBind -> Maybe (AstIdent, [LlvmType])
inferBindPure known (AstBind binder rhs) = case rhs of
  AstClosure _ _ _ _ _ (Just reps) _ ->
    (binderIdent binder,) <$> eitherToMaybe (mapM repType reps)
  AstClosure _ _ _ _ body Nothing _ ->
    (binderIdent binder,) <$> inferTypesPure known body
  AstConRhs {} -> Just (binderIdent binder, [TyPtr])

eitherToMaybe :: Either a b -> Maybe b
eitherToMaybe (Right val) = Just val
eitherToMaybe _ = Nothing

-- | Whether an expression applies the given function in tail
-- position (through case alternatives, let bodies and ticks).
isSelfTail :: AstIdent -> AstExpr -> Bool
isSelfTail ident expr = case expr of
  AstApp callee _ -> callee == ident
  AstCase _ _ _ alts -> any (isSelfTail ident . altBody) alts
  AstLet _ _ body -> isSelfTail ident body
  AstLetNoEscape _ _ body -> isSelfTail ident body
  AstTick _ body -> isSelfTail ident body
  _ -> False

altBody :: AstAlt -> AstExpr
altBody (AstAlt _ _ body) = body

-- ---------------------------------------------------------------------------
-- * Coercions
-- ---------------------------------------------------------------------------

intConst :: LlvmType -> Integer -> LlvmValue
intConst t n = ValConst (ConstInt t n)

-- | Coerce an integer\/word\/float\/double value to an i64 payload
-- word (narrow ints via zero extension, floats via numeric bitcast).
-- Only explicit user address primops (@minusAddr#@ and friends) may
-- pass pointers here; every heap payload routes through 'coerceWord'
-- (word lane) or the pointer lane instead, so heap traffic never
-- materializes @ptrtoint@.
coerceI64 :: (LlvmValue, LlvmType) -> M LlvmValue
coerceI64 (val, ty) = case ty of
  TyInt 64 -> pure val
  TyInt w
    | w < 64 -> emitV (ICast CZExt val i64)
    | otherwise -> emitV (ICast CTrunc val i64)
  TyFloat -> do
    asI32 <- emitV (ICast CBitCast val (TyInt 32))
    emitV (ICast CZExt asI32 i64)
  TyDouble -> emitV (ICast CBitCast val i64)
  TyPtr -> emitV (ICast CPtrToInt val i64)
  _ ->
    lowerFail
      ("MstgToLlvmBitcode: cannot coerce to payload word: " ++ show ty)

-- | Coerce a value to a target type, inserting casts. Signed integer
-- widening uses sign extension (GHC's unboxed integers are signed);
-- booleans zero-extend.
coerceTo :: (LlvmValue, LlvmType) -> LlvmType -> M LlvmValue
coerceTo (val, from) to
  | from == to = pure val
  | otherwise = case (from, to) of
      (TyInt w1, TyInt w2)
        | w1 < w2 ->
            emitV
              (ICast (if w1 == 1 then CZExt else CSExt) val to)
        | w1 > w2 -> emitV (ICast CTrunc val to)
      -- Representation crossings never launder: an integer in
      -- lifted position is boxed ('I#'), a double\/float in lifted
      -- position is boxed ('D#'\/'F#', see Note [Box Family
      -- Unboxing]), and a heap object in first-order position is
      -- entered and unboxed (see 'unboxTo').
      (TyInt _, TyPtr) -> do
        (boxed, _) <- boxInt (val, from)
        pure boxed
      (TyDouble, TyPtr) -> do
        (boxed, _) <- boxScalar "D#" (val, from)
        pure boxed
      (TyFloat, TyPtr) -> do
        (boxed, _) <- boxScalar "F#" (val, from)
        pure boxed
      (TyInt 64, TyFloat) -> do
        narrow <- emitV (ICast CTrunc val (TyInt 32))
        emitV (ICast CBitCast narrow to)
      (TyInt 64, TyDouble) -> emitV (ICast CBitCast val to)
      (TyPtr, TyInt _) -> unboxTo to val
      (TyPtr, TyFloat) -> unboxTo to val
      (TyPtr, TyDouble) -> unboxTo to val
      (TyPtr, TyPtr) -> pure val
      -- Erased 'void'/state: the empty struct carries no information, so
      -- any value drops to it (sequencing only, never observed).
      (_, TyStruct False []) -> pure (ValConstTy to ConstUndef)
      -- Single-field structs ('Solo#'-shaped state results) project
      -- to any target: 'Solo# x' has the runtime rep of 'x'.
      (TyStruct False [t], want) -> do
        comp <- emitV (IExtractValue val [0])
        coerceTo (comp, t) want
      _ ->
        lowerFail
          ("MstgToLlvmBitcode: cannot coerce " ++ show from
             ++ " to " ++ show to
          )

-- ---------------------------------------------------------------------------
-- * Calls, heap objects, thunks, strings
-- ---------------------------------------------------------------------------

-- | Demote a tail call to a plain call when it would carry a
-- caller-stack address. A @tail@/@musttail@ call lets the backend
-- reuse the caller's stack frame, so the packed @%overflow@ struct --
-- caller-allocated by 'buildOverflowStruct' with 'alloca' -- would
-- dangle: the callee's own frame setup (spills, fresh allocas)
-- clobbers it before its entry loads run, misreading as
-- clobbered-stack garbage. Spilling tail calls therefore always
-- lower as plain calls; only register-only shapes keep their tail
-- marker. Purely a codegen-safety demotion, never a semantics change
-- (See Note [Tail-Call Fastcc Continuation Jumps]).
tailKindFor :: Sig -> TailKind -> TailKind
tailKindFor sig tk
  | null (sigOverflow sig) = tk
  | otherwise = case tk of
      TailCall -> TailNone
      TailMustTail -> TailNone
      TailNone -> TailNone
      TailNoTail -> TailNoTail

-- | Direct call through the whole-module prototype table. When the
-- callee is pinned in 'ctxProtos' (top-level functions, runtime and
-- external symbols), the call uses exactly the authoritative
-- 'TyFun' and refuses loudly on any drift; otherwise (locally
-- outlined codes) it uses the call-site signature and the
-- 'canonicalizeModule' post-pass pins it to the definition.
-- Spilling shapes demote the marker via 'tailKindFor' (a @tail@ or
-- @musttail@ jump would hand the callee a frame under which the
-- caller-allocated overflow struct dangles); callers that guarantee
-- no caller-stack address crosses (heap-allocated overflow or a
-- reused incoming slot) use 'directCallKeep' instead.
directCall :: TailKind -> Ctx -> String -> Sig -> [LlvmValue] -> M LlvmValue
directCall tk ctx name sig argVals =
  directCallKeep (tailKindFor sig tk) ctx name sig argVals

-- | Direct call that keeps the requested 'TailKind' verbatim (See Note [Apply Trampoline Tail Calls]): the caller guarantees no
-- caller-stack address crosses the jump, so the marker survives even
-- for spilling shapes. The whole-module prototype assertion still
-- applies unchanged.
directCallKeep :: TailKind -> Ctx -> String -> Sig -> [LlvmValue] -> M LlvmValue
directCallKeep tk ctx name sig argVals = do
  (funTy, cc) <- case Map.lookup name (ctxProtos ctx) of
    Just proto -> do
      let wantTy = protoFuncType proto
      if cfpRet proto == sigRet sig
        && cfpParams proto == sigParams sig
        && not (cfpVarArgs proto)
        then pure (wantTy, cfpCC proto)
        else
          lowerFail
            ("MstgToLlvmBitcode: prototype drift calling " ++ name
               ++ ": call-site " ++ show (sigParams sig)
               ++ " -> " ++ show (sigRet sig)
               ++ " /= table " ++ show wantTy
            )
    Nothing -> pure (TyFun (sigRet sig) (sigParams sig) False, CCFast)
  -- B3 fail-closed: an actual-count drift against the callee signature
  -- is an ABI mismatch, never a silent coercion or a late backend
  -- rejection: refuse here, before any instruction is emitted.
  if length argVals /= length (sigParams sig)
    then lowerFail
      ("MstgToLlvmBitcode: arity drift calling " ++ name
         ++ ": expected " ++ show (length (sigParams sig))
         ++ ", got " ++ show (length argVals)
      )
    else pure ()
  if sigRet sig == TyVoid
    then do
      _ <- emit (ICall tk cc funTy (ValGlobal name) argVals [])
      pure (ValConstTy TyPtr ConstNull)
    else emitV (ICall tk cc funTy (ValGlobal name) argVals [])

-- | Call a callee known by signature, coercing actuals to parameters.
-- A leading '%cap' is forwarded (or rooted at 'capGlobalName'), and
-- packed overflow arguments are materialized into a caller-allocated
-- struct behind the trailing @ptr %overflow@ register parameter in
-- declaration order (deterministic on every target). The 'TailKind'
-- marks tail-position calls ('TailCall', returned to the caller)
-- separately from value-position calls ('TailNone'); it is only ever
-- an optimization hint, never a semantics change (see Note
-- [Tail-Call Fastcc Continuation Jumps]).
callWith
  :: TailKind
  -> Ctx
  -> String
  -> Sig
  -> [(LlvmValue, LlvmType)]
  -> M (LlvmValue, LlvmType)
callWith tk ctx name sig actuals = do
  (capVs, keptVals, overflowVals) <- prepareCallActuals name sig actuals
  overflowPtr <- case sigOverflow sig of
    [] -> pure []
    _ -> (: []) <$> buildOverflowStruct sig overflowVals
  val <- directCall tk ctx name sig (capVs ++ keptVals ++ overflowPtr)
  pure (val, sigRet sig)

-- Note [Apply Trampoline Tail Calls]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A generic-apply trampoline ('emitApplyTramp', see Note [First-Class
-- Function Values]) unpacks one candidate's captures from the heap
-- object and direct-calls its code with the site actuals. Its inner
-- call is always in tail position (the result is returned directly),
-- so a closure-dispatched worker loop must cross it without consuming
-- a native frame per dispatched iteration ('INV-STACK-001',
-- 'INV-STACK-004'): the stack-allocated overflow struct plus a demoted
-- plain call grows the native stack by one frame on every lap (observed
-- live as a native-stack segfault at canonical size), while the
-- heap-allocated overflow struct plus the preserved @tail@ hint runs
-- every lap frameless (cf. 'heapOverflowArgs' and the spilling tail
-- shapes in 'lowerDirectTail').
--
-- The trampoline therefore never forwards the 'callWith' alloca: it
-- coerces its actuals with 'prepareCallActuals' (shared with the
-- value-position path, so both pack identically), materializes any
-- packed overflow lanes with 'heapOverflowArgs' (one libc-'malloc'
-- cell, sized at 8 bytes per lane, which always covers the backend's
-- scalar lanes; heap memory outlives the frame-reusing jump, so no
-- caller-stack address crosses it), and crosses with 'directCallKeep',
-- which keeps the requested @tail@ marker instead of demoting it
-- (compare 'directCall', which demotes spilling shapes via
-- 'tailKindFor'). Register-only callees cross with no allocation at
-- all. The crossing rule mirrors the 'lowerDirectTail' spilling table
-- (same-layout slot reuse, heap cell, @musttail@ only under positional
-- agreement, @tail@ hint otherwise), so trampolines and direct tail
-- calls verify identically under @opt -passes=verify@: the LLVM
-- verifier's @musttail@ prototype rule is never violated and no
-- @musttail@ ABI rule is ever bent. The whole shape is 100% general:
-- no benchmark, symbol, or constant is special-cased anywhere on this
-- path (see 'INV-QUAL-006').
-- See Note [Apply Trampoline Tail Calls] at 'prepareCallActuals',
-- 'directCallKeep', 'callWithHeap' and 'emitApplyTramp'.

-- | Coerce call-site actuals against a callee signature and split them
-- into capability, register-lane and overflow-lane actuals (see Note
-- [Apply Trampoline Tail Calls]). Shared by the value-position
-- 'callWith' path (caller-allocated struct) and the trampoline
-- 'callWithHeap' path (heap-allocated struct), so both pack
-- identically: captures plus explicit arguments line up against
-- @sigUserRegs sig ++ sigOverflow sig@ in declaration order.
prepareCallActuals
  :: String
  -> Sig
  -> [(LlvmValue, LlvmType)]
  -> M ([LlvmValue], [LlvmValue], [LlvmValue])
prepareCallActuals name sig actuals = do
  let full = sigUserRegs sig ++ sigOverflow sig
  if length actuals /= length full
    then
      lowerFail
        ("MstgToLlvmBitcode: arity mismatch calling " ++ name
           ++ ": expected " ++ show (length full)
           ++ ", got " ++ show (length actuals)
        )
    else do
      coerced <- mapM (uncurry coerceTo') (zip actuals full)
      let nKept = length (sigUserRegs sig)
          (keptVals, overflowVals) = splitAt nKept coerced
      capVals <- if sigCap sig then (: []) <$> capActual else pure []
      pure (capVals, keptVals, overflowVals)
  where
    coerceTo' (v, t) want = coerceTo (v, t) want

-- | Call a callee known by signature with heap-allocated packed
-- overflow (See Note [Apply Trampoline Tail Calls]): like 'callWith',
-- but overflow lanes travel in a 'heapOverflowArgs' cell and the jump
-- keeps its 'TailKind' via 'directCallKeep', so a tail-position cross
-- never forwards a caller-stack address and never consumes a native
-- frame per call. Used by 'emitApplyTramp'; value-position calls keep
-- the 'callWith' alloca.
callWithHeap
  :: TailKind
  -> Ctx
  -> String
  -> Sig
  -> [(LlvmValue, LlvmType)]
  -> M (LlvmValue, LlvmType)
callWithHeap tk ctx name sig actuals = do
  (capVs, keptVals, overflowVals) <- prepareCallActuals name sig actuals
  overflowPtr <- case sigOverflow sig of
    [] -> pure []
    _ -> (: []) <$> heapOverflowArgs sig overflowVals
  val <- directCallKeep tk ctx name sig (capVs ++ keptVals ++ overflowPtr)
  pure (val, sigRet sig)

-- | Materialize packed overflow arguments into a caller-allocated
-- struct: @insertvalue@ chain on @undef@, one @alloca@, one store.
-- The struct lives in the caller's frame, so every dynamic call
-- (including recursion) gets a private overflow frame and nested
-- calls cannot clobber live overflow values.
buildOverflowStruct :: Sig -> [LlvmValue] -> M LlvmValue
buildOverflowStruct sig vals = do
  let sty = overflowStructTy sig
      base = ValConstTy sty ConstUndef
  if length vals /= length (sigOverflow sig)
    then lowerFail "MstgToLlvmBitcode: internal: overflow arity drift"
    else pure ()
  struct <- foldM insert base (zip [0 :: Int ..] vals)
  slot <- emitV (IAlloca sty (intConst i64 1) (Just 8))
  _ <- emit (IStore struct slot (Just 8) False)
  pure slot
  where
    insert acc (idx, val) = emitV (IInsertValue acc val [idx])

-- | Bind packed overflow parameters in a callee prologue: the
-- trailing @ptr %overflow@ register points at the caller's struct;
-- load each lane at its declaration-order index. Callee entry
-- materializes every overflow argument into SSA before any nested
-- call, so later argument-buffer traffic cannot clobber live values.
loadOverflowArgs :: Sig -> LlvmValue -> M [LlvmValue]
loadOverflowArgs sig slot = do
  let sty = overflowStructTy sig
      lane (idx, ty) = do
        addr <-
          emitV
            (IGetElementPtr True sty slot
              [intConst i64 0, intConst i32 (fromIntegral idx)])
        emitV (ILoad ty addr Nothing False)
  mapM lane (zip [0 :: Int ..] (sigOverflow sig))

-- | Materialize the entered heap object into the explicit Fiber
-- root-spill slot ('INV-STACK-003') before a safe-point call that
-- may suspend, relocate, or unwind (thunk forcing).
spillFiberRoot :: LlvmValue -> M ()
spillFiberRoot obj = do
  _ <- emit (IStore obj (ValGlobal fiberRootName) Nothing False)
  pure ()

-- | Decrement the bounded direct-call fuel on a cross-signature
-- tail-position direct call that cannot carry @musttail@
-- ('INV-STACK-001', 'INV-STACK-004'). Accounting-only until the
-- top-level RTS scheduler loop exists to consume a zero trip.
tickDirectDepth :: M ()
tickDirectDepth = do
  depthAddr <-
    emitV
      (IGetElementPtr True (TyStruct False [i64]) (ValGlobal capGlobalName)
        [intConst i64 0, intConst i32 0])
  depth <- emitV (ILoad i64 depthAddr Nothing False)
  next <- emitV (IBinop BSub [] i64 depth (intConst i64 1))
  _ <- emit (IStore next depthAddr Nothing False)
  pure ()

-- | Emit the explicit stack-bound check for one safe point (See
-- Note [W280 Explicit Safe-Point Stack Bounds] in 'MstgToLlvm'):
-- 'BoundCheck' at allocation and thunk-forcing safe points loads
-- @mstg.stackDepth@ and @mstg.stackLimit@, compares signed @>=@,
-- and branches to a fresh overflow block (trapping via
-- @mstg.abort@ + @unreachable@, exactly 'trapHere') or the fresh
-- continuation block the caller then emits into. 'BoundBounce'
-- additionally increments the depth word first, marking one
-- bounded recursive-closure tail bounce. Noreturn-trap classes
-- emit nothing. The limit word checked is the pinned
-- 'defaultStackLimit' global, never a baked-in constant at the
-- site, so 'auditStackBounds' sees one auditable shape.
emitStackBound :: CallClass -> Bool -> M ()
emitStackBound cc recursive =
  case stackBoundAction (StackBound cc recursive defaultStackLimit) of
    BoundNone -> pure ()
    _ -> do
      ovfBlk <- fresh "stack.ovf"
      contBlk <- fresh "stack.cont"
      firstTmp <- M $ \st -> Right (stNext st, st)
      insts <- eitherFail
        (lowerStackBoundSeq
          (StackBound cc recursive defaultStackLimit) contBlk ovfBlk firstTmp)
      mapM_ emit insts
      beginBlock ovfBlk
      trapHere
      beginBlock contBlk

-- | Heap object type with @n@ fat-slot payloads: @tag@ plus one
-- @(i64 word, ptr link)@ lane pair per payload. Every lane is 8
-- bytes, so the object is @8 * (1 + 2 * n)@ bytes with no padding.
objType :: Int -> LlvmType
objType n = TyStruct False (i64 : concat (replicate n [i64, TyPtr]))

-- | Minimal prefix view covering payload @k@: valid for any object
-- with at least @k + 1@ payloads, because every object type is a
-- structural prefix extension of this view (field offsets are
-- prefix-stable). The forcer's header view is 'objType' 1.
objView :: Int -> LlvmType
objView k = objType (k + 1)

-- | Field indices of payload @k@: word lane @1 + 2k@, pointer lane
-- @2 + 2k@. Field 0 is always the tag.
wordField, ptrField :: Int -> Int
wordField k = 1 + 2 * k
ptrField k = 2 + 2 * k

-- | Address of a struct field (@i32@ field index, as LLVM requires
-- for struct element types). Delegates to 'gepField' so the fat-slot
-- field address shares one canonical shape with the typed-closure
-- builder; the emitted @getelementptr@ is unchanged.
fieldAddr :: LlvmValue -> LlvmType -> Int -> M LlvmValue
fieldAddr obj sty k = emitCb (gepField obj sty k)

-- | Coerce a first-order value to its word-lane representation.
-- Pointers are refused loudly (they ride the pointer lane);
-- float\/double use numeric bitcasts only.
coerceWord :: (LlvmValue, LlvmType) -> M LlvmValue
coerceWord (val, ty) = case ty of
  TyInt 64 -> pure val
  TyInt w
    | w < 64 -> emitV (ICast CZExt val i64)
    | otherwise -> emitV (ICast CTrunc val i64)
  TyFloat -> do
    asI32 <- emitV (ICast CBitCast val (TyInt 32))
    emitV (ICast CZExt asI32 i64)
  TyDouble -> emitV (ICast CBitCast val i64)
  TyPtr ->
    lowerFail
      "MstgToLlvmBitcode: pointer in word lane (use the pointer lane)"
  _ ->
    lowerFail
      ("MstgToLlvmBitcode: cannot coerce to payload word: " ++ show ty)

-- | Coerce a word-lane value back to a first-order type (inverse of
-- 'coerceWord'). Pointers are refused loudly (use 'loadPtr').
coerceFromWord :: (LlvmValue, LlvmType) -> LlvmType -> M LlvmValue
coerceFromWord (val, _) want = case want of
  TyInt 64 -> pure val
  TyInt w
    | w == 64 -> pure val
    | otherwise -> emitV (ICast CTrunc val (TyInt w))
  TyFloat -> do
    narrow <- emitV (ICast CTrunc val (TyInt 32))
    emitV (ICast CBitCast narrow TyFloat)
  TyDouble -> emitV (ICast CBitCast val TyDouble)
  TyPtr ->
    lowerFail
      "MstgToLlvmBitcode: pointer from word lane (use the pointer lane)"
  TyStruct False [] -> pure (ValConstTy want ConstUndef)
  _ ->
    lowerFail
      ("MstgToLlvmBitcode: cannot coerce from payload word to: "
         ++ show want)

-- | Allocate a heap object with the given tag and typed payloads.
-- Each payload is stored in its lane (words via 'coerceWord',
-- pointers directly); the idle lane is zeroed so no uninitialized
-- malloc memory is observable. The allocator call carries @noalias@
-- on its return group (fresh object); parameters never do.
allocObject :: LlvmValue -> [(LlvmValue, LlvmType)] -> M (LlvmValue, LlvmType)
allocObject tag payloads = do
  lanes <- mapM toLanes payloads
  allocLanes tag lanes
  where
    toLanes (val, ty)
      | ty == TyPtr = pure (intConst i64 0, val)
      | otherwise = do
          w <- coerceWord (val, ty)
          pure (w, ValConstTy TyPtr ConstNull)

-- | Allocate a heap object from explicit @(word, pointer)@ lane
-- pairs, storing both lanes verbatim. Used when a payload must be
-- copied opaquely (its static type is unknown at the copy site).
allocLanes
  :: LlvmValue -> [(LlvmValue, LlvmValue)] -> M (LlvmValue, LlvmType)
allocLanes tag lanes = do
  emitStackBound CcAlloc False
  let n = length lanes
      sty = objType n
      size = intConst i64 (fromIntegral (8 * (1 + 2 * n)))
      allocTy = TyFun TyPtr [i64] False
  obj <-
    emitV
      (ICall TailNone CCFast allocTy (ValGlobal "mstg.alloc") [size] [ANoAlias])
  tagWord <- coerceTo (tag, i64) i64
  tagPtr <- fieldAddr obj sty 0
  _ <- emit (IStore tagWord tagPtr Nothing False)
  mapM_ (storeSlot obj sty) (zip [0 :: Int ..] lanes)
  pure (obj, TyPtr)
  where
    storeSlot obj sty (k, (w, p)) = do
      wAddr <- fieldAddr obj sty (wordField k)
      _ <- emit (IStore w wAddr Nothing False)
      pAddr <- fieldAddr obj sty (ptrField k)
      _ <- emit (IStore p pAddr Nothing False)
      pure ()

-- | Load payload @k@'s word lane (i64) from a heap object.
loadWord :: LlvmValue -> Int -> M LlvmValue
loadWord obj k = do
  addr <- fieldAddr obj (objView k) (wordField k)
  emitV (ILoad i64 addr Nothing False)

-- | Load payload @k@'s pointer lane ('TyPtr') from a heap object.
loadPtr :: LlvmValue -> Int -> M LlvmValue
loadPtr obj k = do
  addr <- fieldAddr obj (objView k) (ptrField k)
  emitV (ILoad TyPtr addr Nothing False)

-- | Store payload @k@'s pointer lane ('TyPtr') of a heap object
-- (see Note [External Linked Callees]): the mirror of 'loadPtr',
-- used only to link freshly allocated cells the traversal itself
-- owns (never shared closures), so no observable sharing is
-- mutated.
storePtrLane :: LlvmValue -> Int -> LlvmValue -> M ()
storePtrLane obj k val = do
  addr <- fieldAddr obj (objView k) (ptrField k)
  _ <- emit (IStore val addr Nothing False)
  pure ()

-- | Load a payload at its static type: pointers from the pointer
-- lane, everything else from the word lane.
loadTypedPayload :: LlvmValue -> Int -> LlvmType -> M LlvmValue
loadTypedPayload obj k ty
  | ty == TyPtr = loadPtr obj k
  | otherwise = do
      w <- loadWord obj k
      coerceFromWord (w, i64) ty

-- | Load the tag of a heap object (field 0).
loadTag :: LlvmValue -> M LlvmValue
loadTag obj = do
  addr <- fieldAddr obj (objType 0) 0
  emitV (ILoad i64 addr Nothing False)

-- | Force a heap object pointer to WHNF, returning the evaluated
-- object pointer. Both sides are opaque 'TyPtr': no cast, in either
-- direction, on any forcing path. The entered object is spilled to
-- the explicit Fiber root slot first ('INV-STACK-003'), and the
-- current '%cap' is forwarded.
forceObj :: LlvmValue -> M LlvmValue
forceObj obj = do
  emitStackBound CcForce False
  let forceTy = TyFun TyPtr [TyPtr, TyPtr] False
  spillFiberRoot obj
  cap <- capActual
  emitV
    (ICall TailNone CCFast forceTy (ValGlobal "mstg.forceThunk") [obj, cap] [])

-- | Module constructor table (front-end constructors plus runtime
-- fallbacks), for representation crossings that need box tags.
-- | 'getCons'\/'stCons' were removed in the B3 pass:
-- constructor-table queries resolve through the 'stConMap' \/
-- 'stBoxMap' indexes (see Note [B3 LLVM Emit Perf]) instead of
-- rescanning a table list.

-- Note [Box Family Unboxing]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- GHC's fixed-width boxes share the machine-word fat-slot lane:
-- 'W64#' carries the same 64-bit payload as 'W#', 'I32#'\/'W32#'
-- the same 32-bit payload as 'C#', and so on down to 8 bits;
-- 'D#' rides the word lane as float bits exactly like the numeric
-- float conversions (see the fat-slot contract), and 'F#' as
-- zero-extended 32-bit payload. Boxing and unboxing are therefore
-- width-directed, never spelling-directed: 'coerceTo' boxes any
-- 'Double#' to 'D#' (any 'Float#' to 'F#'), and 'unboxTo' accepts
-- every declared spelling of the target width's family, so a
-- program using only 'W64#' (or only 'D#') lowers whether or not it
-- also mentions 'I#'. Narrowing is exact ('coerceFromWord'
-- truncates; 'coerceWord' zero-extends unsigned payloads), and a
-- width with no declared box at all refuses loudly instead of
-- inventing a tag. The three use sites below carry the back-link.
--
-- | Box constructor tags accepted when unboxing to a first-order
-- type. Every listed spelling is recognized ('I#'\/'W#' for
-- machine words, 'I64#'\/'W64#' for fixed-width 64-bit boxes,
-- 'C#'\/'I32#'\/'W32#' for 32-bit codepoints\/words, the
-- 16\/8-bit fixed-width pairs, 'F#'\/'D#' for floats\/doubles);
-- only constructors the document actually declares are accepted,
-- so a program casing on 'W64#' works whether or not it also
-- mentions 'I#'. No declared member of the target width's family is
-- a loud lowering failure (a first-order flow with no box in scope
-- cannot be entered). See Note [Box Family Unboxing].
unboxTagsFor :: LlvmType -> M [Integer]
unboxTagsFor want = case want of
  TyInt 64 -> tags ["I#", "W#", "I64#", "W64#"]
  TyInt 32 -> tags ["C#", "I32#", "W32#"]
  TyInt 16 -> tags ["I16#", "W16#"]
  TyInt 8 -> tags ["I8#", "W8#"]
  TyFloat -> tags ["F#"]
  TyDouble -> tags ["D#"]
  _ ->
    lowerFail
      ("MstgToLlvmBitcode: cannot unbox to: " ++ show want)
  where
    -- Name-indexed lookup (see Note [B3 LLVM Emit Perf]): hits are
    -- re-sorted by table position, so multi-name queries emit in
    -- exactly the old table-scan order.
    tags names = do
      table <- M $ \st -> Right (stBoxMap st, st)
      let hits = concatMap (\name -> Map.findWithDefault [] name table) names
          ordered =
            map snd (sortBy (\(a, _) (b, _) -> compare a b) hits)
      case ordered of
        [] ->
          lowerFail
            ("MstgToLlvmBitcode: no declared box constructor for "
               ++ show want
               ++ " (want one of: "
               ++ show names
               ++ ")")
        found -> pure found

-- | Enter a heap object and read its first-order payload. The forced
-- object must be a single-word box ('I#'\/'W#' for integers and
-- words, 'C#' for chars, 'F#'\/'D#' for floats\/doubles) or a scalar
-- indirection (a memoized thunk result, whose payload 0 is the
-- value); anything else -- a data cell, an unevaluated leftover, a
-- raw address -- traps loudly instead of laundering the pointer. This
-- is how lifted references (thunks, boxes) materialize in unlifted
-- position: the reference is entered, never cast. (A pointer-valued
-- indirection never reaches the tag check: 'forceObj' chases it to
-- the final object first.)
-- | Tag of the named single-word box (first table declaration
-- wins, matching the old take-first scan; see Note [B3 LLVM Emit
-- Perf]). The second argument is the refusal message fragment for a
-- missing declaration.
boxTagFor :: String -> String -> M Integer
boxTagFor name why = do
  table <- M $ \st -> Right (stBoxMap st, st)
  case concatMap (\key -> Map.findWithDefault [] key table) [name] of
    ((_, tag) : _) -> pure tag
    [] ->
      lowerFail
        ("MstgToLlvmBitcode: " ++ name ++ " constructor missing (" ++ why ++ ")")

unboxTo :: LlvmType -> LlvmValue -> M LlvmValue
unboxTo want obj = do
  boxTags <- unboxTagsFor want
  let tags = indTag : boxTags
  forced <- forceObj obj
  tag <- loadTag forced
  hits <- mapM (emitV . ICmp ICmpEq i64 tag . intConst i64) tags
  let orAll (first : rest) = loop first rest
      orAll [] =
        lowerFail "MstgToLlvmBitcode: internal: empty box tag set"
      loop acc [] = pure acc
      loop acc (next : more) = do
        combined <- emitV (IBinop BOr [] i1 acc next)
        loop combined more
  isBox <- orAll hits
  tBad <- fresh "unbox.bad"
  tOk <- fresh "unbox.ok"
  tJoin <- fresh "unbox.join"
  _ <- emit (ICondBr isBox tOk tBad)
  beginBlock tBad
  trapHere
  beginBlock tOk
  w <- loadWord forced 0
  v <- coerceFromWord (w, i64) want
  _ <- emit (IBr tJoin)
  beginBlock tJoin
  pure v

-- | Box a machine integer as an 'I#' heap object (used when an
-- unboxed integer flows into lifted position).
boxInt :: (LlvmValue, LlvmType) -> M (LlvmValue, LlvmType)
boxInt (v, ty) = do
  w <- coerceWord (v, ty)
  tag <- boxTagFor "I#" "cannot box Int"
  allocObject (intConst i64 tag) [(w, i64)]

-- | Box a first-order scalar in the named single-word box (see Note
-- [Box Family Unboxing]): 'D#' for 'Double#' (64-bit payload) and
-- 'F#' for 'Float#' (32-bit payload, zero-extended into the word
-- lane exactly like every other narrow payload, so 'coerceFromWord'
-- truncates it back). A missing declaration is a loud lowering
-- failure; a pointer argument never reaches here ('coerceWord'
-- refuses it: heap references ride the pointer lane).
boxScalar :: String -> (LlvmValue, LlvmType) -> M (LlvmValue, LlvmType)
boxScalar name (v, ty) = do
  w <- coerceWord (v, ty)
  tag <- boxTagFor name "cannot box scalar"
  allocObject (intConst i64 tag) [(w, i64)]

-- | Bind a string literal's bytes to a module global, creating it on
-- first use. Interior NUL bytes are refused (the @c".."@ constant
-- form cannot represent them).
internString :: String -> M (LlvmValue, LlvmType)
internString bytes = do
  found <- findString bytes
  case found of
    Just name -> useString name (length bytes `div` 2)
    Nothing -> do
      name <- fresh "mstg.str"
      decoded <- mapM hexByte (pairs bytes) :: M [Int]
      let raw = decoded
      if any (== 0) raw
        then lowerFail "MstgToLlvmBitcode: string literal with NUL byte"
        else do
          let len = length raw
              arrTy = TyArray (fromIntegral (len + 1)) (TyInt 8)
          addGlobal
            (LlvmGlobal name LInternal VDefault True arrTy
              (Just (ConstCString (BS.pack (map fromIntegral raw))))
              Nothing
              Nothing
              UANone
              [])
          addString bytes name
          useString name len
  where
    pairs [] = []
    pairs (a : b : rest) = [a, b] : pairs rest
    pairs [_] = []
    hexByte [a, b] = case readHex [a, b] of
      [(byte, "")] -> pure byte
      _ -> lowerFail "MstgToLlvmBitcode: bad string byte"
    hexByte _ = lowerFail "MstgToLlvmBitcode: odd-length string bytes"

-- | Pointer to the first byte of a string global.
useString :: String -> Int -> M (LlvmValue, LlvmType)
useString name len = do
  let arrTy = TyArray (fromIntegral (len + 1)) (TyInt 8)
  first <-
    emitV
      (IGetElementPtr True arrTy (ValGlobal name)
        [intConst i32 0, intConst i32 0]
      )
  pure (first, TyPtr)

-- ---------------------------------------------------------------------------
-- * Variables and applications
-- ---------------------------------------------------------------------------

-- Note [Prune Keeps Twin-Spelled Constructor Uses]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The frontend spells bare nullary-constructor uses (such as @[]@
-- passed to @itos@) with binding entity in the value namespace,
-- while the shared globals from 'declareNullaries' are keyed by
-- constructor identity. Every consumer that matches or resolves a
-- constructor identity -- mode matching, capture resolution
-- ('tryResolveFree'), nullary-global lookup -- must therefore
-- normalize with 'conTwin' first: a twin-spelled use is the same
-- constructor, and it must be kept (resolved against its shared
-- global) rather than pruned or refused as an unknown identifier.
-- Anything already carrying constructor (or tycon) entity maps to
-- itself.
--
-- | Constructor-entity twin of a binding-entity reference (see Note
-- [Prune Keeps Twin-Spelled Constructor Uses]).
conTwin :: AstIdent -> AstIdent
conTwin ident
  | identEntity ident == BindingEntity && identNamespace ident == "v" =
      ident {identEntity = ConstructorEntity, identNamespace = "d"}
  | otherwise = ident

-- | Resolve a variable: SSA value, string pointer, shared nullary
-- constructor global, materialized function closure (see Note
-- [First-Class Function Values]), or a loud refusal for unknown
-- identifiers.
lowerVar :: AstIdent -> M (LlvmValue, LlvmType)
lowerVar ident = do
  found <- lookupEnv ident
  case found of
    Just (EVVal val ty) -> pure (val, ty)
    Just (EVFun code _ freevals) -> materializeClosure code freevals
    Just (EVStr name len) -> useString name len
    Nothing
      | isVoidPrim ident -> pure (voidDummy, i64)
      | isRealWorldPrim ident -> pure (ValConstTy TyPtr ConstNull, TyPtr)
      | isExtFn ident "Data.ByteString.Lazy.Internal" "toStrict1" ->
          bsErrorThunk ident
      -- The empty 'ByteString' (see Note [ByteString Builders]):
      -- both the 'empty' CAF and the 'Monoid' 'mempty' worker name
      -- the same empty value.
      | isExtFn ident "Data.ByteString.Internal.Type" "empty" ->
          bsEmptyValue
      | isExtFn ident "Data.ByteString.Internal.Type" "$fMonoidByteString1" ->
          bsEmptyValue
      | otherwise -> case baseConst ident of
          Just val -> pure val
          Nothing -> do
            twin <- lookupEnv (conTwin ident)
            case twin of
              Just (EVVal val ty) -> pure (val, ty)
              _ ->
                lowerFail
                  ("MstgToLlvmBitcode: unknown identifier: " ++ show ident)

lowerArg :: AstArg -> M (LlvmValue, LlvmType)
lowerArg arg = case arg of
  AstVar ident -> lowerVar ident
  AstLitArg (StringLiteral bytes) -> internString bytes
  AstLitArg lit -> eitherFail (litConst lit)

-- | Value-position application: direct @fastcc@ call through a global
-- or a captured local function reference.
lowerApp
  :: TailKind -> Ctx -> AstIdent -> [AstArg] -> M (LlvmValue, LlvmType)
lowerApp tk ctx callee args = do
  builtin <- lowerBuiltinApp ctx callee args
  case builtin of
    Just lowered -> pure lowered
    Nothing -> lowerAppPlain tk ctx callee args

-- | Non-builtin application: direct @fastcc@ call through a global
-- or a captured local function reference (see Note [Tail-Call
-- Fastcc Continuation Jumps] for the 'TailKind' contract).
lowerAppPlain
  :: TailKind -> Ctx -> AstIdent -> [AstArg] -> M (LlvmValue, LlvmType)
lowerAppPlain tk ctx callee args = do
  found <- lookupEnv callee
  case found of
    Just (EVFun name sig freevals) -> do
      actuals <- mapM lowerArg args
      callWith tk ctx name sig (freevals ++ actuals)
    Just (EVVal fv ft)
      | ft == TyPtr -> applyClosure tk ctx callee fv args
    Just _ ->
      lowerFail
        ("MstgToLlvmBitcode: applied a non-function value: " ++ show callee)
    Nothing -> case lookup callee (ctxTops ctx) of
      Just (EVFun name sig freevals) -> do
        actuals <- mapM lowerArg args
        callWith tk ctx name sig (freevals ++ actuals)
      -- Cross-module direct call: the callee lives in another
      -- link-unit member. Its authoritative prototype comes from that
      -- member's interface ('docInterfaceProtos'); arity drift or a
      -- missing owner fails loudly in 'callWith'\/direct sealing,
      -- never as an invented placeholder declaration.
      _ -> case Map.lookup (mangleTop callee) (ctxSigMap ctx) of
        -- Cross-member callee with a full capability/overflow-aware
        -- signature (unioned by the driver from the owner's
        -- interface): capability forwarding and overflow packing
        -- apply exactly as for same-member calls.
        Just sig -> do
          actuals <- mapM lowerArg args
          callWith tk ctx (mangleTop callee) sig actuals
        Nothing -> case Map.lookup (mangleTop callee) (ctxExternal ctx) of
          Just proto
            | not (cfpVarArgs proto) -> do
                actuals <- mapM lowerArg args
                callWith tk ctx (mangleTop callee)
                  (Sig (cfpParams proto) (cfpRet proto) False []) actuals
            | otherwise ->
                lowerFail
                  ("MstgToLlvmBitcode: unknown callee (external calls unsupported): "
                     ++ show callee
                  )
          Nothing ->
            lowerFail
              ("MstgToLlvmBitcode: unknown callee (external calls unsupported): "
                 ++ show callee
              )

-- Note [First-Class Function Values]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A function reference ('EVFun') in value position -- an argument, a
-- returned value, a constructor field -- materializes as a heap
-- closure object ('materializeClosure'): @[funTag | code | caps...]@
-- reusing the thunk-object lane layout (payload 0 is the code
-- pointer, captures follow in order, each in its lane via
-- 'allocObject'). The tag ('funTag', @-3@) is disjoint from every
-- other object tag, and 'mstg.forceThunk' passes it through, so
-- forcing a function value is identity while forcing a thunk that
-- evaluates to one yields the function object through the usual
-- indirection link.
--
-- Applying an unknown closure object ('applyClosure', the
-- 'lowerAppPlain' non-function arm) forces it, checks the tag
-- (anything else traps: applying data is ill-typed), loads the code
-- pointer, and dispatches over every outlined function whose
-- explicit slots carry exactly the site actuals' types (registered
-- in 'stClosures' at outlining time, sorted by code label for
-- determinism; lowering is rep-directed, so the true callee always
-- survives this filter, and the registry pre-pass, see Note
-- [Closure Registry Pre-Pass], guarantees the true callee is
-- registered no matter which module outlines it). Each arm calls
-- a per-function trampoline
-- ('emitApplyTramp', emitted lazily via 'ensureHelper') that
-- unpacks that function's captures from the object and direct-calls
-- its code with the site actuals (capability forwarded, overflow
-- heap-packed by 'callWithHeap', see Note [Apply Trampoline Tail
-- Calls]), then joins the arms in a phi. The default
-- arm traps: a code pointer matching no known function cannot arise
-- from materialization.
--
-- Soundness limits (all fail closed, never miscompiled):
-- under-application (fewer site actuals than the callee's explicit
-- parameters) has no exact-shape candidate and refuses loudly, as do
-- unit-returning candidates ('isUnitRet': a value-position apply
-- consumes the result); surviving candidates whose result type
-- differs from the first refuse loudly as well. At any one apply site a well-typed
-- program supplies a single static type, so the flowing function
-- always survives every filter while an unrelated same-shape
-- function with a different result refuses instead of joining the
-- phi. 'MApp' with no actuals stays a value reference, never a
-- call.
-- See Note [First-Class Function Values] at 'materializeClosure',
-- 'applyClosure', 'emitApplyTramp' and 'registerClosure'.

-- | Materialize a function reference as a first-class heap closure
-- object (See Note [First-Class Function Values]).
materializeClosure :: String -> [(LlvmValue, LlvmType)] -> M (LlvmValue, LlvmType)
materializeClosure code freevals = do
  let codePtr = ValConstTy TyPtr (ConstGlobalAddr code)
  allocObject (intConst i64 funTag) ((codePtr, TyPtr) : freevals)

-- | Explicit parameter types of one registry candidate: the trailing
-- user slots after its capture prefix (see Note [First-Class
-- Function Values]).
explicitCS :: ClosureSite -> [LlvmType]
explicitCS cs =
  drop (length (csCapSlots cs)) (sigUserRegs (csSig cs) ++ sigOverflow (csSig cs))

-- | Results carrying no observable value: LLVM @void@ and the empty
-- struct (See Note [First-Class Function Values]).
isUnitRet :: LlvmType -> Bool
isUnitRet TyVoid = True
isUnitRet (TyStruct False []) = True
isUnitRet _ = False

-- Note [Expected-Type Higher-Order Apply]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A function applied through a heap value ('applyClosure') is
-- identified only by its explicit parameter shapes; when several
-- same-shaped functions disagree on the result, the unadorned site
-- refuses loudly rather than guess ('candidate result mismatch').
-- Some call sites pin the result type independently: a tail call must
-- produce the enclosing signature's return ('lowerDirectTail'
-- fallback), and a single-alternative one-field-unwrap case
-- scrutinizes the one-field heap object its alternative binds
-- ('expectedScrutineeObject', notably 'MkSolo#'-style state-pair
-- unwraps, which 'lowerCon' keeps allocated). There the backend
-- filters candidates to exactly the expected return
-- ('applyClosureExpected') and dispatches as usual. This is sound
-- for well-typed programs: the true callee's registered signature is
-- its actual signature, so it always survives the filter while
-- same-shaped impostors drop out, and the runtime dispatch still
-- selects by exact code pointer. An empty candidate set keeps
-- refusing loudly: the fragment is unsupported, never guessed.
-- See Note [Expected-Type Higher-Order Apply] at
-- 'applyClosureExpected', 'lowerDirectTail' and 'lowerScrutinee'.

-- Note [ShowS Object Application]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A deferred 'ShowS' object (the 'showsTag' heap object
-- 'sshowDoubleBuiltin' builds for a partially-applied specialized
-- @sshowSignedFloat@) is a heap value applied to its tail exactly
-- like a function closure: @show x@ in string-append position
-- becomes @main5 = sshow ... x@ followed by @main4 = main5 rest@,
-- and the use site only sees an untyped 'TyPtr'. The registry
-- dispatch ('First-Class Function Values') cannot route it: no
-- outlined function carries the 'ShowS' shape, so an empty registry
-- would refuse a valid program and a non-empty one would trap on
-- it. 'applyClosureVals' therefore routes a one-heap-actual site
-- returning a heap value on the object tag at runtime: the 'ShowS'
-- arm runs 'showSApply' (the exact sign\/precedence rendering the
-- direct call uses), the function arm runs the unchanged registry
-- dispatch, and an empty registry traps the function arm (no
-- candidate exists, so any non-'ShowS' object is a genuine
-- misapplication -- still fail-closed, now at runtime). In tail
-- mode both arms return directly; 'TailNone' arms join in a phi.
-- Every arm terminates explicitly: the trapping arm carries its
-- continuation on an unreachable-but-well-formed block and the
-- dead tail continuation closes with 'unreachable' (see
-- 'checkBlocks': no dangling block survives either mode).
-- The routing only triggers for single-'TyPtr'-actual sites with an
-- unpinned or 'TyPtr'-pinned result; every other site keeps the
-- static dispatch bit-identically, and candidates returning a
-- different type fall back to it (a well-typed site has one static
-- type, so the true callee always agrees). See Note [ShowS Object
-- Application] at 'applyClosureVals'.

-- | Apply an unknown closure object to explicit actuals (see Note
-- [First-Class Function Values]).
applyClosure
  :: TailKind
  -> Ctx
  -> AstIdent
  -> LlvmValue
  -> [AstArg]
  -> M (LlvmValue, LlvmType)
applyClosure tk ctx callee fv args =
  applyClosureOn tk ctx callee fv args Nothing

-- | Apply an unknown closure object with an independently pinned
-- result type (See Note [Expected-Type Higher-Order Apply]): keep
-- only the candidates returning exactly the expected type, then
-- dispatch as usual. Refuses loudly on an empty set.
applyClosureExpected
  :: TailKind
  -> Ctx
  -> AstIdent
  -> LlvmValue
  -> [AstArg]
  -> LlvmType
  -> M (LlvmValue, LlvmType)
applyClosureExpected tk ctx callee fv args want =
  applyClosureOn tk ctx callee fv args (Just want)

applyClosureOn
  :: TailKind
  -> Ctx
  -> AstIdent
  -> LlvmValue
  -> [AstArg]
  -> Maybe LlvmType
  -> M (LlvmValue, LlvmType)
applyClosureOn tk ctx callee fv args mWant
  | null args = pure (fv, TyPtr)
  | otherwise = do
      actuals <- mapM lowerArg args
      applyClosureVals tk ctx callee fv actuals mWant

-- | Apply an unknown closure object to already-lowered actuals (See Note [First-Class Function Values]): the shared filtering and
-- dispatch core behind 'applyClosureOn', reused by builtins that
-- materialize their own actuals (notably the 'ForeignPtr'
-- finalizer runner, whose state actual is repackaged, not spelled
-- in source). A one-heap-actual site may apply a deferred 'ShowS'
-- object (See Note [ShowS Object Application]). The empty-actuals
-- rule lives in 'applyClosureOn': direct callers always apply to at
-- least one actual.
applyClosureVals
  :: TailKind
  -> Ctx
  -> AstIdent
  -> LlvmValue
  -> [(LlvmValue, LlvmType)]
  -> Maybe LlvmType
  -> M (LlvmValue, LlvmType)
applyClosureVals tk ctx callee fv actuals mWant = do
      sites <- getClosures
      -- The true callee's explicit slots carry exactly the actuals'
      -- representations (lowering is rep-directed), so strict type
      -- equality never excludes it while unrelated same-shape
      -- functions drop out. Functions returning no observable value
      -- ('isUnitRet') drop out too: a value-position apply consumes
      -- the result, which they cannot supply. Any remaining
      -- result-type ambiguity refuses loudly below, unless the call
      -- site pins the result independently ('mWant'), which drops
      -- every impostor while the true callee always survives.
      let actualTys = map snd actuals
          wantOk cs = case mWant of
            Nothing -> True
            Just want -> sigRet (csSig cs) == want
          matching =
            sortBy (\a b -> compare (csCode a) (csCode b))
              [ cs
              | cs <- sites
              , explicitCS cs == actualTys
              , not (isUnitRet (sigRet (csSig cs)))
              , wantOk cs
              ]
      -- A one-heap-actual site returning a heap value may apply a
      -- deferred 'ShowS' object (see Note [ShowS Object
      -- Application]): route on the object tag at runtime, never by
      -- registry shape. Any other site keeps the static registry
      -- dispatch below.
      case (actuals, mWant) of
        ([(restVal, TyPtr)], Nothing)
          | tk == TailNone -> showsDispatch restVal TyPtr matching mWant actualTys
        ([(restVal, TyPtr)], Just TyPtr) ->
          showsDispatch restVal TyPtr matching mWant actualTys
        _ -> registryDispatch matching mWant actualTys
  where
    coerceActual ((v, t), want) = coerceTo (v, t) want
    registryDispatch matchingArg mWantArg actualTysArg = case matchingArg of
      [] -> case mWantArg of
        Just want ->
          lowerFail
            ("MstgToLlvmBitcode: no function with explicit parameters "
               ++ show actualTysArg
               ++ " returns "
               ++ show want
               ++ " (cannot apply): "
               ++ show callee
            )
        Nothing ->
          lowerFail
            ("MstgToLlvmBitcode: no function with explicit parameters "
               ++ show actualTysArg
               ++ " (cannot apply): "
               ++ show callee
            )
      (first : _) -> do
        let wantTys = explicitCS first
            retTy = sigRet (csSig first)
        if all (\cs -> sigRet (csSig cs) == retTy) matchingArg
          then do
            coerced <- mapM coerceActual (zip actuals wantTys)
            dispatchApply tk ctx callee fv coerced matchingArg retTy
          else
            lowerFail
              ("MstgToLlvmBitcode: cannot apply: candidate result mismatch at: "
                 ++ show callee
                 ++ " among "
                 ++ show
                   [ csCode cs
                       ++ " : "
                       ++ show (explicitCS cs)
                       ++ " -> "
                       ++ show (sigRet (csSig cs))
                   | cs <- matchingArg
                   ]
              )
    -- Route one deferred-'ShowS' application (see Note [ShowS Object
    -- Application]): the tag check selects 'showSApply' for 'ShowS'
    -- objects and the registry dispatch for functions. An empty
    -- registry traps the function arm (no candidate exists, so any
    -- non-'ShowS' object is a genuine misapplication). In tail mode
    -- both arms return directly; the 'TailNone' arms join in a phi.
    showsDispatch restVal retTy matchingArg mWantArg actualTysArg =
      if all (\cs -> sigRet (csSig cs) == retTy) matchingArg
        then do
          obj <- forceObj fv
          tag <- loadTag obj
          isShows <- emitV (ICmp ICmpEq i64 tag (intConst i64 showsTag))
          tShows <- fresh "apply.shows"
          tFun <- fresh "apply.fun"
          _ <- emit (ICondBr isShows tShows tFun)
          beginBlock tShows
          (sval, _) <- showSApply obj restVal
          sout <- coerceTo (sval, TyPtr) retTy
          case tk of
            TailNone -> do
              tJoin <- fresh "apply.showsjoin"
              sExit <- currentBlock
              _ <- emit (IBr tJoin)
              beginBlock tFun
              -- The function arm always terminates (a trap when the
              -- registry is empty, a joined dispatch otherwise), but
              -- the shape differs: a bare trap leaves no exit block
              -- behind, so each case closes its own.
              (fval, fExit) <- case matchingArg of
                [] -> do
                  -- No candidate exists, so any non-'ShowS' object
                  -- is a genuine misapplication: trap, and carry
                  -- the phi arm on an unreachable-but-well-formed
                  -- exit block.
                  trapHere
                  dead <- fresh "apply.fundead"
                  beginBlock dead
                  _ <- emit (IBr tJoin)
                  exit <- currentBlock
                  pure (ValConstTy retTy ConstUndef, exit)
                _ -> do
                  (v, _) <- funDispatch
                  exit <- currentBlock
                  _ <- emit (IBr tJoin)
                  pure (v, exit)
              beginBlock tJoin
              phi <- emitV (IPhi retTy [(sout, sExit), (fval, fExit)])
              pure (phi, retTy)
            _ -> do
              _ <- emit (IRet (Just (retTy, sout)))
              beginBlock tFun
              _ <- funDispatch
              -- Unreachable continuation: the 'tFun' region always
              -- terminates (a trap when the registry is empty, a
              -- tail dispatch otherwise), so close the dead block
              -- explicitly instead of leaving it dangling (see
              -- 'checkBlocks': every block ends with a terminator).
              tDead <- fresh "apply.showsdead"
              beginBlock tDead
              _ <- emit IUnreachable
              pure (ValConstTy retTy ConstUndef, retTy)
        else registryDispatch matchingArg mWantArg actualTysArg
      where
        funDispatch = case matchingArg of
          [] -> do
            trapHere
            pure (ValConstTy retTy ConstUndef, retTy)
          (first : _) -> do
            let wantTys = explicitCS first
            coerced <- mapM coerceActual (zip actuals wantTys)
            dispatchApply tk ctx callee fv coerced matchingArg retTy

-- | Emit the code-pointer dispatch over the candidate functions and
-- join the trampoline results in a phi (see Note [First-Class
-- Function Values]). In tail mode (anything but 'TailNone', See Note [Tail-Call Fastcc Continuation Jumps]) every arm returns its
-- trampoline call directly with no join block, so a mutual tail
-- cycle through closures holds O(1) native stack.
dispatchApply
  :: TailKind
  -> Ctx
  -> AstIdent
  -> LlvmValue
  -> [LlvmValue]
  -> [ClosureSite]
  -> LlvmType
  -> M (LlvmValue, LlvmType)
dispatchApply tk ctx _callee fv coerced matching retTy = do
  obj <- forceObj fv
  tag <- loadTag obj
  isFun <- emitV (ICmp ICmpEq i64 tag (intConst i64 funTag))
  tFunBad <- fresh "apply.notfun"
  tDispatch <- fresh "apply.dispatch"
  _ <- emit (ICondBr isFun tDispatch tFunBad)
  beginBlock tFunBad
  trapHere
  beginBlock tDispatch
  code <- loadPtr obj 0
  case tk of
    TailNone -> do
      tJoin <- fresh "apply.join"
      vals <- goJoin code obj coerced matching tJoin
      beginBlock tJoin
      phi <- emitV (IPhi retTy vals)
      pure (phi, retTy)
    _ -> do
      goTail code obj coerced matching retTy
      -- Every dynamic path above returns through exactly one arm or
      -- traps; the current block is terminated by that trap, so the
      -- value below is dead (it only satisfies the pure result).
      pure (ValConstTy retTy ConstUndef, retTy)
  where
    goJoin _ _ _ [] _join = do
      tTrap <- fresh "apply.unknown"
      _ <- emit (IBr tTrap)
      beginBlock tTrap
      trapHere
      pure []
    goJoin codeP objP coercedP (cs : rest) join = do
      tArm <- fresh "apply.arm"
      tNext <- fresh "apply.next"
      isThis <-
        emitV
          (ICmp ICmpEq TyPtr codeP
            (ValConstTy TyPtr (ConstGlobalAddr (csCode cs)))
          )
      _ <- emit (ICondBr isThis tArm tNext)
      beginBlock tArm
      ensureHelper (csCode cs ++ ".apply") (emitApplyTramp ctx cs)
      v <- emitApplyCall TailNone cs objP coercedP
      src <- currentBlock
      _ <- emit (IBr join)
      beginBlock tNext
      restVals <- goJoin codeP objP coercedP rest join
      pure ((v, src) : restVals)
    -- Tail mode: each arm calls its trampoline and returns the
    -- coerced result directly; the final fallthrough traps (an
    -- unknown code pointer cannot arise from materialization, so
    -- every dynamic path returns through exactly one arm).
    goTail _ _ _ [] _tailRet = do
      tTrap <- fresh "apply.tailunknown"
      _ <- emit (IBr tTrap)
      beginBlock tTrap
      trapHere
    goTail codeP objP coercedP (cs : rest) tailRet = do
      tArm <- fresh "apply.tailarm"
      tNext <- fresh "apply.tailnext"
      isThis <-
        emitV
          (ICmp ICmpEq TyPtr codeP
            (ValConstTy TyPtr (ConstGlobalAddr (csCode cs)))
          )
      _ <- emit (ICondBr isThis tArm tNext)
      beginBlock tArm
      ensureHelper (csCode cs ++ ".apply") (emitApplyTramp ctx cs)
      v <- emitApplyCall TailCall cs objP coercedP
      out <- coerceTo (v, sigRet (csSig cs)) tailRet
      _ <- emit (IRet (Just (tailRet, out)))
      beginBlock tNext
      goTail codeP objP coercedP rest tailRet

-- | Call one candidate's apply trampoline with the forced object and
-- the coerced site actuals (See Note [First-Class Function Values]).
-- The 'TailKind' marks the trampoline call (see Note [Tail-Call
-- Fastcc Continuation Jumps]).
emitApplyCall :: TailKind -> ClosureSite -> LlvmValue -> [LlvmValue] -> M LlvmValue
emitApplyCall tk cs obj coerced = do
  let sig = csSig cs
      retTy = sigRet sig
  if isUnitRet retTy
    then
      lowerFail
        ("MstgToLlvmBitcode: cannot apply unit-returning function: "
           ++ csCode cs
        )
    else do
      capVs <- if sigCap sig then (: []) <$> capActual else pure []
      let tramp = csCode cs ++ ".apply"
          wantTys = explicitCS cs
          funTy =
            TyFun retTy
              ((if sigCap sig then [TyPtr] else []) ++ [TyPtr] ++ wantTys)
              False
      emitV
        (ICall tk CCFast funTy (ValGlobal tramp)
          (capVs ++ [obj] ++ coerced) []
        )

-- | Emit one candidate's apply trampoline: unpack its captures from
-- the object and direct-call its code (see Note [First-Class
-- Function Values]). The inner call is always in tail position (its
-- result is returned directly), so it carries 'TailCall', and any
-- packed overflow travels in a heap cell rather than the 'callWith'
-- caller-stack alloca, so the jump stays frameless (see Note [Apply
-- Trampoline Tail Calls] and Note [Tail-Call Fastcc Continuation
-- Jumps]).
emitApplyTramp :: Ctx -> ClosureSite -> M ()
emitApplyTramp ctx cs = do
  let code = csCode cs
      sig = csSig cs
      name = code ++ ".apply"
      capOff = if sigCap sig then 1 else 0
      wantTys = explicitCS cs
      retTy = sigRet sig
  if isUnitRet retTy
    then
      lowerFail
        ("MstgToLlvmBitcode: cannot apply unit-returning function: "
           ++ code
        )
    else do
      ((), blocks, _) <- withFuncBody (name ++ ".entry") (ctxTops ctx) $ do
        let obj = ValArg capOff
            explicitVals =
              [ValArg (capOff + 1 + j) | j <- [0 :: Int .. length wantTys - 1]]
        setCap (if sigCap sig then Just (ValArg 0) else Nothing)
        caps <-
          mapM
            (\(i, t) -> do
              v <- loadTypedPayload obj (1 + i) t
              pure (v, t)
            )
            (zip [0 :: Int ..] (csCapSlots cs))
        (v, _) <- callWithHeap TailCall ctx code sig (caps ++ zip explicitVals wantTys)
        _ <- emit (IRet (Just (retTy, v)))
        pure ()
      checkBlocks blocks
      addFunc
        (mkFunc name LInternal CCTail retTy
          [(t, []) | t <- (if sigCap sig then [TyPtr] else []) ++ [TyPtr] ++ wantTys]
          [] [] blocks)

-- Note [Unboxed Tuple Returns]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- GHC worker/wrapper splits return unboxed tuples (e.g. the harness
-- argv splitter's worker returning @(# [Char], Maybe String #)@) as
-- multi-lane values: the closure declares one rep per lane
-- (@closureTypeReps = [lifted, lifted]@) and the signature carries the
-- anonymous struct ('tupleOf'), consumed lane by lane through
-- 'MMultiAlt' ('extractComponent'). 'toJstgDoc' spells the tail as an
-- 'AstCon' of the 'UnboxedLayout' constructor, so 'lowerCon' must
-- build that struct ('buildStruct') instead of heap-allocating: a heap
-- object ('TyPtr') can never coerce to the declared struct and the
-- lanes would be unobservable. A multi-lane unboxed
-- constructor applied to fewer arguments than its declared arity is
-- the state-erased spelling (@(# s, x #)@ with the token dropped
-- upstream, e.g. @keepAlive#@ continuations): the single payload IS
-- the value, the signature already erased the token, and
-- heap-allocating would hand every consumer a pair object whose word
-- lane reads 0, so 'lowerCon' returns it directly. The optimizer
-- additionally spells a fully state-erased @(# s, x #)@ as the
-- single-field @MkSolo# [x]@ ('MUnboxedReturn'): a single lifted
-- payload is likewise the value itself and is returned directly
-- (observed live: @keepAlive#@ continuations returning 0 through a
-- heap-allocated wrapper). Only non-lifted single payloads (notably
-- the @i64@ state token) keep the historical heap object: existing
-- state consumers scrutinize that object and the declared single-lane
-- signature already matches it. Matching is by document layout
-- ('conLayoutOf') plus declared arity and payload reps; the
-- 'MkSolo#' value shape additionally keys on the constructor name,
-- so any future multi-field unboxed constructor lowers the struct
-- way below unchanged.
-- See Note [Unboxed Tuple Returns] at 'lowerCon' and 'conLayoutOf'.

-- | Constructor value: unboxed multi-value constructors build the
-- anonymous struct (See Note [Unboxed Tuple Returns]); a state-erased
-- multi-lane constructor applied to its single value returns that
-- value directly, as does a state-erased 'MkSolo#' value shape with a
-- single lifted payload; every other constructor keeps the explicit
-- tag/payload heap allocation.
-- See Note [Unboxed Tuple Returns].
lowerCon :: Ctx -> AstIdent -> [AstArg] -> M (LlvmValue, LlvmType)
lowerCon ctx con args = do
  (tag, arity) <- findCon ctx con
  payloads <- mapM (lowerConArg ctx) args
  case conLayoutOf ctx con of
    -- Unboxed sum (@(# a | b #)@, See Note [W277 Unboxed Sums and
    -- ByteArray Bulk Policy] in 'MstgToLlvm'): the tag selects the
    -- alternative, so the value is the tagged heap object for every
    -- payload count. A bare payload struct would drop the tag and
    -- misdispatch multi-field alternatives; validate arity first.
    Just (UnboxedLayout kind) | kind == "sum" -> do
      _ <- eitherFail
        (validateUnboxedSumLayout kind tag arity (length payloads))
      -- Tag-range gate (See Note [W277 Unboxed Sums and ByteArray
      -- Bulk Policy] in 'MstgToLlvm'): a tag at or past the tycon's
      -- alternative count allocates an object no switch arm selects.
      _ <- case sumAltCountOf ctx con of
             Just altCount -> eitherFail (validateUnboxedSumTag tag altCount)
             Nothing -> pure ()
      allocObject (intConst i64 tag) payloads
    Just (UnboxedLayout _) | length payloads /= 1 ->
      buildStruct (map snd payloads) payloads
    Just (UnboxedLayout _)
      | fromInteger arity > length args
      , [pair] <- payloads ->
          -- State-erased multi-lane constructor: @(# s, x #)@ arrives
          -- with the token dropped upstream, so the single payload IS
          -- the value and the signature already erased the token.
          -- Heap-allocating would hand every consumer a pair object
          -- whose word lane reads 0 (observed live: @withForeignPtr@
          -- bodies returning 0 through @keepAlive#@). Return it
          -- directly; see also the 'MkSolo#' value shape below.
          pure pair
      | identName con == "MkSolo#"
      , [(val, TyPtr)] <- payloads ->
          -- State-erased single value (see Note [Unboxed Tuple
          -- Returns]): the optimizer spells @(# s, x #)@ with the token
          -- erased as @MkSolo# [x]@ ('MUnboxedReturn'), so the single
          -- lifted payload IS the value. Heap-allocating would hand
          -- every consumer a wrapper object whose word lane reads 0
          -- (observed live: @keepAlive#@ continuations returning 0).
          -- Return it directly. Non-lifted payloads (notably the
          -- @i64@ state token) keep the historical heap object below:
          -- existing state consumers scrutinize that object.
          pure (val, TyPtr)
    _ -> allocObject (intConst i64 tag) payloads

-- | Constructor layout from the document table, if declared.
-- See Note [Unboxed Tuple Returns].
-- | Alternative count of an unboxed-sum constructor's tycon, from
-- the table-ordered parent index ('ctxTyconConMap'): a constructor
-- whose parent is undeclared yields 'Nothing' and the tag-range gate
-- in 'lowerCon' stays open (the layout gate above still ran).
sumAltCountOf :: Ctx -> AstIdent -> Maybe Integer
sumAltCountOf ctx con =
  case [parent | AstConstructor c parent _ _ _ <- ctxCons ctx, c == con] of
    (parent : _) ->
      (\(consTagArity) -> fromIntegral (length consTagArity))
        <$> Map.lookup (show parent) (ctxTyconConMap ctx)
    [] -> Nothing

conLayoutOf :: Ctx -> AstIdent -> Maybe ConstructorLayout
conLayoutOf ctx con =
  -- Layout index instead of a per-use table scan (see Note [B3 LLVM
  -- Emit Perf]): first declaration wins, as before.
  Map.lookup (show con) (ctxConLayoutMap ctx)

-- | Constructor arguments are usually first-order values. A
-- 'ShowS'-shaped function argument (one lifted parameter, lifted
-- result, no captured environment) becomes a deferred 'ShowS' heap
-- object for the tuple-fragment interpreter; any other function
-- materializes as a first-class closure object (see Note [First-Class
-- Function Values]).
lowerConArg :: Ctx -> AstArg -> M (LlvmValue, LlvmType)
lowerConArg _ (AstVar v) = do
  found <- lookupEnv v
  case found of
    Just (EVFun code sig freevals)
      | sigCallParams sig == [TyPtr]
        && sigRet sig == TyPtr
        && null freevals
        && null (sigOverflow sig) -> do
          let codePtr = ValConstTy TyPtr (ConstGlobalAddr code)
          (obj, _) <- allocObject (intConst i64 showsTag)
            [ (intConst i64 showsKindFun, i64)
            , (codePtr, TyPtr)
            ]
          pure (obj, TyPtr)
      | otherwise -> materializeClosure code freevals
    _ -> lowerArg (AstVar v)
lowerConArg _ arg = lowerArg arg

-- ---------------------------------------------------------------------------
-- * Primops
-- ---------------------------------------------------------------------------

-- | Build an anonymous struct from component values.
buildStruct :: [LlvmType] -> [(LlvmValue, LlvmType)] -> M (LlvmValue, LlvmType)
buildStruct tys vals = do
  let structTy = TyStruct False tys
      base = ValConstTy structTy ConstUndef
  if length tys /= length vals
    then lowerFail "MstgToLlvmBitcode: struct arity mismatch"
    else do
      coerced <- mapM (uncurry coerceTo') (zip vals tys)
      result <-
        foldM insert base (zip [0 :: Int ..] coerced)
      pure (result, structTy)
  where
    coerceTo' (v, t) want = coerceTo (v, t) want
    insert acc (idx, val) =
      emitV (IInsertValue acc val [idx])

foldM :: (a -> b -> M a) -> a -> [b] -> M a
foldM _ acc [] = pure acc
foldM f acc (x : xs) = do
  acc' <- f acc x
  foldM f acc' xs

-- | Two integer operands unified to their wider width.
ints2 :: Bool -> (LlvmValue, LlvmType) -> (LlvmValue, LlvmType)
  -> M (LlvmValue, LlvmValue, LlvmType)
ints2 signed (v1, t1) (v2, t2) = case (t1, t2) of
  (TyInt w1, TyInt w2) -> do
    let w = max w1 w2
        ext = if signed || w1 == 1 || w2 == 1 then widenS else widenZ
    a <- ext (v1, t1) w
    b <- ext (v2, t2) w
    pure (a, b, TyInt w)
  _ ->
    lowerFail
      ("MstgToLlvmBitcode: integer primop on non-integers: "
         ++ show t1 ++ ", " ++ show t2
      )
  where
    widenS (v, TyInt w) target
      | w < target = emitV (ICast CSExt v (TyInt target))
      | w > target = emitV (ICast CTrunc v (TyInt target))
      | otherwise = pure v
    widenS _ _ = lowerFail "MstgToLlvmBitcode: bad integer widen"
    widenZ (v, TyInt w) target
      | w < target = emitV (ICast CZExt v (TyInt target))
      | w > target = emitV (ICast CTrunc v (TyInt target))
      | otherwise = pure v
    widenZ _ _ = lowerFail "MstgToLlvmBitcode: bad integer widen"

-- | Single result type of a primop application.
oneRet :: [LlvmType] -> String -> M LlvmType
oneRet [t] _ = pure t
oneRet ts name =
  lowerFail
    ("MstgToLlvmBitcode: primop " ++ name ++ " needs one result rep, got "
       ++ show ts
    )

-- | Total strict upper bound over constructor arities: the empty
-- table needs no payload slots, so its bound is 0. Explicit
-- recursion (not 'Prelude.maximum', which is partial on '[]') keeps
-- this total under @-Wincomplete-uni-patterns@; strictness keeps it
-- allocation-flat like 'Data.List.foldl''.
maxArityOf :: [Integer] -> Integer
maxArityOf = go 0
  where
    go !acc [] = acc
    go !acc (n : ns) = go (if n > acc then n else acc) ns

-- | Allocate the 1-based 'tag'-th constructor of tycon 'tc' with
-- zeroed payload slots (See Note [tagToEnum 1-based data tags]).
allocTagCon :: Ctx -> AstIdent -> LlvmValue -> M (LlvmValue, LlvmType)
allocTagCon ctx tc tag = do
  -- Tycon-parent index instead of a per-use table scan (see Note
  -- [B3 LLVM Emit Perf]): table order is preserved in the arity
  -- list, so the maximum is unchanged.
  let arities =
        fromMaybe [] (Map.lookup (show tc) (ctxTyconConMap ctx))
  if null arities
    then lowerFail "MstgToLlvmBitcode: empty constructor table for enum tycon"
    else do
      let maxArity =
            maxArityOf [fromInteger n | (_, n) <- arities]
          zeros = replicate (fromInteger maxArity) (intConst i64 0, i64)
      allocObject tag zeros

-- Note [Byte-Array Bulk Operations]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Pinned buffers are 'calloc'-zeroed byte arrays shared by two lanes:
-- the word lane ('bufSlot': @i64@ GEP, word offsets) and the byte lane
-- ('bufByteSlot': @i8@ GEP, byte offsets). The shared byte lane
-- ('indexByteLane' and friends: 'Word8#', 'Int8#', 'Char#') is the
-- byte-lane counterpart of the word-lane accessors: values ride the
-- word lane narrowed to 8 bits on store ('coerceTo' truncates) and
-- zero-extended back out on load, so no heap traffic ever launders
-- through a pointer/integer cast. Bulk traffic lowers to the libc family pinned
-- in 'rtsInterface': 'copyByteArray#' and 'copyMutableByteArray#'
-- share one overlap-safe 'copyBytes' core over @memmove@ (a sound
-- implementation for both the immutable-source and the mutable-source
-- primop, since @memmove@ admits overlap while plain copy loops in
-- source order would not), 'compareByteArrays#' is @memcmp@ over the
-- two byte ranges (both compare unsigned bytes, so signs agree and
-- sign extension out of @i32@ preserves them), and 'setByteArray#' is
-- @memset@. Offsets and lengths are always byte counts; freezing stays
-- identity (same pointer, no copy). Word-sized signed and address
-- lanes share the word slot: 'indexIntArray#'/'readIntArray#'/
-- 'writeIntArray#' ride the word lane exactly like their 'Word#'
-- siblings (signedness lives in the operations, never in the lane),
-- while 'indexAddrArray#'/'readAddrArray#'/'writeAddrArray#' load
-- and store opaque 'TyPtr' through the same slot, so pointers never
-- launder through integers. Sizes and the remaining typed lanes are
-- covered (See Note [Byte-Array Sizes and Typed Element Lanes]);
-- every other byte-array primop still fails loudly at 'lowerPrimop'.
-- See Note [Byte-Array Bulk Operations] at 'bufByteSlot',
-- 'indexByteLane', 'readByteLane', 'writeByteLane', 'indexWordLane',
-- 'readWordLane', 'writeWordLane', 'indexAddrArray', 'copyBytes',
-- 'compareByteArrays', 'setByteArray', 'memcmpDecl', 'memmoveDecl'
-- and 'memsetDecl'.
--
-- Note [Address Byte Lane]
-- ~~~~~~~~~~~~~~~~~~~~~~~
-- 'Foreign.Ptr'/'Foreign.Storable' traffic over 'Ptr Word8' ('peek',
-- 'poke', 'plusPtr'-adjusted addresses, 'mallocBytes' buffers, and the
-- 'memmove'-based 'copyBytes') reaches the backend as the raw-address
-- byte primops 'indexWord8OffAddr#', 'readWord8OffAddr#' and
-- 'writeWord8OffAddr#'. They lower through the same unsigned byte
-- lane as the pinned-buffer accessors ('zextByte' zero-extends on
-- load, 'coerceTo' truncates to 8 bits on store), except the slot is
-- a true byte offset from the address ('addrByteSlot'): an 'Addr#'
-- points at real memory, so unlike 'bufByteSlot' there is no word-0
-- count header to skip. Offsets are always byte counts; a negative or
-- out-of-range offset is a caller bug the host would fault on
-- natively, and the target GEP faults the same way. Every other
-- 'OffAddr#' spelling still fails loudly at 'lowerPrimop'.
-- See Note [Address Byte Lane] at 'addrByteSlot',
-- 'indexWord8OffAddr', 'readWord8OffAddr' and 'writeWord8OffAddr'.
--
-- Note [Canonical Float Symbolic Primops]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Pinned GHC 9.14 STG spells 'Double#' arithmetic with symbolic
-- @##@ primops ('+##', '-##', '*##', '/##', '==##', '/=##', '<##',
-- '<=##', '>##', '>=##', 'negateDouble#', 'int2Double#',
-- 'word2Double#', 'double2Int#', 'double2Float#') and 'Float#'
-- arithmetic with wordish primops ('plusFloat#', 'timesFloat#', ...,
-- 'eqFloat#', ..., 'int2Float#', 'word2Float#', 'float2Int#',
-- 'float2Double#'). The 'plusDouble#'/'intToDouble#' wordish family
-- and the 'floatToWord#'/'double2Word#' conversions do not exist in
-- GHC 9.14 ('GHC.Exts' rejects them); they lower here for legacy
-- MSTG documents only and real STG never emits them. Arithmetic maps
-- to ordered IEEE-754 LLVM float instructions ('BFAdd'/'BFSub'/
-- 'BFMul'/'BFDiv', 'IFNeg'), comparisons to 'FCmp' predicates
-- (ordered, hence false on NaN, for @==@ \/ @<@ \/ @<=@ \/ @>@ \/
-- @>=@; unordered for @\/=@, see Note [Float Inequality Is
-- Unordered]), and conversions to the
-- matching 'SIToFP'/'UIToFP'/'FPToSI'/'FPExt'/'FPTrunc' casts.
-- Transcendentals lower exactly, never approximately (see
-- 'floatIntrinsic', 'floatPowIntrinsic' and 'libmCall' at
-- 'lowerPrimop'): unary 'Double#'/'Float#' functions with a matching
-- LLVM intrinsic ('sqrt', 'sin', 'cos', 'exp', 'log', 'fabs', and
-- power as 'llvm.pow') emit that intrinsic, declared once per module
-- via 'noteBitIntrin'/'bitIntrinDecl'. The remaining twelve ('tan',
-- 'asin', 'acos', 'atan', 'sinh', 'cosh', 'tanh', 'asinh', 'acosh',
-- 'atanh', 'expm1', 'log1p') have no LLVM intrinsic; they call the
-- like-named C
-- library function ('tanf', ... for 'Float#') recorded via
-- 'noteForeignDecl' -- exactly GHC's own strategy, which lowers
-- these primops to libm calls. At @-O2@ without fast-math the
-- intrinsics expand to the same libm calls GHC emits, so results
-- match the pinned native oracle bit-for-bit; the link passes @-lm@
-- for platforms whose C driver does not bundle libm. Any other
-- spelling still refuses loudly at 'lowerPrimop'.
-- See Note [Canonical Float Symbolic Primops] at 'lowerPrimop',
-- 'floatIntrinsic', 'floatPowIntrinsic' and 'libmCall'.
--
-- Note [Canonical Bit-Manipulation Lowering]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The tier-2 canonical suite counts bits, finds leading/trailing
-- zeros, and byte-swaps across every machine width
-- ('word-bitops' exercises the 'popCntW#', 'clzW#', 'ctzW#' and
-- 'byteSwapW#' primops directly plus the 'Data.Word.byteSwap16/32/64'
-- wrappers that survive @-O2@ as out-of-line calls). These lower to
-- the exact LLVM intrinsics, never to hand-rolled loops:
--
-- * 'popCnt#'/'popCnt8/16/32/64#' -> @llvm.ctpop.iN@ (narrow widths
--   count the low @N@ bits of the machine word, exactly like GHC;
--   the count itself is a full machine word);
-- * 'clz#'/'clzW#' -> @llvm.ctlz.iN@ and 'ctz#'/'ctzW#' ->
--   @llvm.cttz.iN@, both with @is_zero_undef = false@, so zero maps
--   to the full width exactly like GHC (GHC's 'clz# 0##' is 64);
-- * 'byteSwap16/32/64#' -> @llvm.bswap.iN@ (see the pre-existing
--   'byteSwap' helper and the ADR 0033 endian audit); the
--   width-implied 'byteSwap#' alias rides the 64-bit lane;
-- * 'bitReverse#'/'bitReverse8/16/32/64#' -> @llvm.bitreverse.iN@
--   (see the 'bitReverse' helper): narrow widths reverse the low
--   bits of the machine word, exactly like GHC;
-- * the boxed wrappers 'GHC.Internal.Word.byteSwap16/32/64'
--   ('Data.Word.byteSwap16/32/64') unbox one 'W16#\/W32#\/W64#'
--   level, run the same intrinsic, and rebox (see
--   'byteSwapWordBuiltin'). Anything else from that module still
--   refuses loudly at the 'unknown callee' gate.
--
-- Every intrinsic used is recorded ('noteBitIntrin') and declared
-- exactly once per module ('bitIntrinDecl'); an unrecognized
-- intrinsic name is a loud internal error, never a guessed
-- prototype. See Note [Canonical Carry Lowering] for the
-- overflow-pair intrinsics.
--
-- Note [Canonical Carry Lowering]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The tier-2 canonical suite checks multi-word carry chains
-- ('carry-overflow' runs 'plusWord2#', 'addIntC#' and 'subIntC#'
-- against an 'Integer' reference). These lower to the exact LLVM
-- overflow intrinsics, never to flag guessing:
--
-- * 'plusWord2#' -> @llvm.uadd.with.overflow.i64@: the pair carries
--   @(sum, i1-flag)@; the sum is the low word and the zero-extended
--   flag (0 or 1) is the exact high word;
-- * 'addWordC#' -> @llvm.uadd.with.overflow.i64@ and 'subWordC#' ->
--   @llvm.usub.with.overflow.i64@: UNSIGNED carry/borrow semantics --
--   the carry is 1 if and only if the truncated sum wrapped below
--   its addend, the borrow 1 if and only if the minuend is below the
--   subtrahend (unsigned). A signed-overflow test gives different
--   answers (e.g. @(maxBound, 1)@ carries without signed overflow;
--   @(2^63 - 1, 1)@ overflows signed without carry) and must not be
--   substituted;
-- * 'timesWord2#': zero-extend both lanes to @i128@, one multiply,
--   @(high, low)@ split by shift/truncate ('wideMul'). The extension
--   is unsigned by construction: a sign-extending widen would
--   corrupt the high word for high-bit lanes;
-- * 'addIntC#' -> @llvm.sadd.with.overflow.i64@ and 'subIntC#' ->
--   @llvm.ssub.with.overflow.i64@: SIGNED overflow semantics -- the
--   carry is 1 if and only if the exact result does not fit in
--   'Int64', 0 otherwise (the canonical probe checks exactly this:
--   e.g. @(-1) + 1@ carries 0 despite the unsigned carry-out being
--   1, so 'uadd' would miscompile it).
--
-- Result order is per-primop: 'plusWord2#'/'timesWord2#' are
-- @(high, low)@ (the high word first), while
-- 'addWordC#'/'subWordC#'/'addIntC#'/'subIntC#' are @(result, carry)@
-- (the sum/difference first, matching GHC's @(# sum, carry #)@
-- order). Packing @(result, carry)@ high-first would swap the pair
-- and miscompile every carry chain (caught by the carry-overflow
-- live-parity leg). See Note [Canonical Bit-Manipulation Lowering]
-- for the sibling intrinsics.
--
-- Note [Fixed-Width Word Arithmetic]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Pinned GHC 9.14 STG keeps fixed-width machine arithmetic in its
-- own primop spellings: 'Word64#' shifts arrive as
-- 'uncheckedShiftL64#'/'uncheckedShiftRL64#' and 'Int64#' shifts as
-- 'uncheckedIShiftL64#'/'uncheckedIShiftRA64#'/'uncheckedIShiftRL64#'
-- (not the machine-word 'uncheckedShiftL#'), and 'Word32#'
-- arithmetic\/comparisons arrive as
-- 'plusWord32#'\/'timesWord32#'\/... (not widened 'Word#'
-- spellings). They lower through the same 'intBinop'\/'intCmp'
-- lanes as their machine-word siblings: LLVM integer instructions are
-- width-polymorphic, so the i64 lane selects the exact GHC modular
-- arithmetic (verified name by name against the pinned GHC:
-- 'uncheckedIShiftL64#'\/'RA64#'\/'RL64#' compile from 'GHC.Prim'
-- imports while 'negateWord32#', 'and32#'\/'or32#'\/'xor32#',
-- 'andInt64#'\/'orInt64#'\/'xorInt64#'\/'notInt64#' and the 32-bit
-- shift spellings do not exist -- that traffic widens through
-- 'and#'\/'uncheckedShiftL#' plus 'narrow32Word#' instead, and any
-- such spelling refuses loudly). See Note [Fixed-Width Word
-- Arithmetic] at 'lowerPrimop'.
--
-- Note [Canonical Numeric Conversion Completions]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The remaining pinned-GHC 9.14 numeric conversions that real
-- fixed-width and float-bit-twiddling '.hs' sources emit (verified
-- name by name against the pinned GHC and the sibling JVM lane in
-- 'native-hs/mstg/JvmPrimopLower.hs' and 'MstgToJvmClass.hs', which
-- lower every one of these spellings): narrow 'Word8#'/'Word16#'/
-- 'Word32#' to 'Int#' zero-extend through 'intCast' 'CZExt' (the
-- unsigned mirror of the sign-extending 'int8ToInt#'/'int16ToInt#'/
-- 'int32ToInt#' siblings), 'Word64#' to 'Int#' is a same-width bit
-- identity ('intCast' 'CBitCast'), the 64-bit cross-width
-- 'intToWord64#'/'wordToInt64#' are same-width bit identities on
-- 64-bit targets (neighbours of 'intToInt64#'/'wordToWord64#'), the
-- narrow same-width 'int8ToWord8#'/'int16ToWord16#'/'int32ToWord32#'
-- are bit identities and 'word8ToWord16#' zero-extends, and 'Int64#'
-- to and from 'Double#' uses the exact numeric casts
-- ('int64ToDouble#' via 'CSIToFP', 'doubleToInt64#' via 'FPToSI',
-- truncating toward zero exactly like the 'double2Int#' sibling).
-- The float/double bit-pattern re-interpretations
-- ('castFloatToWord32#', 'castWord32ToFloat#',
-- 'castDoubleToWord64#', 'castWord64ToDouble#') are NOT numeric
-- conversions: they 'bitcast' the exact lane ('floatBitsToWord'/
-- 'wordBitsToFloat'), so e.g. the bits of @1.5f@ re-interpret as
-- @0x3FC00000@ and back without rounding, matching GHC bit for
-- bit. A 'bitcast' between float/double and integer lanes is not a
-- pointer cast (see the Mandatory IR Quality Contract in the module
-- header), so the zero-cast gate admits it. Any other conversion
-- spelling still refuses loudly at 'lowerPrimop'. See Note
-- [Canonical Numeric Conversion Completions] at 'lowerPrimop',
-- 'floatBitsToWord' and 'wordBitsToFloat'.
--
-- Note [Byte-Array Sizes and Typed Element Lanes]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'newByteArray#' buffers carry the exact requested BYTE count in
-- word 0 (not the word count): 'sizeofByteArray#',
-- 'sizeofMutableByteArray#' (pure, deprecated upstream in favour of
-- 'getSizeofMutableByteArray#' but still emitted for old sources)
-- and 'getSizeofMutableByteArray#' load it directly, so sizes are
-- exact for every request including non-word multiples (a 10-byte
-- request reports 10, verified against the pinned oracle).
-- 'resizeMutableByteArray#' allocates a fresh exact-count buffer,
-- copies @min(old, new)@ payload bytes with @memmove@, and leaves
-- the extension zeroed ('calloc'); the old buffer is leaked, which
-- is unobservable (no identity or interior-pointer primop can tell)
-- and keeps the zeroed-slab invariant. 'shrinkMutableByteArray#'
-- restamps the count in place, even growing (the oracle reports the
-- grown size too); capacity never changes, so out-of-capacity
-- access is caller undefined behavior exactly as natively.
-- The bignum limb-count header is untouched: 'callocMagBuf' still
-- stores limb counts for 'IP'/'IN' payloads, and 'intDecode' reads
-- word 0 only from tagged 'IP'/'IN' objects, which are built
-- exclusively by 'callocMagBuf' (never from 'newByteArray#'
-- buffers, which are tagless 'TyPtr's). No in-fragment path decodes
-- a fresh buffer as a bignum.
--
-- Every pinned-GHC typed element lane lowers (each spelling
-- verified by a compiling 'GHC.Prim' import against the pinned
-- oracle; byte offsets below are oracle-observed by dumping a
-- filled buffer around one typed write at element index 1):
--
-- * 'Char#' elements are single bytes at byte offset @i@
--   ('indexCharArray#'/'readCharArray#'/'writeCharArray#'): reads
--   zero-extend the byte to the 'i32' 'Char#' lane, writes truncate
--   to the low 8 bits (the oracle stores @232@ for @chr# 1000#@ and
--   reads it back as @232@, so truncation matches natively);
-- * 8-bit lanes ride the byte lane identically ('Int8# '/'Word8#':
--   same loads and stores; sign lives in the conversions, never in
--   the lane, exactly like the word lane);
-- * 16-bit lanes ('Int16# '/'Word16#') are @i16@ slots at narrow
--   index @4 + i@ (byte offset @2*i@); 32-bit lanes ('Int32# '/
--   'Word32#') are @i32@ slots at narrow index @2 + i@ (byte offset
--   @4*i@); the GEP element type is the lane type itself, so no
--   cast ever materializes and values ride their narrow reps
--   exactly ('int16' -> 'i16', 'word32' -> 'i32', ...);
-- * 64-bit lanes ('Int64# '/'Word64#') share the word slot with
--   'Word#' exactly (signedness lives in the operations, never in
--   the lane, the Batch 3 rule);
-- * 'Float#' elements are @float@ slots at float index @2*i + 2@
--   (byte offset @4*i@) and 'Double#' elements are @double@ slots
--   at word index @i + 1@ (byte offset @8*i@): loads and stores use
--   the lane type, so bits are preserved exactly with no numeric
--   conversion ('float2Double#'/'double2Float#' stay explicit).
--
-- Verified absent from the pinned GHC and still refusing loudly,
-- never approximated: 'double2Word#', 'float2Word#', 'int2Word64#',
-- 'word642Int#', and every 32-bit shift spelling (that traffic
-- widens through 'Word#' shifts plus 'narrow32Word#', Batch 3 rule).
-- See Note [Byte-Array Sizes and Typed Element Lanes] at
-- 'lowerPrimop', 'bufNarrowSlot', 'bufFloatSlot', 'bufDoubleSlot',
-- 'newByteArray', 'sizeOfByteArray', 'resizeMutableByteArray' and
-- 'shrinkMutableByteArray'.
--
-- Note [Stable Pointers Without a Collector]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The backend has no moving collector ('INV-HEAP-001': ordinary
-- objects, host reclamation), so a stable pointer is the object
-- pointer itself: 'makeStablePtr#' passes its lifted payload
-- through ('StablePtr#' rides the 'Addr#'\/pointer lane, exactly
-- like every other heap reference, never laundered through an
-- integer), 'deRefStablePtr#' passes it back, and freeing is
-- identity. An unlifted payload refuses loudly (there is no box to
-- point at). 'keepAlive#' runs its known-function continuation on
-- the incoming state after forcing the object (the force is the
-- rooting operation a collector would need); the single-field
-- struct matches the 'MkSolo#' use site. 'atomicSwapMutVar#' is a
-- plain read-then-write: single-threaded cells admit no
-- interleaving, so the swap is observably atomic. 'finalizeWeak#'
-- has no driver (no automatic reclamation); explicit
-- 'finalizeForeignPtr' runs Haskell finalizers synchronously
-- through the 'ForeignPtr' builtins instead, and a genuine weak
-- trigger traps loudly rather than silently skipping (the
-- 'divZeroError' precedent for statically-dead error arms).
-- See Note [Stable Pointers Without a Collector] at 'makeStablePtr',
-- 'deRefStablePtr', 'keepAlive', 'atomicSwapMutVar' and
-- 'finalizeWeak'.
--
-- | 'keepAlive#' on raw arguments (see Note [Stable Pointers
-- Without a Collector]): @a -> State# -> (State# -> (# State#,
-- b #)) -> (# State#, b #)@. Unlike every other primop it is
-- handled at the 'AstOp' site, because its continuation arrives as
-- a raw function reference and the pre-lowered primop arguments no
-- longer name it. The continuation must be a known function (the
-- same shape 'runMainIO1' demands); it runs on the incoming state
-- with the object kept alive by the forcing read below (a GC root
-- in the collecting backend, a plain value here). The call result
-- is repackaged as the single-field struct the 'MkSolo#' use site
-- unwraps, exactly like the other state-pair primops.
keepAliveRaw :: Ctx -> [AstArg] -> [LlvmType] -> M (LlvmValue, LlvmType)
keepAliveRaw ctx rawArgs retTys = case rawArgs of
  [obj, s, AstVar k] -> do
    (objVal, objTy) <- lowerArg obj
    case objTy of
      TyPtr -> do
        _ <- forceObj objVal
        pure ()
      _ -> pure ()
    found <- lookupEnv k
    (code, funSig, freevals) <- case found of
      Just (EVFun funCode funSig frees) -> pure (funCode, funSig, frees)
      _ -> case lookup k (ctxTops ctx) of
        Just (EVFun funCode funSig frees) -> pure (funCode, funSig, frees)
        _ -> lowerFail
          "MstgToLlvmBitcode: keepAlive# needs a known function continuation"
    (sVal, sTy) <- lowerArg s
    -- The continuation takes its captures then the state (the same
    -- freevals-plus-arguments convention 'runMainIO1' and
    -- 'withFile1' demand): the state rides the last slot.
    -- See Note [Total Indexing] in 'LlvmBitcodeAst': the state rides
    -- the last slot, so the non-empty parameter list splits totally.
    actuals <- case snocView (sigParams funSig) of
      Nothing -> lowerFail
        "MstgToLlvmBitcode: keepAlive# continuation takes no state"
      Just (_, wantTy) -> do
        sActual <- coerceTo (sVal, sTy) wantTy
        pure (freevals ++ [(sActual, wantTy)])
    (v, t) <- callWith TailNone ctx code funSig actuals
    ret <- oneRet retTys "keepAlive#"
    out <- coerceTo (v, t) ret
    buildStruct retTys [(out, ret)]
  _ -> lowerFail "MstgToLlvmBitcode: keepAlive# needs 3 args"

-- Note [Exceptions Are Uncatchable]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Superseded for the primop fragment by Note [Status-Return
-- Exception Lowering] below ('catch#'\/'raise#' now unwind to a
-- real handler); kept as the anchor older call-site comments
-- reference. Base-level shortcuts that bypass the primops
-- ('throwIO' and 'ioError' builtins, 'error') still trap through
-- 'mstg.abort' and are not catchable here.
-- See Note [Exceptions Are Uncatchable] at the trapping builtins.
--
-- Note [Status-Return Exception Lowering]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The LLVM AST has no @invoke@\/@landingpad@, so @catch#@\/
-- @raise#@ unwind by status return instead of EH pads:
-- 'exceptionGlobalName' holds the in-flight exception pointer
-- (@null@ when none), and 'exceptionDepthName' counts dynamically
-- enclosing @catch#@ frames. 'raisePrim' stores the payload,
-- then branches to @mstg.abort@ when the depth is zero (uncaught
-- stays fail-closed, exactly the old trap) and otherwise returns
-- @undef@, so intermediate frames hand the dead result back
-- untouched until the nearest @catch#@ observes the status.
-- 'catchRaw' clears the slot, bumps the depth, calls the action,
-- drops the depth, and branches on the slot: the handler arm
-- clears the slot, calls the handler with @(exception, state)@
-- (arity pinned by 'validateCatchHandlerArity') and both arms
-- join on a phi over the normalized @catch#@ result. Dereferencing
-- the dead result before the nearest catch is outside the
-- fragment (the JVM lane's dead zero code after @athrow@ is the
-- same discipline). A handler naming no known function keeps the
-- old accept-and-discard compile shape but traps at runtime if
-- actually taken, so previously lowering programs still lower.
-- 'maskAsyncExceptions#'\/'unmaskAsyncExceptions#' still run
-- their action inline: no asynchronous exception can arrive (no
-- 'killThread', no 'throwTo'), so masking state is unobservable.
-- See Note [Status-Return Exception Lowering] at 'catchRaw' and
-- 'raisePrim'.
--
-- Note [Explicit Handler Frames]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'catchRaw' additionally maintains an explicit frame stack on
-- top of the depth counter: before calling the action it
-- @alloca@s a @{ ptr prev, ptr handler }@ frame (layout pinned by
-- 'handlerFrameType' in 'MstgToLlvm'), links the previous
-- @mstg.exnFrameHead@ into field 0, nulls the handler field (the
-- handler is called inline through its resolved code pointer by
-- the status-return path, never through this slot), and publishes
-- the frame as the new head; when the action returns it restores
-- the previous head, so a handler never runs under its own frame
-- and the nearest enclosing handler is always the list head at a
-- @raise#@. Nested @catch#@ frames therefore form a real linked
-- list in the emitted IR, auditable by the pure
-- 'auditHandlerStack' mirror in 'MstgToLlvm' (See Note [W275
-- Boxed Array and Explicit Handler Frames] there).
-- See Note [Explicit Handler Frames] at 'catchRaw'.
catchRaw :: Ctx -> [AstArg] -> [LlvmType] -> M (LlvmValue, LlvmType)
catchRaw ctx rawArgs retTys = case rawArgs of
  [actArg, handlerArg, sArg] -> do
    (sVal, sTy) <- lowerArg sArg
    _ <- emit
      (IStore (ValConstTy TyPtr ConstNull)
        (ValGlobal exceptionGlobalName) Nothing False)
    _ <- bumpExnDepth 1
    -- Explicit handler frame (See Note [Explicit Handler Frames]
    -- below): link a fresh @{ prev, handler }@ frame at the head
    -- of @mstg.exnFrameHead@ for the duration of the action call.
    frame <- emitV (IAlloca handlerFrameType (intConst i64 1) (Just 8))
    prevFrame <- emitV
      (ILoad TyPtr (ValGlobal exceptionFrameHeadName) Nothing False)
    prevSlot <- emitV
      (IGetElementPtr False handlerFrameType frame
        [intConst i64 0, intConst i64 0])
    _ <- emit (IStore prevFrame prevSlot Nothing False)
    handlerSlot <- emitV
      (IGetElementPtr False handlerFrameType frame
        [intConst i64 0, intConst i64 1])
    _ <- emit
      (IStore (ValConstTy TyPtr ConstNull) handlerSlot Nothing False)
    _ <- emit (IStore frame (ValGlobal exceptionFrameHeadName) Nothing False)
    (code, funSig, freevals) <- resolveKnownFun ctx "catch#" actArg
    actuals <- trailingStateActuals "catch#" funSig freevals (sVal, sTy)
    (v, t) <- callWith TailNone ctx code funSig actuals
    _ <- bumpExnDepth (-1)
    _ <- emit (IStore prevFrame (ValGlobal exceptionFrameHeadName) Nothing False)
    normal <- normalizeCatchResult retTys (v, t)
    exc <- emitV
      (ILoad TyPtr (ValGlobal exceptionGlobalName) Nothing False)
    has <- emitV
      (ICmp ICmpNe TyPtr exc (ValConstTy TyPtr ConstNull))
    handlerBlk <- fresh "catch.handler"
    joinBlk <- fresh "catch.join"
    cur <- currentBlock
    _ <- emit (ICondBr has handlerBlk joinBlk)
    beginBlock handlerBlk
    _ <- emit
      (IStore (ValConstTy TyPtr ConstNull)
        (ValGlobal exceptionGlobalName) Nothing False)
    handlerRes <- tryResolveKnownFun ctx handlerArg
    handled <- case handlerRes of
      Just (hcode, hsig, hfrees) -> do
        let userSlots = sigUserRegs hsig ++ sigOverflow hsig
        eitherFail
          (validateCatchHandlerArity (length userSlots - length hfrees))
        (excTy, hStateTy) <- case drop (length hfrees) userSlots of
          [et, st] -> pure (et, st)
          _ -> lowerFail
            "MstgToLlvmBitcode: catch# handler needs exception and state slots"
        excActual <- coerceTo (exc, TyPtr) excTy
        sActual <- coerceTo (sVal, sTy) hStateTy
        (hv, ht) <- callWith TailNone ctx hcode hsig
          (hfrees ++ [(excActual, excTy), (sActual, hStateTy)])
        normalizeCatchResult retTys (hv, ht)
      Nothing -> do
        _ <- emit
          (ICall TailNone CCC (TyFun TyVoid [] False)
            (ValGlobal "mstg.abort") [] [])
        _ <- emit IUnreachable
        pure normal
    _ <- emit (IBr joinBlk)
    beginBlock joinBlk
    phi <- emitV (IPhi (snd normal) [(fst normal, cur), (fst handled, handlerBlk)])
    pure (phi, snd normal)
  _ -> lowerFail "MstgToLlvmBitcode: catch# needs 3 args"

-- | Normalize an action\/handler result to the @catch#@ primop
-- result shape: already the anonymous struct of 'retTys' passes
-- through; otherwise the single-result shape the fragment has
-- always produced (one rep, coerced and boxed in a struct).
normalizeCatchResult
  :: [LlvmType] -> (LlvmValue, LlvmType) -> M (LlvmValue, LlvmType)
normalizeCatchResult retTys (v, t)
  | t == TyStruct False retTys = pure (v, t)
  | otherwise = do
      ret <- oneRet retTys "catch#"
      out <- coerceTo (v, t) ret
      buildStruct retTys [(out, ret)]

-- | Adjust the @mstg.exnDepth@ handler counter by a signed delta.
bumpExnDepth :: Integer -> M LlvmValue
bumpExnDepth delta = do
  cur <- emitV (ILoad i64 (ValGlobal exceptionDepthName) Nothing False)
  nxt <- emitV (IBinop BAdd [] i64 cur (intConst i64 delta))
  _ <- emit (IStore nxt (ValGlobal exceptionDepthName) Nothing False)
  pure nxt

-- | Non-failing 'resolveKnownFun': 'Nothing' when the argument
-- names no known function in this link unit (resolution is pure
-- lookup, so discarding the state on failure is exact).
tryResolveKnownFun
  :: Ctx -> AstArg -> M (Maybe (String, Sig, [(LlvmValue, LlvmType)]))
tryResolveKnownFun ctx arg = M $ \st ->
  case unM (resolveKnownFun ctx "catch#" arg) st of
    Left _ -> Right (Nothing, st)
    Right (found, st') -> Right (Just found, st')

-- | Capture actuals plus one trailing state actual coerced to
-- the callee's final parameter slot.
trailingStateActuals
  :: String -> Sig -> [(LlvmValue, LlvmType)]
  -> (LlvmValue, LlvmType) -> M [(LlvmValue, LlvmType)]
trailingStateActuals name funSig freevals (sVal, sTy) =
  case snocView (sigParams funSig) of
    Nothing -> lowerFail
      ("MstgToLlvmBitcode: " ++ name ++ " action takes no state")
    Just (_, wantTy) -> do
      sActual <- coerceTo (sVal, sTy) wantTy
      pure (freevals ++ [(sActual, wantTy)])

-- | Run the action of 'maskAsyncExceptions#' or
-- 'unmaskAsyncExceptions#' (see Note [Status-Return Exception
-- Lowering]): resolve a known function and call it with its
-- captures plus the state.
runMaskedAction
  :: Ctx -> String -> AstArg -> AstArg -> M (LlvmValue, LlvmType)
runMaskedAction ctx name actArg sArg = do
  (sVal, sTy) <- lowerArg sArg
  (code, funSig, freevals) <- resolveKnownFun ctx name actArg
  actuals <- case snocView (sigParams funSig) of
    Nothing -> lowerFail
      ("MstgToLlvmBitcode: " ++ name ++ " action takes no state")
    Just (_, wantTy) -> do
      sActual <- coerceTo (sVal, sTy) wantTy
      pure (freevals ++ [(sActual, wantTy)])
  callWith TailNone ctx code funSig actuals

-- | 'maskAsyncExceptions#' and 'unmaskAsyncExceptions#' run their
-- action inline (see Note [Exceptions Are Uncatchable]).
maskRaw :: Ctx -> [AstArg] -> [LlvmType] -> M (LlvmValue, LlvmType)
maskRaw ctx rawArgs retTys = case rawArgs of
  [actArg, sArg] -> do
    (v, t) <- runMaskedAction ctx "maskAsyncExceptions#" actArg sArg
    ret <- oneRet retTys "maskAsyncExceptions#"
    out <- coerceTo (v, t) ret
    buildStruct retTys [(out, ret)]
  _ -> lowerFail "MstgToLlvmBitcode: maskAsyncExceptions# needs 2 args"

-- Note [STM Transactions Run Inline]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'atomically#' runs its STM action inline through 'runMaskedAction'
-- (the same known-function handoff 'catch#' and the masking primops
-- use): the transaction executes directly against the plain
-- single-slot 'TVar#' cells (see Note [TVar Cells]), so the commit
-- is the program order the optimizer observes. That is exactly
-- native STM semantics for every retry-free transaction: no log is
-- observable, and a committed transaction's effects are precisely
-- its direct reads and writes. Transactions racing each other on
-- the same cells from two 'fork#' threads are outside the fragment
-- (no STM log or conflict detector exists here); sequential and
-- disjoint-cell concurrent use -- every canonical use -- executes
-- exactly.
-- 'catchSTM#' runs its action and discards its handler, which is
-- never lowered (mirroring 'catch#', whose handler may name a
-- library closure with no definition in the link unit): the only
-- source of an STM retry is 'retry#', which refuses loudly below,
-- so no admitted program can trigger the handler and discarding it
-- is unobservable. Lowering a trapping 'retry#' instead would be
-- unsound here -- 'catchSTM# retry h' must run 'h', not trap -- so
-- 'retry#' stays a compile-time refusal: with no scheduler to
-- suspend to or wake from, a reached retry blocks forever, and only
-- a loud refusal keeps that fail-closed.
-- 'sameTVar#' compares two 'TVar#' cells by identity: cells are heap
-- references, so pointer equality is the answer (the unboxed 'Int#'
-- lane, like 'reallyUnsafePtrEquality#'). The primop is pure -- it
-- takes no state token, unlike the other 'TVar#' primops. An STM
-- action that is not a known function refuses loudly, exactly like
-- 'catch#' and 'fork#'.
-- See Note [STM Transactions Run Inline] at 'atomicallyRaw' and
-- 'catchSTMRaw'.
atomicallyRaw :: Ctx -> [AstArg] -> [LlvmType] -> M (LlvmValue, LlvmType)
atomicallyRaw ctx rawArgs retTys = case rawArgs of
  [actArg, sArg] -> do
    (v, t) <- runMaskedAction ctx "atomically#" actArg sArg
    ret <- oneRet retTys "atomically#"
    out <- coerceTo (v, t) ret
    buildStruct retTys [(out, ret)]
  _ -> lowerFail "MstgToLlvmBitcode: atomically# needs 2 args"

catchSTMRaw :: Ctx -> [AstArg] -> [LlvmType] -> M (LlvmValue, LlvmType)
catchSTMRaw ctx rawArgs retTys = case rawArgs of
  [actArg, _handlerArg, sArg] -> do
    (v, t) <- runMaskedAction ctx "catchSTM#" actArg sArg
    ret <- oneRet retTys "catchSTM#"
    out <- coerceTo (v, t) ret
    buildStruct retTys [(out, ret)]
  _ -> lowerFail "MstgToLlvmBitcode: catchSTM# needs 3 args"

-- Note [Threads and Blocking MVars]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'fork#' spawns a real operating-system thread ('pthread_create',
-- detached immediately: the parent never joins, and every
-- canonical forked thread is joined logically through 'MVar#'
-- handshakes before the parent returns, so no thread outlives the
-- program). The child runs the action closure with the root
-- capability (see 'capGlobalName'): capabilities only thread an
-- allocation root for a future moving collector, and nothing in
-- the fragment moves objects, so sharing one capability across
-- threads is sound; the force root ('fiberRootGlobal') is likewise
-- write-only today.
-- The entry helper (see 'ensureForkEntry') unpacks one heap
-- environment object -- the exact closure layout 'materializeClosure'
-- builds (tag, code pointer, captures in order) -- and calls the
-- action with its captures plus the erased state. The prototype of
-- 'pthread_create' is triple-independent (all 'TyPtr' lanes); the
-- 'pthread_detach' thread-id lane is triple-gated (pointer on
-- Darwin, 64-bit word on Linux), exactly like the calling
-- convention splits elsewhere. Spawn failure traps loudly (no
-- silent single-threaded fallback); the returned 'ThreadId#' is
-- always a null of the declared lane (every canonical use
-- discards it -- any program inspecting thread identities needs
-- 'myThreadId#'/'killThread#', which refuse loudly).
-- Mutual exclusion rides sequentially-consistent
-- compare-exchange with system scope: the shared-bump allocator
-- (see 'mstgAlloc'), the slow-path refill lock (see
-- 'mstgAllocSlow' and 'slowLockGlobal'), and the 'MVar#' cell lock
-- (see Note [MVar Cells]). Blocking 'MVar#' operations release the
-- cell lock and yield ('sched_yield', see 'schedYieldDecl') on
-- every empty/full retry, so producers on any thread make
-- progress. Results stay deterministic: thread interleavings never
-- change the values 'MVar#' cells carry in any canonical program.
-- See Note [Threads and Blocking MVars] at 'forkRaw',
-- 'ensureForkEntry', 'mstgAlloc', 'mstgAllocSlow', 'schedYieldDecl'
-- and Note [MVar Cells].
forkRaw :: Ctx -> [AstArg] -> [LlvmType] -> M (LlvmValue, LlvmType)
forkRaw ctx rawArgs retTys = case rawArgs of
  [actArg, _sArg] -> do
    (code, funSig, freevals) <- case actArg of
      AstVar ident -> do
        found <- lookupEnv ident
        case found of
          Just (EVFun funCode funSig frees) -> pure (funCode, funSig, frees)
          _ -> case lookup ident (ctxTops ctx) of
            Just (EVFun funCode funSig frees) -> pure (funCode, funSig, frees)
            _ -> lowerFail
              "MstgToLlvmBitcode: fork# needs a known function action"
      _ -> lowerFail "MstgToLlvmBitcode: fork# needs a known function action"
    (envObj, _) <- materializeClosure code freevals
    entryName <- ensureForkEntry ctx code funSig (map snd freevals)
    triple <- getTriple
    let tidLane = if "linux" `isInfixOf` triple then i64 else TyPtr
        createTy = TyFun i32 [TyPtr, TyPtr, TyPtr, TyPtr] False
        detachTy = TyFun i32 [tidLane] False
        nullPtr = ValConstTy TyPtr ConstNull
    noteForeignDecl "pthread_create" i32 [TyPtr, TyPtr, TyPtr, TyPtr]
    noteForeignDecl "pthread_detach" i32 [tidLane]
    tidSlot <- emitV (IAlloca tidLane (intConst i64 1) (Just 8))
    tidSlotPtr <-
      emitV (IGetElementPtr True (TyInt 8) tidSlot [intConst i64 0])
    let entryPtr = ValConstTy TyPtr (ConstGlobalAddr entryName)
    rc <- emitV
      (ICall TailNone CCC createTy (ValGlobal "pthread_create")
        [tidSlotPtr, nullPtr, entryPtr, envObj] [])
    ok <- emitV (ICmp ICmpEq i32 rc (intConst i32 0))
    tOk <- fresh "fork.ok"
    tBad <- fresh "fork.spawn.trap"
    _ <- emit (ICondBr ok tOk tBad)
    beginBlock tBad
    trapHere
    beginBlock tOk
    tid <- emitV (ILoad tidLane tidSlotPtr Nothing False)
    _ <- emit (ICall TailNone CCC detachTy (ValGlobal "pthread_detach") [tid] [])
    case retTys of
      [t]
        | t == TyPtr -> buildStruct retTys [(nullPtr, TyPtr)]
        | t == i64 -> buildStruct retTys [(intConst i64 0, i64)]
        | otherwise ->
            lowerFail "MstgToLlvmBitcode: fork# ThreadId lane unsupported"
      [] -> buildStruct retTys []
      _ -> lowerFail "MstgToLlvmBitcode: fork# needs one result rep"
  _ -> lowerFail "MstgToLlvmBitcode: fork# needs 2 args"

-- | Outline one @pthread_create@ entry helper per forked function
-- (see Note [Threads and Blocking MVars]): @ptr @entry(ptr %env)@
-- unpacks the closure-layout environment (tag, code, captures) and
-- calls the action with its captures plus the erased state. The
-- capture lanes are baked into the loads, so the same function
-- reuses one helper at every fork site (deduplicated by
-- 'ensureHelper', exactly like the apply trampolines).
ensureForkEntry :: Ctx -> String -> Sig -> [LlvmType] -> M String
ensureForkEntry ctx code sig capLanes = do
  let entryName = code ++ ".forkentry"
  ensureHelper entryName $ do
    ((), blocks, _) <- withFuncBody (entryName ++ ".entry") [] $ do
      let env = ValArg 0
          nullPtr = ValConstTy TyPtr ConstNull
      caps <- mapM
        (\(k, lane) -> loadTypedPayload env (2 + k) lane)
        (zip [0 :: Int ..] capLanes)
      stateNull <- case reverse (sigParams sig) of
        [] -> pure (nullPtr, TyPtr)
        (lane : _)
          | lane == TyPtr -> pure (nullPtr, TyPtr)
          | lane == i64 -> pure (intConst i64 0, i64)
          | otherwise -> lowerFail
              ("MstgToLlvmBitcode: fork entry state lane unsupported: "
                ++ show lane)
      -- 'callWith' forwards '%cap' itself (see 'prepareCallActuals'),
      -- so only the captures plus the erased state ride here.
      let actuals = zip caps capLanes ++ [stateNull]
      _ <- callWith TailNone ctx code sig actuals
      _ <- emit (IRet (Just (TyPtr, nullPtr)))
      pure ()
    checkBlocks blocks
    addFunc
      (mkFunc entryName LInternal CCC TyPtr [(TyPtr, [])] [] [] blocks)
  pure entryName

-- | Lower a machine operation. Integer/word/address/float/double
-- arithmetic, comparisons and conversions map to single LLVM
-- instructions; multi-value results (quotRem, seq#, state pairs) map
-- to struct builds; tagToEnum# allocates from the constructor table.
-- See Note [Canonical Bit-Manipulation Lowering] for the
-- bit-counting intrinsics, See Note [Canonical Carry Lowering] for
-- the multi-word carry primops and See Note [Canonical Numeric
-- Conversion Completions] for the remaining conversion spellings.
lowerPrimop
  :: Ctx
  -> String
  -> [(LlvmValue, LlvmType)]
  -> [LlvmType]
  -> Maybe AstIdent
  -> M (LlvmValue, LlvmType)
lowerPrimop ctx name args rets tycon = do
  -- 'ByteArray#' bulk/index lane gate (See Note [W277 Unboxed Sums
  -- and ByteArray Bulk Policy] in 'MstgToLlvm'): spellings classified
  -- by the policy table with arity drift refuse here, before any
  -- bulk instruction is emitted.
  case byteArrayPrimopByName name of
    Just _ -> eitherFail (validateByteArrayPrimop name (length args))
    Nothing -> pure ()
  case rtsHookPrimopByName name of
    Just _ -> eitherFail
      (validateRtsHookPrimop name (length args) (length rets))
    Nothing -> pure ()
  lowerPrimopDispatch ctx name args rets tycon

-- | Primop dispatch proper (see 'lowerPrimop' for the policy gate).
lowerPrimopDispatch
  :: Ctx
  -> String
  -> [(LlvmValue, LlvmType)]
  -> [LlvmType]
  -> Maybe AstIdent
  -> M (LlvmValue, LlvmType)
lowerPrimopDispatch ctx name args rets tycon = case name of
  -- Signed integer arithmetic.
  "+#" -> intBinop True BAdd
  "-#" -> intBinop True BSub
  "*#" -> intBinop True BMul
  "quotInt#" -> intBinop True BSDiv
  "remInt#" -> intBinop True BSRem
  "negateInt#" -> intNegate
  "and#" -> intBinop True BAnd
  "or#" -> intBinop True BOr
  "xor#" -> intBinop True BXor
  "not#" -> intNot
  -- 'Int#' bitwise spellings GHC 9.14 emits alongside (and sometimes
  -- instead of) the 'Word#' families above: identical two's-complement
  -- semantics, so identical lowering.
  "andI#" -> intBinop True BAnd
  "orI#" -> intBinop True BOr
  "xorI#" -> intBinop True BXor
  "notI#" -> intNot
  "uncheckedIShiftL#" -> intBinop True BShl
  "uncheckedIShiftRA#" -> intBinop True BAShr
  "uncheckedIShiftRL#" -> intBinop True BLShr
  -- Unsigned word arithmetic.
  "plusWord#" -> intBinop False BAdd
  "minusWord#" -> intBinop False BSub
  "timesWord#" -> intBinop False BMul
  "quotWord#" -> intBinop False BUDiv
  "remWord#" -> intBinop False BURem
  "uncheckedShiftL#" -> intBinop False BShl
  "uncheckedShiftRL#" -> intBinop False BLShr
  -- Signed integer comparisons.
  "eqInt#" -> intCmp True ICmpEq
  "neInt#" -> intCmp True ICmpNe
  "gtInt#" -> intCmp True ICmpSgt
  "geInt#" -> intCmp True ICmpSge
  "ltInt#" -> intCmp True ICmpSlt
  "leInt#" -> intCmp True ICmpSle
  -- Unboxed 'Int#' comparisons (symbol spellings GHC emits for the
  -- 'Eq'/'Ord' methods on 'Int'; same signed semantics as above).
  "==#" -> intCmp True ICmpEq
  "/=#" -> intCmp True ICmpNe
  "<#" -> intCmp True ICmpSlt
  "<=#" -> intCmp True ICmpSle
  ">#" -> intCmp True ICmpSgt
  ">=#" -> intCmp True ICmpSge
  -- Unsigned word comparisons.
  "eqWord#" -> intCmp False ICmpEq
  "neWord#" -> intCmp False ICmpNe
  "gtWord#" -> intCmp False ICmpUgt
  "geWord#" -> intCmp False ICmpUge
  "ltWord#" -> intCmp False ICmpUlt
  "leWord#" -> intCmp False ICmpUle
  -- 'Word64#' arithmetic and bitwise ops (same two's-complement
  -- machine words as 'Word#'; unsigned division semantics).
  "plusWord64#" -> intBinop False BAdd
  "subWord64#" -> intBinop False BSub
  "timesWord64#" -> intBinop False BMul
  "quotWord64#" -> intBinop False BUDiv
  "remWord64#" -> intBinop False BURem
  "and64#" -> intBinop False BAnd
  "or64#" -> intBinop False BOr
  "xor64#" -> intBinop False BXor
  "not64#" -> intNot
  -- 'Int64#' bitwise spellings (w265-08): GHC 9.14's 'Bits' instances
  -- reach the machine ops through 'and64#' etc., but hand-written MSTG
  -- and sibling producers spell the fixed-width family directly; the
  -- signed flag is inert for and/or/xor/not (two's-complement lanes).
  "andInt64#" -> intBinop True BAnd
  "orInt64#" -> intBinop True BOr
  "xorInt64#" -> intBinop True BXor
  "notInt64#" -> intNot
  "andWord64#" -> intBinop False BAnd
  "orWord64#" -> intBinop False BOr
  "xorWord64#" -> intBinop False BXor
  "notWord64#" -> intNot
  -- 'Word64#' comparisons (unsigned, like 'Word#').
  "eqWord64#" -> intCmp False ICmpEq
  "neWord64#" -> intCmp False ICmpNe
  "gtWord64#" -> intCmp False ICmpUgt
  "geWord64#" -> intCmp False ICmpUge
  "ltWord64#" -> intCmp False ICmpUlt
  "leWord64#" -> intCmp False ICmpUle
  -- 'Word64#' shift spellings GHC 9.14 emits for fixed-width shifts
  -- (See Note [Fixed-Width Word Arithmetic]): same two's-complement
  -- lane as 'Word#', unsigned shift semantics.
  "uncheckedShiftL64#" -> intBinop False BShl
  "uncheckedShiftRL64#" -> intBinop False BLShr
  -- 'Word32#' arithmetic and comparisons (see Note [Fixed-Width
  -- Word Arithmetic]): 32-bit lanes, unsigned division and shift
  -- semantics, wrapping on overflow exactly like GHC.
  "plusWord32#" -> intBinop False BAdd
  "subWord32#" -> intBinop False BSub
  "timesWord32#" -> intBinop False BMul
  "quotWord32#" -> intBinop False BUDiv
  "remWord32#" -> intBinop False BURem
  "eqWord32#" -> intCmp False ICmpEq
  "neWord32#" -> intCmp False ICmpNe
  "gtWord32#" -> intCmp False ICmpUgt
  "geWord32#" -> intCmp False ICmpUge
  "ltWord32#" -> intCmp False ICmpUlt
  "leWord32#" -> intCmp False ICmpUle
  -- Remaining 'Word32#'/'Int32#' fast-int spellings verified present
  -- in pinned GHC 9.14 via 'GHC.Exts' name probes (W286): 'minusWord32#'
  -- and 'notWord32#' arrive alongside the arithmetic above, 32-bit
  -- shifts arrive as 'uncheckedShiftL32#'/'uncheckedShiftRL32#' (Word)
  -- and 'uncheckedIShiftL32#'/'RA32#'/'RL32#' (Int), and 'Int32#'
  -- arithmetic\\/comparisons arrive as 'plusInt32#'\\/...\\/eqInt32#.
  -- (The 'and32#'/'or32#'/'xor32#' spellings do not exist in GHC 9.14
  -- and still refuse loudly.) Same width-polymorphic lanes as above;
  -- See Note [Fast Integer Flags Discipline] in 'MstgToLlvm'.
  "minusWord32#" -> intBinop False BSub
  "notWord32#" -> intNot
  "uncheckedShiftL32#" -> intBinop False BShl
  "uncheckedShiftRL32#" -> intBinop False BLShr
  "plusInt32#" -> intBinop True BAdd
  "timesInt32#" -> intBinop True BMul
  "quotInt32#" -> intBinop True BSDiv
  "remInt32#" -> intBinop True BSRem
  "negateInt32#" -> intNegate
  "uncheckedIShiftL32#" -> intBinop True BShl
  "uncheckedIShiftRA32#" -> intBinop True BAShr
  "uncheckedIShiftRL32#" -> intBinop True BLShr
  "eqInt32#" -> intCmp True ICmpEq
  "neInt32#" -> intCmp True ICmpNe
  "gtInt32#" -> intCmp True ICmpSgt
  "geInt32#" -> intCmp True ICmpSge
  "ltInt32#" -> intCmp True ICmpSlt
  "leInt32#" -> intCmp True ICmpSle
  -- Narrow 'Int16#'/'Word16#' and 'Int8#'/'Word8#' fast-int families
  -- verified present in pinned GHC 9.14 the same way (W286): plain
  -- width-polymorphic binops on the i16\\/i8 lanes ('intBinop' unifies
  -- operand and result widths, so narrow results stay narrow).
  "plusInt16#" -> intBinop True BAdd
  "timesInt16#" -> intBinop True BMul
  "quotInt16#" -> intBinop True BSDiv
  "remInt16#" -> intBinop True BSRem
  "negateInt16#" -> intNegate
  "plusWord16#" -> intBinop False BAdd
  "minusWord16#" -> intBinop False BSub
  "timesWord16#" -> intBinop False BMul
  "andWord16#" -> intBinop False BAnd
  "orWord16#" -> intBinop False BOr
  "xorWord16#" -> intBinop False BXor
  "quotWord16#" -> intBinop False BUDiv
  "remWord16#" -> intBinop False BURem
  "notWord16#" -> intNot
  "plusInt8#" -> intBinop True BAdd
  "timesInt8#" -> intBinop True BMul
  "quotInt8#" -> intBinop True BSDiv
  "remInt8#" -> intBinop True BSRem
  "negateInt8#" -> intNegate
  "plusWord8#" -> intBinop False BAdd
  "timesWord8#" -> intBinop False BMul
  "andWord8#" -> intBinop False BAnd
  "orWord8#" -> intBinop False BOr
  "xorWord8#" -> intBinop False BXor
  "quotWord8#" -> intBinop False BUDiv
  "remWord8#" -> intBinop False BURem
  "notWord8#" -> intNot
  -- Checked machine-word shift spellings GHC 9.14 also emits
  -- ('shiftL#' for 'Int#', 'shiftRL#' for 'Word#'; verified present
  -- by name probe, W286): identical lanes to the unchecked spellings.
  "shiftL#" -> intBinop True BShl
  "shiftRL#" -> intBinop False BLShr
  -- 'Int64#' arithmetic (same two's-complement machine words as
  -- 'Int#'; signed division semantics, like 'Int#').
  "plusInt64#" -> intBinop True BAdd
  "subInt64#" -> intBinop True BSub
  "timesInt64#" -> intBinop True BMul
  "quotInt64#" -> intBinop True BSDiv
  "remInt64#" -> intBinop True BSRem
  "negateInt64#" -> intNegate
  -- 'Int64#' shift spellings GHC 9.14 emits for fixed-width shifts
  -- (See Note [Fixed-Width Word Arithmetic]): same lane as 'Int#'
  -- shifts with signed arithmetic-right semantics.
  "uncheckedIShiftL64#" -> intBinop True BShl
  "uncheckedIShiftRA64#" -> intBinop True BAShr
  "uncheckedIShiftRL64#" -> intBinop True BLShr
  -- 'Int64#' comparisons (signed, like 'Int#').
  "eqInt64#" -> intCmp True ICmpEq
  "neInt64#" -> intCmp True ICmpNe
  "gtInt64#" -> intCmp True ICmpSgt
  "geInt64#" -> intCmp True ICmpSge
  "ltInt64#" -> intCmp True ICmpSlt
  "leInt64#" -> intCmp True ICmpSle
  -- 'Char#' comparisons (unsigned codepoint order; identical to the
  -- signed order over the non-negative codepoint range).
  "eqChar#" -> intCmp False ICmpEq
  "neChar#" -> intCmp False ICmpNe
  "gtChar#" -> intCmp False ICmpUgt
  "geChar#" -> intCmp False ICmpUge
  "ltChar#" -> intCmp False ICmpUlt
  "leChar#" -> intCmp False ICmpUle
  -- Address comparisons and arithmetic (opaque pointers).
  "eqAddr#" -> addrCmp ICmpEq
  "neAddr#" -> addrCmp ICmpNe
  "gtAddr#" -> addrCmp ICmpUgt
  "geAddr#" -> addrCmp ICmpUge
  "ltAddr#" -> addrCmp ICmpUlt
  "leAddr#" -> addrCmp ICmpUle
  "plusAddr#" -> addrPlus
  "minusAddr#" -> addrMinus
  "addr2Int#" -> addr2Int
  "int2Addr#" -> int2Addr
  -- Int/word conversions (same width is a bitcast).
  "intToWord#" -> intCast CBitCast
  "wordToInt#" -> intCast CBitCast
  -- 64-bit fixed-width conversions (same-width bit identities on
  -- 64-bit targets, truncation/extension otherwise via 'intCast').
  "intToInt64#" -> intCast CBitCast
  "int64ToInt#" -> intCast CBitCast
  "wordToWord64#" -> intCast CBitCast
  "word64ToWord#" -> intCast CBitCast
  "int64ToWord64#" -> intCast CBitCast
  "word64ToInt64#" -> intCast CBitCast
  -- 64-bit cross-width conversions GHC emits for fixed-width
  -- interop (See Note [Canonical Numeric Conversion Completions]):
  -- same-width bit identities on 64-bit targets.
  "intToWord64#" -> intCast CBitCast
  "wordToInt64#" -> intCast CBitCast
  -- Same-width bit identities GHC emits for 'Int#'/'Word#' casts.
  "int2Word#" -> intCast CBitCast
  "word2Int#" -> intCast CBitCast
  "intToInt8#" -> intCast CTrunc
  "intToInt16#" -> intCast CTrunc
  "intToInt32#" -> intCast CTrunc
  "int8ToInt#" -> intCast CSExt
  "int16ToInt#" -> intCast CSExt
  "int32ToInt#" -> intCast CSExt
  "intToWord8#" -> intCast CTrunc
  "intToWord16#" -> intCast CTrunc
  "intToWord32#" -> intCast CTrunc
  "word8ToWord#" -> intCast CZExt
  "word16ToWord#" -> intCast CZExt
  "word32ToWord#" -> intCast CZExt
  -- Narrow 'Word#' to 'Int#' conversions (See Note [Canonical
  -- Numeric Conversion Completions]): zero-extension, the unsigned
  -- mirror of the sign-extending 'int8ToInt#' siblings above.
  "word8ToInt#" -> intCast CZExt
  "word16ToInt#" -> intCast CZExt
  "word32ToInt#" -> intCast CZExt
  "word64ToInt#" -> intCast CBitCast
  -- Narrow same-width bit identities and the narrow
  -- zero-extension GHC emits for fixed-width interop (See Note
  -- [Canonical Numeric Conversion Completions]).
  "int8ToWord8#" -> intCast CBitCast
  "int16ToWord16#" -> intCast CBitCast
  "int32ToWord32#" -> intCast CBitCast
  "word8ToWord16#" -> intCast CZExt
  "wordToWord8#" -> intCast CTrunc
  "wordToWord16#" -> intCast CTrunc
  "wordToWord32#" -> intCast CTrunc
  "narrow8Int#" -> narrowInt CSExt 8
  "narrow16Int#" -> narrowInt CSExt 16
  "narrow32Int#" -> narrowInt CSExt 32
  "narrow8Word#" -> narrowInt CZExt 8
  "narrow16Word#" -> narrowInt CZExt 16
  "narrow32Word#" -> narrowInt CZExt 32
  "chr#" -> intCast CTrunc
  "ord#" -> intCast CZExt
  -- Float arithmetic and conversions.
  "plusFloat#" -> floatBinop BFAdd
  "minusFloat#" -> floatBinop BFSub
  "timesFloat#" -> floatBinop BFMul
  "divideFloat#" -> floatBinop BFDiv
  "negateFloat#" -> floatNegate
  "eqFloat#" -> floatCmp FCmpOeq
  "neFloat#" -> floatCmp FCmpUne
  "gtFloat#" -> floatCmp FCmpOgt
  "geFloat#" -> floatCmp FCmpOge
  "ltFloat#" -> floatCmp FCmpOlt
  "leFloat#" -> floatCmp FCmpOle
  "intToFloat#" -> floatConvert CSIToFP
  "wordToFloat#" -> floatConvert CUIToFP
  "floatToInt#" -> intConvert CFPToSI
  "floatToWord#" -> intConvert CFPToUI
  "floatToDouble#" -> floatConvert CFPExt
  -- Pinned GHC 9.14 'Float#' conversions (See Note [Canonical Float
  -- Symbolic Primops]): 'int2Float#'/'word2Float#' widen with the
  -- matching signedness, 'float2Int#' truncates toward zero, and
  -- 'float2Double#' is an exact extension.
  "int2Float#" -> floatConvert CSIToFP
  "word2Float#" -> floatConvert CUIToFP
  "float2Int#" -> intConvert CFPToSI
  "float2Double#" -> floatConvert CFPExt
  -- Double arithmetic and conversions.
  "plusDouble#" -> floatBinop BFAdd
  "minusDouble#" -> floatBinop BFSub
  "timesDouble#" -> floatBinop BFMul
  "divideDouble#" -> floatBinop BFDiv
  "negateDouble#" -> floatNegate
  "eqDouble#" -> floatCmp FCmpOeq
  "neDouble#" -> floatCmp FCmpUne
  "gtDouble#" -> floatCmp FCmpOgt
  "geDouble#" -> floatCmp FCmpOge
  "ltDouble#" -> floatCmp FCmpOlt
  "leDouble#" -> floatCmp FCmpOle
  "intToDouble#" -> floatConvert CSIToFP
  "wordToDouble#" -> floatConvert CUIToFP
  "doubleToInt#" -> intConvert CFPToSI
  "doubleToWord#" -> intConvert CFPToUI
  "doubleToFloat#" -> floatConvert CFPTrunc
  -- 'Int64#' to and from 'Double#' numeric conversions (See Note
  -- [Canonical Numeric Conversion Completions]): exact numeric
  -- casts, truncating toward zero exactly like the 'double2Int#'
  -- sibling.
  "int64ToDouble#" -> floatConvert CSIToFP
  "doubleToInt64#" -> intConvert CFPToSI
  -- Float/double bit-pattern re-interpretations (See Note
  -- [Canonical Numeric Conversion Completions]): exact 'bitcast'
  -- lanes, never numeric conversions.
  "castFloatToWord32#" -> floatBitsToWord TyFloat 32
  "castWord32ToFloat#" -> wordBitsToFloat TyFloat 32
  "castDoubleToWord64#" -> floatBitsToWord TyDouble 64
  "castWord64ToDouble#" -> wordBitsToFloat TyDouble 64
  -- Exact mantissa/exponent decomposition (See Note [IEEE Decode
  -- Lowering]).
  "decodeDouble_Int64#" -> decodeIeee TyDouble 64 52 1075
  "decodeFloat_Int#" -> decodeIeee TyFloat 32 23 150
  -- Exact mantissa/exponent encoding (See Note [IEEE Encode
  -- Lowering]).
  "encodeDouble#" -> encodeIeee TyDouble "llvm.ldexp.f64"
  "encodeDouble_Int64#" -> encodeIeee TyDouble "llvm.ldexp.f64"
  "encodeFloat#" -> encodeIeee TyFloat "llvm.ldexp.f32"
  -- Pinned GHC 9.14 'Double#' symbolic spellings (See Note
  -- [Canonical Float Symbolic Primops]): IEEE-754 arithmetic,
  -- ordered comparisons and conversions. The wordish 'plusDouble#'
  -- family above is retained for legacy MSTG documents only: real
  -- GHC 9.14 STG never emits it.
  "+##" -> floatBinop BFAdd
  "-##" -> floatBinop BFSub
  "*##" -> floatBinop BFMul
  "/##" -> floatBinop BFDiv
  "==##" -> floatCmp FCmpOeq
  "/=##" -> floatCmp FCmpUne
  "<##" -> floatCmp FCmpOlt
  "<=##" -> floatCmp FCmpOle
  ">##" -> floatCmp FCmpOgt
  ">=##" -> floatCmp FCmpOge
  "int2Double#" -> floatConvert CSIToFP
  "word2Double#" -> floatConvert CUIToFP
  "double2Int#" -> intConvert CFPToSI
  "double2Float#" -> floatConvert CFPTrunc
  -- Transcendental 'Double#'/'Float#' primops (see Note [Canonical
  -- Float Symbolic Primops]): exact LLVM intrinsics where they exist,
  -- like-named C library calls otherwise. Never approximated.
  "sqrtDouble#" -> floatIntrinsic "llvm.sqrt.f64" TyDouble
  "sinDouble#" -> floatIntrinsic "llvm.sin.f64" TyDouble
  "cosDouble#" -> floatIntrinsic "llvm.cos.f64" TyDouble
  "expDouble#" -> floatIntrinsic "llvm.exp.f64" TyDouble
  "logDouble#" -> floatIntrinsic "llvm.log.f64" TyDouble
  "fabsDouble#" -> floatIntrinsic "llvm.fabs.f64" TyDouble
  "sqrtFloat#" -> floatIntrinsic "llvm.sqrt.f32" TyFloat
  "sinFloat#" -> floatIntrinsic "llvm.sin.f32" TyFloat
  "cosFloat#" -> floatIntrinsic "llvm.cos.f32" TyFloat
  "expFloat#" -> floatIntrinsic "llvm.exp.f32" TyFloat
  "logFloat#" -> floatIntrinsic "llvm.log.f32" TyFloat
  "fabsFloat#" -> floatIntrinsic "llvm.fabs.f32" TyFloat
  "**##" -> floatPowIntrinsic "llvm.pow.f64" TyDouble
  "powerFloat#" -> floatPowIntrinsic "llvm.pow.f32" TyFloat
  -- Fused multiply-add family (See Note [Fused Multiply-Add Lowering]).
  "fmaddDouble#" -> floatFma False False "llvm.fma.f64" TyDouble
  "fmsubDouble#" -> floatFma False True "llvm.fma.f64" TyDouble
  "fnmaddDouble#" -> floatFma True False "llvm.fma.f64" TyDouble
  "fnmsubDouble#" -> floatFma True True "llvm.fma.f64" TyDouble
  "fmaddFloat#" -> floatFma False False "llvm.fma.f32" TyFloat
  "fmsubFloat#" -> floatFma False True "llvm.fma.f32" TyFloat
  "fnmaddFloat#" -> floatFma True False "llvm.fma.f32" TyFloat
  "fnmsubFloat#" -> floatFma True True "llvm.fma.f32" TyFloat
  "tanDouble#" -> libmCall "tan" TyDouble
  "asinDouble#" -> libmCall "asin" TyDouble
  "acosDouble#" -> libmCall "acos" TyDouble
  "atanDouble#" -> libmCall "atan" TyDouble
  "sinhDouble#" -> libmCall "sinh" TyDouble
  "coshDouble#" -> libmCall "cosh" TyDouble
  "tanhDouble#" -> libmCall "tanh" TyDouble
  "asinhDouble#" -> libmCall "asinh" TyDouble
  "acoshDouble#" -> libmCall "acosh" TyDouble
  "atanhDouble#" -> libmCall "atanh" TyDouble
  "expm1Double#" -> libmCall "expm1" TyDouble
  "log1pDouble#" -> libmCall "log1p" TyDouble
  "tanFloat#" -> libmCall "tanf" TyFloat
  "asinFloat#" -> libmCall "asinf" TyFloat
  "acosFloat#" -> libmCall "acosf" TyFloat
  "atanFloat#" -> libmCall "atanf" TyFloat
  "sinhFloat#" -> libmCall "sinhf" TyFloat
  "coshFloat#" -> libmCall "coshf" TyFloat
  "tanhFloat#" -> libmCall "tanhf" TyFloat
  "asinhFloat#" -> libmCall "asinhf" TyFloat
  "acoshFloat#" -> libmCall "acoshf" TyFloat
  "atanhFloat#" -> libmCall "atanhf" TyFloat
  "expm1Float#" -> libmCall "expm1f" TyFloat
  "log1pFloat#" -> libmCall "log1pf" TyFloat
  -- Multi-value and special primops.
  "quotRemInt#" -> quotRemPrim
  "quotRemWord#" -> quotRemWordPrim
  "tagToEnum#" -> tagToEnum
  "dataToTag#" -> dataToTag
  "dataToTagSmall#" -> dataToTag
  "dataToTagLarge#" -> dataToTag
  "reallyUnsafePtrEquality#" -> ptrEq
  "touch#" -> touch
  "makeStablePtr#" -> makeStablePtr
  "deRefStablePtr#" -> deRefStablePtr
  "mkWeak#" -> mkWeakPrim
  "deRefWeak#" -> deRefWeakPrim
  "atomicSwapMutVar#" -> atomicSwapMutVar
  "finalizeWeak#" -> finalizeWeak
  "seq#" -> seqPrim
  "raise#" -> raisePrim
  "raiseIO#" -> raisePrim
  "throw#" -> raisePrim
  -- Pinned buffers: 'calloc'-backed word arrays; freezing is identity
  -- (same pointer, no copy). Indices are word offsets.
  "newByteArray#" -> newByteArray
  "readWordArray#" -> readWordLane
  "writeWordArray#" -> writeWordLane
  "indexWordArray#" -> indexWordLane
  -- Word-sized signed and address lanes over the same 'bufSlot'
  -- (see Note [Byte-Array Bulk Operations]): 'Int#' elements ride
  -- the word lane exactly like 'Word#', 'Addr#' elements ride the
  -- pointer lane with no integer laundering.
  "readIntArray#" -> readWordLane
  "writeIntArray#" -> writeWordLane
  "indexIntArray#" -> indexWordLane
  "readAddrArray#" -> readAddrArray
  "writeAddrArray#" -> writeAddrArray
  "indexAddrArray#" -> indexAddrArray
  -- Fixed-width 64-bit lanes over the same 'bufSlot' (see Note
  -- [Byte-Array Sizes and Typed Element Lanes]): 'Int64#'/'Word64#'
  -- elements ride the word lane exactly like 'Word#'.
  "readInt64Array#" -> readWordLane
  "writeInt64Array#" -> writeWordLane
  "indexInt64Array#" -> indexWordLane
  "readWord64Array#" -> readWordLane
  "writeWord64Array#" -> writeWordLane
  "indexWord64Array#" -> indexWordLane
  -- Byte lane, char lane and narrow lanes (see Notes [Byte-Array
  -- Bulk Operations] and [Byte-Array Sizes and Typed Element
  -- Lanes]): one shared byte lane ('Word8#', 'Int8#', 'Char#')
  -- and one shared narrow family ('Int16# '/'Word16#',
  -- 'Int32# '/'Word32#').
  "indexWord8Array#" -> indexByteLane
  "indexByteArray#" -> indexByteLane
  "readWord8Array#" -> readByteLane
  "writeWord8Array#" -> writeByteLane
  "indexInt8Array#" -> indexByteLane
  "readInt8Array#" -> readByteLane
  "writeInt8Array#" -> writeByteLane
  "indexCharArray#" -> indexByteLane
  "readCharArray#" -> readByteLane
  "writeCharArray#" -> writeByteLane
  "indexInt16Array#" -> indexNarrow16
  "readInt16Array#" -> readNarrow16
  "writeInt16Array#" -> writeNarrow16
  "indexWord16Array#" -> indexNarrow16
  "readWord16Array#" -> readNarrow16
  "writeWord16Array#" -> writeNarrow16
  "indexInt32Array#" -> indexNarrow32
  "readInt32Array#" -> readNarrow32
  "writeInt32Array#" -> writeNarrow32
  "indexWord32Array#" -> indexNarrow32
  "readWord32Array#" -> readNarrow32
  "writeWord32Array#" -> writeNarrow32
  -- Float and double lanes (see Note [Byte-Array Sizes and Typed
  -- Element Lanes]): bits preserved exactly, no numeric conversion.
  "indexFloatArray#" -> indexFloatArray
  "readFloatArray#" -> readFloatArray
  "writeFloatArray#" -> writeFloatArray
  "indexDoubleArray#" -> indexDoubleArray
  "readDoubleArray#" -> readDoubleArray
  "writeDoubleArray#" -> writeDoubleArray
  -- Sizes (See Note [Byte-Array Sizes and Typed Element Lanes]):
  -- exact byte counts, copying resize, restamping shrink.
  "sizeofByteArray#" -> sizeOfByteArray
  "sizeofMutableByteArray#" -> sizeOfByteArray
  "getSizeofMutableByteArray#" -> getSizeOfMutableByteArray
  "resizeMutableByteArray#" -> resizeMutableByteArray
  "shrinkMutableByteArray#" -> shrinkMutableByteArray
  -- Raw-address byte lane (See Note [Address Byte Lane]).
  "indexWord8OffAddr#" -> indexWord8OffAddr
  "readWord8OffAddr#" -> readWord8OffAddr
  "writeWord8OffAddr#" -> writeWord8OffAddr
  "copyByteArray#" -> copyByteArray
  "copyMutableByteArray#" -> copyMutableByteArray
  "copyAddrToByteArray#" -> copyAddrToByteArray
  "copyAddrToAddrNonOverlapping#" -> copyAddrToAddr
  "compareByteArrays#" -> compareByteArrays
  "setByteArray#" -> setByteArray
  "unsafeFreezeByteArray#" -> freezeByteArray
  -- Boxed arrays (See Note [W275 Boxed Array and Explicit Handler
  -- Frames] in 'MstgToLlvm'): word 0 holds the element count,
  -- elements are lifted pointers at word slots @1..n@.
  "newArray#" -> newArray
  "readArray#" -> readArray
  "writeArray#" -> writeArray
  "indexArray#" -> indexArray
  "sizeofArray#" -> sizeOfArray
  "sizeofMutableArray#" -> sizeOfArray
  "getSizeofMutableArray#" -> getSizeOfMutableArray
  "unsafeFreezeArray#" -> freezeArray
  -- Mutable cells: one 'mstg.alloc' slot holding one value at its
  -- natural type (pointers stay pointers, no laundering).
  "newMutVar#" -> newMutVar
  "readMutVar#" -> readMutVar
  "writeMutVar#" -> writeMutVar
  -- 'MVar#' synchronization cells (See Note [MVar Cells]): a
  -- full/empty flag plus one value slot, lowered inline with the
  -- same single-threaded semantics the canonical benchmarks observe.
  "newMVar#" -> newMVar
  "newEmptyMVar#" -> newEmptyMVar
  "takeMVar#" -> takeMVar
  "putMVar#" -> putMVar
  "readMVar#" -> readMVar
  "tryTakeMVar#" -> tryTakeMVar
  "tryPutMVar#" -> tryPutMVar
  "sameMVar#" -> sameMVar
  -- Atomic array words (see Note [Atomic Array Words]). 'fork#'
  -- spawns through raw references (see 'forkRaw'), never through
  -- lowered values.
  "casIntArray#" -> casIntArray
  -- Fixed-width compare-and-swap lanes (See Note [Sub-Word Array CAS]).
  "casInt8Array#" -> casNarrowArray 8
  "casInt16Array#" -> casNarrowArray 16
  "casInt32Array#" -> casNarrowArray 32
  "casInt64Array#" -> casNarrowArray 64
  "fetchAddIntArray#" -> fetchAddIntArray
  "fetchSubIntArray#" -> fetchSubIntArray
  "fetchOrIntArray#" -> fetchOrIntArray
  "fetchAndIntArray#" -> fetchAndIntArray
  "fetchXorIntArray#" -> fetchXorIntArray
  "fetchNandIntArray#" -> fetchNandIntArray
  "atomicReadIntArray#" -> atomicReadIntArray
  "atomicWriteIntArray#" -> atomicWriteIntArray
  -- Full-word address atomics (See Note [Atomic Address Words]).
  "atomicReadWordAddr#" -> atomicReadWordAddr
  "atomicWriteWordAddr#" -> atomicWriteWordAddr
  "atomicCasWordAddr#" -> atomicCasWordAddr
  "atomicExchangeWordAddr#" -> atomicExchangeWordAddr
  "fetchAddWordAddr#" -> fetchAddWordAddr
  "fetchSubWordAddr#" -> fetchSubWordAddr
  "fetchAndWordAddr#" -> fetchAndWordAddr
  "fetchNandWordAddr#" -> fetchNandWordAddr
  "fetchOrWordAddr#" -> fetchOrWordAddr
  "fetchXorWordAddr#" -> fetchXorWordAddr
  -- Pinned buffers and their payload base (see Note [Pinned Byte
  -- Arrays]).
  "newPinnedByteArray#" -> newPinnedByteArray
  "mutableByteArrayContents#" -> mutableByteArrayContents
  "byteArrayContents#" -> mutableByteArrayContents
  -- 'TVar#' cells (See Note [TVar Cells]): one 'mstg.alloc' slot at
  -- the value's natural type, mirroring 'MutVar#' exactly; the STM
  -- and IO tokens are operationally null. 'sameTVar#' compares two
  -- cells by identity (see Note [STM Transactions Run Inline]).
  "newTVar#" -> newTVar
  "readTVar#" -> readTVar
  "readTVarIO#" -> readTVar
  "writeTVar#" -> writeTVar
  "sameTVar#" -> sameTVar
  -- 'yield#' (See Note [Scheduler Yield]): a real @sched_yield@
  -- timeslice yield on the erased state token.
  "yield#" -> yieldPrim
  -- 'delay#' (See Note [W279 RTS Concurrency and Weak/Stable
  -- Hooks]): a @nanosleep@ for the microsecond count.
  "delay#" -> delayPrim
  -- 'noDuplicate#' on an erased state token is the identity sequencing.
  "noDuplicate#" -> noDuplicate
  -- Explicit-endian byte swaps (ADR 0033 big-endian audit): the
  -- byte-reversed value of an N-bit word, lowered to the matching
  -- @llvm.bswap.iN@ intrinsic. Endian-explicit by construction: on
  -- little-endian targets this compiles to a byte reverse, on
  -- big-endian @s390x@ to a field-preserving swap, never to a
  -- byte-lane assumption.
  "byteSwap16#" -> byteSwap 16
  "byteSwap32#" -> byteSwap 32
  "byteSwap64#" -> byteSwap 64
  -- 'byteSwap#' is the width-implied alias GHC emits for 64-bit lane
  -- swaps (same Note): identical 64-bit reversal, never a guess.
  "byteSwap#" -> byteSwap 64
  -- Bit reversal (same Note): the mirrored bit order of an N-bit
  -- word, lowered to the matching @llvm.bitreverse.iN@ intrinsic.
  -- Narrow widths reverse the low @w@ bits of the machine word,
  -- exactly like GHC's 'bitReverse8/16/32#' primops.
  "bitReverse#" -> bitReverse 64
  "bitReverse8#" -> bitReverse 8
  "bitReverse16#" -> bitReverse 16
  "bitReverse32#" -> bitReverse 32
  "bitReverse64#" -> bitReverse 64
  -- Population count (see Note [Canonical Bit-Manipulation
  -- Lowering]): exact bit counts, narrow widths counting the low
  -- @w@ bits of the machine word. The 64-bit spellings below also
  -- cover the raw 'popCnt64#'/'clz64#'/'ctz64#' primops GHC emits for
  -- the inlined direct bit-count paths.
  "popCnt#" -> popCount 64
  "popCnt8#" -> popCount 8
  "popCnt16#" -> popCount 16
  "popCnt32#" -> popCount 32
  "popCnt64#" -> popCount 64
  -- Leading/trailing zeros (same Note): defined on zero (the full
  -- width), matching GHC exactly.
  "clz#" -> leadZero 64
  "clz8#" -> leadZero 8
  "clz16#" -> leadZero 16
  "clz32#" -> leadZero 32
  "clz64#" -> leadZero 64
  "ctz#" -> trailZero 64
  "ctz8#" -> trailZero 8
  "ctz16#" -> trailZero 16
  "ctz32#" -> trailZero 32
  "ctz64#" -> trailZero 64
  -- Multi-word carry arithmetic (see Note [Canonical Carry
  -- Lowering]): exact high words and 0/1 carry flags.
  "plusWord2#" -> carryPrim "llvm.uadd.with.overflow.i64" True
  "addWordC#" -> carryPrim "llvm.uadd.with.overflow.i64" False
  "subWordC#" -> carryPrim "llvm.usub.with.overflow.i64" False
  "timesWord2#" -> wideMul
  "addIntC#" -> carryPrim "llvm.sadd.with.overflow.i64" False
  "subIntC#" -> carryPrim "llvm.ssub.with.overflow.i64" False
  _ ->
    lowerFail
      ("MstgToLlvmBitcode: unsupported primop: " ++ name)
  where
    -- Carry primops lower through the canonical with-overflow
    -- intrinsics (See Note [Canonical Carry Lowering] and
    -- 'carryPrim' below): exact high words and 0/1 carry flags,
    -- verified against the pinned native oracle.
    intBinop signed op = case args of
      [a, b] -> do
        -- See Note [Fast Integer Flags Discipline] in 'MstgToLlvm':
        -- overflow flags come from the total policy table, never a
        -- per-arm guess; unknown spellings refuse here.
        flags <- case intPrimopFlags name of
          Just fs -> pure fs
          Nothing -> lowerFail
            ("MstgToLlvmBitcode: no fast-int flag policy for primop: " ++ name)
        (x, y, t) <- ints2 signed a b
        ret <- oneRet rets name
        coercedT <- unifyInt t ret
        x' <- coerceTo (x, t) coercedT
        y' <- coerceTo (y, t) coercedT
        val <- emitV (IBinop op flags coercedT x' y')
        out <- coerceTo (val, coercedT) ret
        pure (out, ret)
      _ -> lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 2 args")
    intNegate = case args of
      [a] -> do
        ret <- oneRet rets name
        x <- coerceTo a ret
        val <- emitV (IBinop BSub [] ret (intConst ret 0) x)
        pure (val, ret)
      _ -> lowerFail "MstgToLlvmBitcode: negateInt# needs 1 arg"
    intNot = case args of
      [a] -> do
        ret <- oneRet rets name
        x <- coerceTo a ret
        val <- emitV (IBinop BXor [] ret x (intConst ret (-1)))
        pure (val, ret)
      _ -> lowerFail "MstgToLlvmBitcode: not# needs 1 arg"
    intCmp signed pred' = case args of
      [a, b] -> do
        (x, y, t) <- ints2 signed a b
        ret <- oneRet rets name
        cmp <- emitV (ICmp pred' t x y)
        out <- coerceTo (cmp, i1) ret
        pure (out, ret)
      _ -> lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 2 args")
    addrCmp pred' = case args of
      [a, b] -> do
        ret <- oneRet rets name
        x <- coerceTo a TyPtr
        y <- coerceTo b TyPtr
        cmp <- emitV (ICmp pred' TyPtr x y)
        out <- coerceTo (cmp, i1) ret
        pure (out, ret)
      _ -> lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 2 args")
    addrPlus = case args of
      [a, b] -> do
        ret <- oneRet rets name
        base <- coerceTo a TyPtr
        off <- coerceI64 b
        val <- emitV (IGetElementPtr True (TyInt 8) base [off])
        out <- coerceTo (val, TyPtr) ret
        pure (out, ret)
      _ -> lowerFail "MstgToLlvmBitcode: plusAddr# needs 2 args"
    addrMinus = case args of
      [a, b] -> do
        ret <- oneRet rets name
        base <- coerceTo a TyPtr
        off <- coerceTo b TyPtr
        -- See Note [Address Escape Lowering]: the difference is
        -- computed by the outlined 'mstg.minusAddr' helper, so no
        -- 'CPtrToInt' appears inline here.
        ensureHelper "mstg.minusAddr" emitMinusAddrHelp
        let ty = TyFun i64 [TyPtr, TyPtr] False
        val <- emitV (ICall TailNone CCFast ty (ValGlobal "mstg.minusAddr") [base, off] [])
        out <- coerceTo (val, i64) ret
        pure (out, ret)
      _ -> lowerFail "MstgToLlvmBitcode: minusAddr# needs 2 args"
    addr2Int = case args of
      [a] -> do
        ret <- oneRet rets name
        -- See Note [Address Escape Lowering].
        ensureHelper "mstg.addr2Int" emitAddr2IntHelp
        ptr <- coerceTo a TyPtr
        let ty = TyFun i64 [TyPtr] False
        val <- emitV (ICall TailNone CCFast ty (ValGlobal "mstg.addr2Int") [ptr] [])
        out <- coerceTo (val, i64) ret
        pure (out, ret)
      _ -> lowerFail "MstgToLlvmBitcode: addr2Int# needs 1 arg"
    int2Addr = case args of
      [x] -> do
        ret <- oneRet rets name
        -- See Note [Address Escape Lowering].
        ensureHelper "mstg.int2Addr" emitInt2AddrHelp
        iv <- coerceI64 x
        let ty = TyFun TyPtr [i64] False
        val <- emitV (ICall TailNone CCFast ty (ValGlobal "mstg.int2Addr") [iv] [])
        out <- coerceTo (val, TyPtr) ret
        pure (out, ret)
      _ -> lowerFail "MstgToLlvmBitcode: int2Addr# needs 1 arg"
    intCast op = case args of
      [(v, t)] -> do
        ret <- oneRet rets name
        -- Same-width casts are the identity: LLVM rejects e.g.
        -- @zext i64 to i64@, and on 64-bit targets a 'Char#' already
        -- rides the 'i64' lane, so 'ord#' is a no-op (see Note
        -- [Canonical Bit-Manipulation Lowering]).
        out <- if t == ret then pure v else emitV (ICast op v ret)
        pure (out, ret)
      _ -> lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 1 arg")
    narrowInt ext w = case args of
      [a] -> do
        ret <- oneRet rets name
        let narrow = TyInt w
        t <- emitV (ICast CTrunc (fst a) narrow)
        out <- emitV (ICast ext t ret)
        pure (out, ret)
      _ -> lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 1 arg")
    byteSwap w = case args of
      [a] -> do
        ret <- oneRet rets name
        let narrow = TyInt w
        x <- coerceTo a narrow
        noteBswap w
        let bswapTy = TyFun narrow [narrow] False
        swapped <-
          emitV
            (ICall TailNone CCC bswapTy
              (ValGlobal ("llvm.bswap.i" ++ show w)) [x] [])
        out <- coerceTo (swapped, narrow) ret
        pure (out, ret)
      _ -> lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 1 arg")
    -- See Note [Canonical Bit-Manipulation Lowering]:
    -- @llvm.bitreverse.iN@ mirrors the @w@-wide lane exactly
    -- (narrow widths reverse the low bits of the machine word,
    -- matching the @bitReverseW#@ primops).
    bitReverse w = case args of
      [a] -> do
        ret <- oneRet rets name
        let narrow = TyInt w
        x <- coerceTo a narrow
        let intrin = "llvm.bitreverse.i" ++ show w
        noteBitIntrin intrin
        mirrored <-
          emitV
            (ICall TailNone CCC (TyFun narrow [narrow] False)
              (ValGlobal intrin) [x] [])
        out <- coerceTo (mirrored, narrow) ret
        pure (out, ret)
      _ -> lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 1 arg")
    -- See Note [Canonical Bit-Manipulation Lowering]: @llvm.ctpop@
    -- counts the @w@-wide lanes exactly (narrow widths count the low
    -- bits of the machine word, matching the @popCntW#@ primops).
    popCount w = case args of
      [a] -> do
        ret <- oneRet rets name
        let narrow = TyInt w
        x <- coerceTo a narrow
        let intrin = "llvm.ctpop.i" ++ show w
        noteBitIntrin intrin
        counted <-
          emitV
            (ICall TailNone CCC (TyFun narrow [narrow] False)
              (ValGlobal intrin) [x] [])
        out <- coerceTo (counted, narrow) ret
        pure (out, ret)
      _ -> lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 1 arg")
    -- See Note [Canonical Bit-Manipulation Lowering]: @llvm.ctlz@ /
    -- @llvm.cttz@ with @is_zero_undef = false@, so zero maps to the
    -- full width exactly like the @clzW#@ / @ctzW#@ primops.
    countZero intrin w = case args of
      [a] -> do
        ret <- oneRet rets name
        let narrow = TyInt w
        x <- coerceTo a narrow
        noteBitIntrin intrin
        counted <-
          emitV
            (ICall TailNone CCC (TyFun narrow [narrow, i1] False)
              (ValGlobal intrin) [x, intConst i1 0] [])
        out <- coerceTo (counted, narrow) ret
        pure (out, ret)
      _ -> lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 1 arg")
    leadZero w = countZero ("llvm.ctlz.i" ++ show w) w
    trailZero w = countZero ("llvm.cttz.i" ++ show w) w
    -- See Note [Canonical Carry Lowering]: the @with.overflow@
    -- pair carries @(result, i1-flag)@; the flag zero-extends to the
    -- exact high word / 0-or-1 carry the primop specifies. The
    -- struct order is per-primop: 'plusWord2#' packs @(high, low)@,
    -- while 'addWordC#'/'subWordC#'/'addIntC#'/'subIntC#' pack
    -- @(result, carry)@.
    carryPrim intrin highFirst = case args of
      [a, b] -> case rets of
        [tFirst, tSecond] -> do
          -- The carry primops are 64-bit only (@Word#@/@Int#@); the
          -- intrinsic declaration is fixed at @i64@, so coerce
          -- explicitly rather than trusting the incoming width.
          u <- coerceTo a i64
          v <- coerceTo b i64
          noteBitIntrin intrin
          pair <-
            emitV
              (ICall TailNone CCC
                (TyFun (TyStruct False [i64, TyInt 1]) [i64, i64] False)
                (ValGlobal intrin) [u, v] [])
          res <- emitV (IExtractValue pair [0])
          ov <- emitV (IExtractValue pair [1])
          carry <- emitV (ICast CZExt ov i64)
          let tRes = if highFirst then tSecond else tFirst
              tCarry = if highFirst then tFirst else tSecond
          res' <- coerceTo (res, i64) tRes
          carry' <- coerceTo (carry, i64) tCarry
          let ordered = if highFirst
                        then [(carry', tFirst), (res', tSecond)]
                        else [(res', tFirst), (carry', tSecond)]
          buildStruct rets ordered
        _ -> lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 2 results")
      _ -> lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 2 args")
    -- See Note [Canonical Carry Lowering]: the unsigned 64x64->128
    -- multiply zero-extends both lanes to @i128@ (unsigned widening:
    -- 'coerceTo' would sign-extend a high-bit lane and corrupt the
    -- high word), multiplies once, then splits @(low, high)@ by
    -- truncation and a 64-bit logical shift. No heap allocation on
    -- the wide-multiply path: five scalar instructions lowering
    -- straight through the bitcode writer. Result order is
    -- per-primop: 'timesWord2#' packs @(high, low)@.
    wideMul = case args of
      [a, b] -> case rets of
        [tHigh, tLow] -> do
          x <- coerceI64 a
          y <- coerceI64 b
          xw <- emitV (ICast CZExt x i128)
          yw <- emitV (ICast CZExt y i128)
          prod <- emitV (IBinop BMul [] i128 xw yw)
          lo64 <- emitV (ICast CTrunc prod i64)
          hiWide <- emitV (IBinop BLShr [] i128 prod (intConst i128 64))
          hi64 <- emitV (ICast CTrunc hiWide i64)
          lo' <- coerceTo (lo64, i64) tLow
          hi' <- coerceTo (hi64, i64) tHigh
          buildStruct rets [(hi', tHigh), (lo', tLow)]
        _ -> lowerFail "MstgToLlvmBitcode: timesWord2# needs 2 results"
      _ -> lowerFail "MstgToLlvmBitcode: timesWord2# needs 2 args"
    floatBinop op = case args of
      [a, b] -> do
        ret <- oneRet rets name
        x <- coerceTo a ret
        y <- coerceTo b ret
        val <- emitV (IBinop op [] ret x y)
        pure (val, ret)
      _ -> lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 2 args")
    floatNegate = case args of
      [a] -> do
        ret <- oneRet rets name
        x <- coerceTo a ret
        val <- emitV (IFNeg ret x)
        pure (val, ret)
      _ -> lowerFail ("MstgToLlvmBitcode: negate needs 1 arg")
    floatCmp pred' = case args of
      [a, b] -> do
        ret <- oneRet rets name
        x <- coerceTo a (floatTyOf ret a)
        y <- coerceTo b (floatTyOf ret a)
        cmp <- emitV (FCmp pred' (floatTyOf ret a) x y)
        out <- coerceTo (cmp, i1) ret
        pure (out, ret)
      _ -> lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 2 args")
    floatConvert op = case args of
      [a] -> do
        ret <- oneRet rets name
        out <- emitV (ICast op (fst a) ret)
        pure (out, ret)
      _ -> lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 1 arg")
    intConvert op = floatConvert op
    -- Exact float/double bit-pattern lanes (See Note [Canonical
    -- Numeric Conversion Completions]): 'bitcast' between the
    -- float/double lane and the same-width integer lane, coercing
    -- both ends through 'coerceTo' exactly like 'byteSwap' so
    -- drifted lanes convert instead of refusing.
    floatBitsToWord floatTy w = case args of
      [a] -> do
        ret <- oneRet rets name
        let narrow = TyInt w
        x <- coerceTo a floatTy
        bits <- emitV (ICast CBitCast x narrow)
        out <- coerceTo (bits, narrow) ret
        pure (out, ret)
      _ -> lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 1 arg")
    wordBitsToFloat floatTy w = case args of
      [a] -> do
        ret <- oneRet rets name
        let narrow = TyInt w
        x <- coerceTo a narrow
        f <- emitV (ICast CBitCast x floatTy)
        out <- coerceTo (f, floatTy) ret
        pure (out, ret)
      _ -> lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 1 arg")
    -- See Note [IEEE Encode Lowering].
    encodeIeee floatTy intrin = case (args, rets) of
      ([m, e], _) -> do
        ret <- oneRet rets name
        mm <- coerceTo m i64
        ee <- coerceTo e i64
        isNeg <- emitV (ICmp ICmpSlt i64 mm (intConst i64 0))
        negM <- emitV (IBinop BSub [] i64 (intConst i64 0) mm)
        ab <- emitV (ISelect i64 isNeg negM mm)
        d <- emitV (ICast CSIToFP ab floatTy)
        eTr <- emitV (ICast CTrunc ee i32)
        hi <- emitV (ICmp ICmpSgt i64 ee (intConst i64 2147483647))
        lo <- emitV (ICmp ICmpSlt i64 ee (intConst i64 (-2147483648)))
        eHi <- emitV (ISelect i32 hi (intConst i32 2147483647) eTr)
        e32 <- emitV (ISelect i32 lo (intConst i32 (-2147483648)) eHi)
        noteBitIntrin intrin
        scaled <- emitV (ICall TailNone CCC (TyFun floatTy [floatTy, i32] False)
          (ValGlobal intrin) [d, e32] [])
        neg <- emitV (IFNeg floatTy scaled)
        res <- emitV (ISelect floatTy isNeg neg scaled)
        out <- coerceTo (res, floatTy) ret
        pure (out, ret)
      _ -> lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 2 args and 1 result")
    -- See Note [IEEE Decode Lowering].
    decodeIeee floatTy w fracBits bias = case (args, rets) of
      ([a], [tm, te]) -> do
        let t = TyInt w
            c = intConst t
        x <- coerceTo a floatTy
        bits <- emitV (ICast CBitCast x t)
        frac <- emitV (IBinop BAnd [] t bits (c (2 ^ fracBits - 1)))
        sh <- emitV (IBinop BLShr [] t bits (c fracBits))
        e <- emitV (IBinop BAnd [] t sh (c (2 ^ (toInteger w - 1 - fracBits) - 1)))
        isNeg <- emitV (ICmp ICmpSlt t bits (c 0))
        isDen <- emitV (ICmp ICmpEq t e (c 0))
        let narrow = TyFun t [t, i1] False
            intrin = "llvm.ctlz.i" ++ show w
        noteBitIntrin intrin
        lz <- emitV (ICall TailNone CCC narrow (ValGlobal intrin) [frac, intConst i1 0] [])
        shift <- emitV (IBinop BSub [] t lz (c (toInteger w - fracBits - 1)))
        fracN <- emitV (IBinop BShl [] t frac shift)
        expDen <- emitV (IBinop BSub [] t (c (1 - bias)) shift)
        hidden <- emitV (IBinop BOr [] t frac (c (2 ^ fracBits)))
        expNorm <- emitV (IBinop BSub [] t e (c bias))
        mant0 <- emitV (ISelect t isDen fracN hidden)
        exp0 <- emitV (ISelect t isDen expDen expNorm)
        shl1 <- emitV (IBinop BShl [] t bits (c 1))
        isZero <- emitV (ICmp ICmpEq t shl1 (c 0))
        expo <- emitV (ISelect t isZero (c 0) exp0)
        negM <- emitV (IBinop BSub [] t (c 0) mant0)
        mant <- emitV (ISelect t isNeg negM mant0)
        m64 <- widen mant t
        e64 <- widen expo t
        m' <- coerceTo (m64, i64) tm
        e' <- coerceTo (e64, i64) te
        buildStruct rets [(m', tm), (e', te)]
      _ -> lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 1 arg and 2 results")
    -- Sign-extend a narrow lane to 'i64' (identity when already 64).
    widen v t
      | t == i64 = pure v
      | otherwise = emitV (ICast CSExt v i64)
    -- Shared exact float cores (see Note [Canonical Float Symbolic
    -- Primops]): thin wrappers over the top-level
    -- 'floatIntrinsicCore', 'floatPowCore' and 'libmCore' shared
    -- with the boxed wrappers.
    floatIntrinsic intrin wantTy =
      floatIntrinsicCore name intrin wantTy args rets
    floatPowIntrinsic intrin wantTy =
      floatPowCore name intrin wantTy args rets
    libmCall label wantTy = libmCore name label wantTy args rets
    floatFma negProd negAddend intrin wantTy =
      floatFmaCore name negProd negAddend intrin wantTy args rets
    quotRemPrim = case args of
      [a, b] -> case rets of
        [tq, tr] -> do
          (u, v, t) <- ints2 True a b
          q <- emitV (IBinop BSDiv [] t u v)
          r <- emitV (IBinop BSRem [] t u v)
          q' <- coerceTo (q, t) tq
          r' <- coerceTo (r, t) tr
          buildStruct rets [(q', tq), (r', tr)]
        _ -> lowerFail "MstgToLlvmBitcode: quotRemInt# needs 2 results"
      _ -> lowerFail "MstgToLlvmBitcode: quotRemInt# needs 2 args"
    quotRemWordPrim = case args of
      [a, b] -> case rets of
        [tq, tr] -> do
          (u, v, t) <- ints2 False a b
          q <- emitV (IBinop BUDiv [] t u v)
          r <- emitV (IBinop BURem [] t u v)
          q' <- coerceTo (q, t) tq
          r' <- coerceTo (r, t) tr
          buildStruct rets [(q', tq), (r', tr)]
        _ -> lowerFail "MstgToLlvmBitcode: quotRemWord# needs 2 results"
      _ -> lowerFail "MstgToLlvmBitcode: quotRemWord# needs 2 args"
    -- Note [tagToEnum 1-based data tags]
    -- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    -- 'tagToEnum#' takes a 0-based 'Int#' ('0#' is the first
    -- constructor, matching 'dataToTag#'), but constructor tags in
    -- this backend are GHC 1-based 'dataConTag' values (e.g. 'False'
    -- is 1, 'True' is 2, '[]' is 1, '(:)' is 2). The emitted tag is
    -- therefore the argument plus one; emitting the raw argument
    -- mis-takes every 'True' for 'False', and a '0#' result builds a
    -- tag-0 object that the forcer mistakes for an unevaluated thunk
    -- (See Note [Thunk Blackholing and Update Frames]).
    tagToEnum = case (args, tycon) of
      ([a], Just tc) -> do
        ret <- oneRet rets name
        tag <- coerceI64 a
        tag1 <- case lowerTagPrimop name tag of
          Right inst -> emitV inst
          Left e -> lowerFail e
        (obj, _) <- allocTagCon ctx tc tag1
        out <- coerceTo (obj, TyPtr) ret
        pure (out, ret)
      _ ->
        lowerFail
          "MstgToLlvmBitcode: tagToEnum# needs one arg and result_tycon"
    -- Note [Data-Tag Small/Large Lowering]
    -- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    -- 'dataToTagSmall#' and 'dataToTagLarge#' (and the legacy
    -- 'dataToTag#' spelling, the same operation) read the 1-based
    -- constructor tag the backend stores in field 0 of every heap
    -- object ('loadTag', the same lane every 'AlgAlt' case switches
    -- on) and emit the tag minus one: GHC numbers constructors from
    -- zero ('tagToEnum#' takes 0-based 'Int#', see Note [tagToEnum
    -- 1-based data tags]), so the stored 1-based tag converts
    -- exactly. The operand is forced to WHNF first ('forceObj', same
    -- as every algebraic scrutinee): a thunk carries no tag yet, and
    -- the forcer chases indirections before the load. A non-pointer
    -- (unlifted) operand refuses loudly -- there is no tag to read --
    -- as does any arity but one or any result but one integer lane.
    -- No constructor table is consulted: the tag travels in the
    -- object itself, so the lowering is uniform across all types.
    dataToTag = case args of
      [(obj, TyPtr)] -> case rets of
        [ret@(TyInt _)] -> do
          forced <- forceObj obj
          tag <- loadTag forced
          tag0 <- case lowerTagPrimop name tag of
            Right inst -> emitV inst
            Left e -> lowerFail e
          out <- coerceTo (tag0, i64) ret
          pure (out, ret)
        _ ->
          lowerFail
            ("MstgToLlvmBitcode: " ++ name ++ " needs one integer result rep")
      [_] ->
        lowerFail
          ("MstgToLlvmBitcode: " ++ name ++ " needs a lifted (pointer) scrutinee")
      _ ->
        lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 1 arg")
    ptrEq = case args of
      [a, b] -> do
        ret <- oneRet rets name
        x <- coerceTo a TyPtr
        y <- coerceTo b TyPtr
        cmp <- emitV (ICmp ICmpEq TyPtr x y)
        out <- coerceTo (cmp, i1) ret
        pure (out, ret)
      _ -> lowerFail "MstgToLlvmBitcode: reallyUnsafePtrEquality# needs 2 args"
    touch = case args of
      [_, s] -> pure s
      _ -> lowerFail "MstgToLlvmBitcode: touch# needs 2 args"
    -- See Note [Stable Pointers Without a Collector] at 'makeStablePtr'.
    makeStablePtr = case args of
      [(obj, TyPtr), _s] -> do
        ret <- oneRet rets name
        out <- coerceTo (obj, TyPtr) ret
        buildStruct rets [(out, ret)]
      [_, _] -> lowerFail
        "MstgToLlvmBitcode: makeStablePtr# needs a lifted (pointer) payload"
      _ -> lowerFail "MstgToLlvmBitcode: makeStablePtr# needs 2 args"
    deRefStablePtr = case args of
      [(sp, TyPtr), _s] -> do
        ret <- oneRet rets name
        out <- coerceTo (sp, TyPtr) ret
        buildStruct rets [(out, ret)]
      [_, _] -> lowerFail
        "MstgToLlvmBitcode: deRefStablePtr# needs a stable pointer"
      _ -> lowerFail "MstgToLlvmBitcode: deRefStablePtr# needs 2 args"
    -- See Note [W279 RTS Concurrency and Weak/Stable Hooks] in
    -- 'MstgToLlvm': a weak cell is one 'mstg.alloc' of
    -- 'weakCellBytes' with the key, value and finalizer pointers at
    -- the pinned 'weakCellSlot' byte offsets. This lane has no
    -- collector (see Note [Stable Pointers Without a Collector]),
    -- so the cell is never reclaimed or finalized implicitly; the
    -- finalizer pointer rides the cell for the explicit
    -- 'finalizeWeak#' trap lane, exactly like a stable pointer
    -- rides its payload.
    mkWeakPrim = case args of
      [(k, TyPtr), (v, TyPtr), (f, TyPtr), _s] -> do
        cell <- emitV
          (ICall TailNone CCFast (TyFun TyPtr [i64] False)
            (ValGlobal "mstg.alloc")
            [intConst i64 (fromIntegral weakCellBytes)] [ANoAlias])
        mapM_ (weakStore cell) [(0 :: Int, k), (1, v), (2, f)]
        buildStruct rets [(cell, TyPtr)]
      [_, _, _, _] -> lowerFail
        "MstgToLlvmBitcode: mkWeak# needs lifted (pointer) key, value and finalizer"
      _ -> lowerFail "MstgToLlvmBitcode: mkWeak# needs 4 args"
    weakStore cell (slotIdx, val) = do
      off <- case weakCellSlot slotIdx of
        Just off -> pure (fromIntegral off :: Integer)
        Nothing -> lowerFail
          ("MstgToLlvmBitcode: mkWeak# slot out of range: " ++ show slotIdx)
      cellSlot <- emitV
        (IGetElementPtr True (TyInt 8) cell [intConst i64 off])
      _ <- emit (IStore val cellSlot Nothing False)
      pure ()
    -- 'deRefWeak#' (same Note): the cell is live for its whole
    -- externally rooted lifetime, so the flag lane is the live
    -- marker @0@ and the value lane is the stored pointer, verbatim.
    deRefWeakPrim = case args of
      [(w, TyPtr), _s] -> case rets of
        [_, _] -> do
          slot <- emitV
            (IGetElementPtr True (TyInt 8) w [intConst i64 8])
          v <- emitV (ILoad TyPtr slot Nothing False)
          buildStruct rets [(intConst i64 0, i64), (v, TyPtr)]
        _ -> lowerFail
          "MstgToLlvmBitcode: deRefWeak# needs two result reps"
      [_, _] -> lowerFail
        "MstgToLlvmBitcode: deRefWeak# needs a lifted (pointer) weak cell"
      _ -> lowerFail "MstgToLlvmBitcode: deRefWeak# needs 2 args"
    -- 'keepAlive#' is handled at the 'AstOp' site ('keepAliveRaw'):
    -- its continuation arrives as a raw function reference, which
    -- the pre-lowered primop arguments no longer name.
    -- 'atomicSwapMutVar#' (see Note [Stable Pointers Without a
    -- Collector]): @MutVar# s a -> a -> State# -> (# State#, a #)@.
    -- Single-threaded cells make the swap observably atomic (no
    -- second thread can interleave); the old value rides the bare
    -- lane at its cell type.
    atomicSwapMutVar = case args of
      [c, (xVal, xTy), _s] -> do
        cell <- coerceTo c TyPtr
        old <- emitV (ILoad xTy cell Nothing False)
        _ <- emit (IStore xVal cell Nothing False)
        buildStruct rets [(old, xTy)]
      _ -> lowerFail "MstgToLlvmBitcode: atomicSwapMutVar# needs 3 args"
    -- 'finalizeWeak#' has no collector to drive it (see Note
    -- [Stable Pointers Without a Collector]): without automatic
    -- reclamation a weak-pointer finalizer can only run through an
    -- explicit 'finalizeForeignPtr', which the 'ForeignPtr'
    -- builtins run synchronously instead. A genuine trigger traps
    -- loudly (the 'divZeroError' precedent), never silently skips.
    -- The trap carries the primop's full @(# Int#, finalizer #)@
    -- lanes as a dead 'undef' struct past 'unreachable' in a fresh
    -- continuation block (the 'divErrorBuiltin' pattern: no
    -- instruction may follow the terminator in the aborted block;
    -- base's 'finalizeForeignPtr' scrutinizes the flag and applies
    -- the finalizer function, so a single-lane result would mis-shape
    -- the use site).
    finalizeWeak = case rets of
      [_, _] -> do
        let abortTy = TyFun TyVoid [] False
        _ <- emit (ICall TailNone CCC abortTy (ValGlobal "mstg.abort") [] [])
        _ <- emit IUnreachable
        cont <- fresh "finalizeweak.cont"
        beginBlock cont
        let structTy = TyStruct False rets
        pure (ValConstTy structTy ConstUndef, structTy)
      _ ->
        lowerFail
          ( "MstgToLlvmBitcode: primop " ++ name
              ++ " needs two result reps, got "
              ++ show rets
          )
    seqPrim = case args of
      [x, s] -> buildStruct rets [s, x]
      _ -> lowerFail "MstgToLlvmBitcode: seq# needs 2 args"
    -- See Note [Status-Return Exception Lowering]: store the payload
    -- in the exception slot; with no enclosing 'catch#' (depth 0)
    -- trap exactly as before, otherwise return 'undef' and let the
    -- status propagate to the nearest handler.
    raisePrim = do
      eitherFail (validateRaiseArity (length args))
      (excVal, excTy) <- case args of
        (a : _) -> pure a
        [] -> lowerFail
          "MstgToLlvmBitcode: raise# needs an exception argument"
      excPtr <- coerceTo (excVal, excTy) TyPtr
      _ <- emit
        (IStore excPtr (ValGlobal exceptionGlobalName) Nothing False)
      depth <- emitV
        (ILoad i64 (ValGlobal exceptionDepthName) Nothing False)
      isZero <- emitV (ICmp ICmpEq i64 depth (intConst i64 0))
      abortBlk <- fresh "raise.abort"
      contBlk <- fresh "raise.cont"
      _ <- emit (ICondBr isZero abortBlk contBlk)
      beginBlock abortBlk
      let abortTy = TyFun TyVoid [] False
      _ <- emit (ICall TailNone CCC abortTy (ValGlobal "mstg.abort") [] [])
      _ <- emit IUnreachable
      beginBlock contBlk
      buildStruct rets [(ValConstTy t ConstUndef, t) | t <- rets]
    -- Word lane: word @i@ lives at buffer word @i + 1@ (word 0
    -- holds the exact byte count, see 'newByteArray' and Note
    -- [Byte-Array Sizes and Typed Element Lanes]).
    bufSlot buf idx = do
      base <- coerceTo buf TyPtr
      off <- coerceI64 idx
      off1 <- emitV (IBinop BAdd [] i64 off (intConst i64 1))
      emitV (IGetElementPtr True i64 base [off1])
    newByteArray = case args of
      [n, _s] -> do
        bytes <- coerceI64 n
        -- Exact-count header: word 0 holds the requested BYTE count
        -- (See Note [Byte-Array Sizes and Typed Element Lanes]), so
        -- the size primops report exactly; words @1..@ hold the
        -- bytes, zero-padded by 'calloc'. The bignum limb-count
        -- header is a separate allocation ('callocMagBuf'), never
        -- shared with fresh buffers.
        bytes7 <- emitV (IBinop BAdd [] i64 bytes (intConst i64 7))
        nWords <- emitV (IBinop BUDiv [] i64 bytes7 (intConst i64 8))
        n1 <- emitV (IBinop BAdd [] i64 nWords (intConst i64 1))
        buf <- callocLimbs n1
        _ <- wordStore buf (intConst i64 0) bytes
        buildStruct rets [(buf, TyPtr)]
      _ -> lowerFail "MstgToLlvmBitcode: newByteArray# needs 2 args"
    -- Shared word lane (see Notes [Byte-Array Bulk Operations] and
    -- [Byte-Array Sizes and Typed Element Lanes]): 'Word#', 'Int#',
    -- 'Int64#' and 'Word64#' elements ride the word slot exactly;
    -- signedness lives in the operations, never in the lane.
    readWordLane = case args of
      [b, i, _s] -> do
        slot <- bufSlot b i
        w <- emitV (ILoad i64 slot Nothing False)
        buildStruct rets [(w, i64)]
      _ -> lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 3 args")
    writeWordLane = case args of
      [b, i, w, _s] -> do
        slot <- bufSlot b i
        word <- coerceI64 w
        _ <- emit (IStore word slot Nothing False)
        buildStruct rets []
      _ -> lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 4 args")
    indexWordLane = case args of
      [b, i] -> do
        slot <- bufSlot b i
        w <- emitV (ILoad i64 slot Nothing False)
        ret <- oneRet rets name
        out <- coerceTo (w, i64) ret
        pure (out, ret)
      _ -> lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 2 args")
    -- Exact byte-count header read (see Note [Byte-Array Sizes and
    -- Typed Element Lanes]): both frozen and mutable buffers carry
    -- the requested count in word 0.
    sizeOfByteArray = case args of
      [b] -> do
        buf <- coerceTo b TyPtr
        n <- wordLoad buf (intConst i64 0)
        ret <- oneRet rets name
        out <- coerceTo (n, i64) ret
        pure (out, ret)
      _ -> lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 1 arg")
    getSizeOfMutableByteArray = case args of
      [b, _s] -> do
        buf <- coerceTo b TyPtr
        n <- wordLoad buf (intConst i64 0)
        buildStruct rets [(n, i64)]
      _ -> lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 2 args")
    -- Copying resize (see Note [Byte-Array Sizes and Typed Element
    -- Lanes]): fresh exact-count buffer, @min(old, new)@ payload
    -- bytes carried over, extension zeroed by 'calloc'.
    resizeMutableByteArray = case args of
      [src, n, _s] -> do
        old <- coerceTo src TyPtr
        newBytes <- coerceI64 n
        oldBytes <- wordLoad old (intConst i64 0)
        bytes7 <- emitV (IBinop BAdd [] i64 newBytes (intConst i64 7))
        nWords <- emitV (IBinop BUDiv [] i64 bytes7 (intConst i64 8))
        n1 <- emitV (IBinop BAdd [] i64 nWords (intConst i64 1))
        dst <- callocLimbs n1
        _ <- wordStore dst (intConst i64 0) newBytes
        isLess <- emitV (ICmp ICmpUlt i64 oldBytes newBytes)
        copyLen <- emitV (ISelect i64 isLess oldBytes newBytes)
        x <- emitV (IGetElementPtr True (TyInt 8) old [intConst i64 8])
        y <- emitV (IGetElementPtr True (TyInt 8) dst [intConst i64 8])
        let moveTy = TyFun TyPtr [TyPtr, TyPtr, i64] False
        _ <- emitV
          (ICall TailNone CCC moveTy (ValGlobal "memmove") [y, x, copyLen] [])
        buildStruct rets [(dst, TyPtr)]
      _ -> lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 3 args")
    -- Restamping shrink (see Note [Byte-Array Sizes and Typed
    -- Element Lanes]): the count is stored in place, capacity never
    -- changes.
    shrinkMutableByteArray = case args of
      [b, n, _s] -> do
        buf <- coerceTo b TyPtr
        newBytes <- coerceI64 n
        _ <- wordStore buf (intConst i64 0) newBytes
        buildStruct rets []
      _ -> lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 3 args")
    -- Address lane (see Note [Byte-Array Bulk Operations]): 'Addr#'
    -- elements load and store as opaque 'TyPtr' through the same word
    -- slot, so pointers never launder through integers.
    readAddrArray = case args of
      [b, i, _s] -> do
        slot <- bufSlot b i
        p <- emitV (ILoad TyPtr slot Nothing False)
        buildStruct rets [(p, TyPtr)]
      _ -> lowerFail "MstgToLlvmBitcode: readAddrArray# needs 3 args"
    writeAddrArray = case args of
      [b, i, w, _s] -> do
        slot <- bufSlot b i
        ptr <- coerceTo w TyPtr
        _ <- emit (IStore ptr slot Nothing False)
        buildStruct rets []
      _ -> lowerFail "MstgToLlvmBitcode: writeAddrArray# needs 4 args"
    indexAddrArray = case args of
      [b, i] -> do
        slot <- bufSlot b i
        p <- emitV (ILoad TyPtr slot Nothing False)
        ret <- oneRet rets name
        out <- coerceTo (p, TyPtr) ret
        pure (out, ret)
      _ -> lowerFail "MstgToLlvmBitcode: indexAddrArray# needs 2 args"
    freezeByteArray = case args of
      [b, _s] -> do
        buf <- coerceTo b TyPtr
        buildStruct rets [(buf, TyPtr)]
      _ -> lowerFail "MstgToLlvmBitcode: unsafeFreezeByteArray# needs 2 args"
    -- Boxed array lane (See Note [W275 Boxed Array and Explicit
    -- Handler Frames] in 'MstgToLlvm'): word 0 holds the exact
    -- element count, element @i@ is a lifted pointer at word slot
    -- @i + 1@ through the shared 'bufSlot'. 'newArray#' fills every
    -- slot with the initial element through a bounded counter loop
    -- (an @alloca@ counter keeps the backedge free of forward SSA
    -- references); freezing is identity, exactly like the byte lane.
    newArray = case args of
      [n, initElem, _s] -> do
        count <- coerceI64 n
        initPtr <- coerceTo initElem TyPtr
        _ <- eitherFail (validateArrayElemType TyPtr)
        n1 <- emitV (IBinop BAdd [] i64 count (intConst i64 1))
        buf <- callocLimbs n1
        _ <- wordStore buf (intConst i64 0) count
        ctr <- emitV (IAlloca i64 (intConst i64 1) (Just 8))
        _ <- emit (IStore (intConst i64 0) ctr Nothing False)
        hdrBlk <- fresh "array.fill.hdr"
        bodyBlk <- fresh "array.fill.body"
        doneBlk <- fresh "array.fill.done"
        _ <- emit (IBr hdrBlk)
        beginBlock hdrBlk
        idx <- emitV (ILoad i64 ctr Nothing False)
        more <- emitV (ICmp ICmpUlt i64 idx count)
        _ <- emit (ICondBr more bodyBlk doneBlk)
        beginBlock bodyBlk
        slot <- bufSlot (buf, TyPtr) (idx, i64)
        stInst <- eitherFail (lowerArrayStore slot initPtr)
        _ <- emit stInst
        nxt <- emitV (IBinop BAdd [] i64 idx (intConst i64 1))
        _ <- emit (IStore nxt ctr Nothing False)
        _ <- emit (IBr hdrBlk)
        beginBlock doneBlk
        buildStruct rets [(buf, TyPtr)]
      _ -> lowerFail "MstgToLlvmBitcode: newArray# needs 3 args"
    readArray = case args of
      [b, i, _s] -> do
        slot <- bufSlot b i
        inst <- eitherFail (lowerArrayLoad slot)
        p <- emitV inst
        buildStruct rets [(p, TyPtr)]
      _ -> lowerFail "MstgToLlvmBitcode: readArray# needs 3 args"
    writeArray = case args of
      [b, i, w, _s] -> do
        slot <- bufSlot b i
        ptr <- coerceTo w TyPtr
        stInst <- eitherFail (lowerArrayStore slot ptr)
        _ <- emit stInst
        buildStruct rets []
      _ -> lowerFail "MstgToLlvmBitcode: writeArray# needs 4 args"
    indexArray = case args of
      [b, i] -> do
        slot <- bufSlot b i
        inst <- eitherFail (lowerArrayLoad slot)
        p <- emitV inst
        ret <- oneRet rets name
        out <- coerceTo (p, TyPtr) ret
        pure (out, ret)
      _ -> lowerFail "MstgToLlvmBitcode: indexArray# needs 2 args"
    sizeOfArray = case args of
      [b] -> do
        buf <- coerceTo b TyPtr
        cnt <- wordLoad buf (intConst i64 0)
        ret <- oneRet rets name
        out <- coerceTo (cnt, i64) ret
        pure (out, ret)
      _ -> lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 1 arg")
    getSizeOfMutableArray = case args of
      [b, _s] -> do
        buf <- coerceTo b TyPtr
        cnt <- wordLoad buf (intConst i64 0)
        buildStruct rets [(cnt, i64)]
      _ -> lowerFail "MstgToLlvmBitcode: getSizeofMutableArray# needs 2 args"
    freezeArray = case args of
      [b, _s] -> do
        buf <- coerceTo b TyPtr
        buildStruct rets [(buf, TyPtr)]
      _ -> lowerFail "MstgToLlvmBitcode: unsafeFreezeArray# needs 2 args"
    -- Byte slot: GEP over the @i8@ lane, so offsets and counts are in
    -- bytes, unlike 'bufSlot' word offsets (see Note [Byte-Array Bulk
    -- Operations]).
    -- Byte lane: byte @i@ lives at buffer byte @i + 8@ (past the
    -- word-0 count header, see 'newByteArray').
    bufByteSlot buf idx = do
      base <- coerceTo buf TyPtr
      off <- coerceI64 idx
      off8 <- emitV (IBinop BAdd [] i64 off (intConst i64 8))
      emitV (IGetElementPtr True (TyInt 8) base [off8])
    -- Bytes are unsigned: widening a loaded byte zero-extends
    -- (never 'coerceTo', which sign-extends integers).
    zextByte ret byte = case ret of
      TyInt 8 -> pure byte
      TyInt w
        | w > 8 -> emitV (ICast CZExt byte ret)
        | otherwise -> emitV (ICast CTrunc byte ret)
      _ ->
        lowerFail
          ("MstgToLlvmBitcode: byte result needs integer rep, got "
             ++ show ret)
    -- Shared byte lane (see Notes [Byte-Array Bulk Operations] and
    -- [Byte-Array Sizes and Typed Element Lanes]): 'Word8#', 'Int8#'
    -- and 'Char#' elements are all single bytes at byte offset @i@
    -- (past the 8-byte count header); reads zero-extend (never
    -- sign-extend), writes truncate to the low 8 bits, and sign lives
    -- in the conversions, never in the lane.
    indexByteLane = case args of
      [b, i] -> do
        slot <- bufByteSlot b i
        byte <- emitV (ILoad (TyInt 8) slot Nothing False)
        ret <- oneRet rets name
        out <- zextByte ret byte
        pure (out, ret)
      _ -> lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 2 args")
    readByteLane = case args of
      [b, i, _s] -> do
        slot <- bufByteSlot b i
        byte <- emitV (ILoad (TyInt 8) slot Nothing False)
        case rets of
          [ret] -> do
            out <- zextByte ret byte
            buildStruct rets [(out, ret)]
          _ ->
            lowerFail
              ("MstgToLlvmBitcode: " ++ name ++ " needs one result rep")
      _ -> lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 3 args")
    writeByteLane = case args of
      [b, i, w, _s] -> do
        slot <- bufByteSlot b i
        byte <- coerceTo w (TyInt 8)
        _ <- emit (IStore byte slot Nothing False)
        buildStruct rets []
      _ -> lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 4 args")
    -- Narrow-element slot (see Note [Byte-Array Sizes and Typed
    -- Element Lanes]): element @i@ of a @w@-bit lane lives at narrow
    -- index @(64/w) + i@ past the 8-byte count header. The GEP
    -- element type is the lane type itself, so no cast ever
    -- materializes.
    bufNarrowSlot w buf idx = do
      base <- coerceTo buf TyPtr
      off <- coerceI64 idx
      k <- emitV
        (IBinop BAdd [] i64 off (intConst i64 (fromIntegral (64 `div` w))))
      emitV (IGetElementPtr True (TyInt w) base [k])
    indexNarrow w = case args of
      [b, i] -> do
        slot <- bufNarrowSlot w b i
        v <- emitV (ILoad (TyInt w) slot Nothing False)
        ret <- oneRet rets name
        out <- coerceTo (v, TyInt w) ret
        pure (out, ret)
      _ -> lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 2 args")
    readNarrow w = case args of
      [b, i, _s] -> do
        slot <- bufNarrowSlot w b i
        v <- emitV (ILoad (TyInt w) slot Nothing False)
        buildStruct rets [(v, TyInt w)]
      _ -> lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 3 args")
    writeNarrow w = case args of
      [b, i, x, _s] -> do
        slot <- bufNarrowSlot w b i
        v <- coerceTo x (TyInt w)
        _ <- emit (IStore v slot Nothing False)
        buildStruct rets []
      _ -> lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 4 args")
    indexNarrow16 = indexNarrow 16
    readNarrow16 = readNarrow 16
    writeNarrow16 = writeNarrow 16
    indexNarrow32 = indexNarrow 32
    readNarrow32 = readNarrow 32
    writeNarrow32 = writeNarrow 32
    -- Float slot (see Note [Byte-Array Sizes and Typed Element
    -- Lanes]): element @i@ lives at float index @2*i + 2@ (byte
    -- offset @4*i@ past the 8-byte count header).
    bufFloatSlot buf idx = do
      base <- coerceTo buf TyPtr
      off <- coerceI64 idx
      dbl <- emitV (IBinop BAdd [] i64 off off)
      k <- emitV (IBinop BAdd [] i64 dbl (intConst i64 2))
      emitV (IGetElementPtr True TyFloat base [k])
    indexFloatArray = case args of
      [b, i] -> do
        slot <- bufFloatSlot b i
        f <- emitV (ILoad TyFloat slot Nothing False)
        ret <- oneRet rets name
        out <- coerceTo (f, TyFloat) ret
        pure (out, ret)
      _ -> lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 2 args")
    readFloatArray = case args of
      [b, i, _s] -> do
        slot <- bufFloatSlot b i
        f <- emitV (ILoad TyFloat slot Nothing False)
        buildStruct rets [(f, TyFloat)]
      _ -> lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 3 args")
    writeFloatArray = case args of
      [b, i, x, _s] -> do
        slot <- bufFloatSlot b i
        v <- coerceTo x TyFloat
        _ <- emit (IStore v slot Nothing False)
        buildStruct rets []
      _ -> lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 4 args")
    -- Double slot (see Note [Byte-Array Sizes and Typed Element
    -- Lanes]): element @i@ lives at double index @i + 1@ (byte
    -- offset @8*i@ past the 8-byte count header).
    bufDoubleSlot buf idx = do
      base <- coerceTo buf TyPtr
      off <- coerceI64 idx
      off1 <- emitV (IBinop BAdd [] i64 off (intConst i64 1))
      emitV (IGetElementPtr True TyDouble base [off1])
    indexDoubleArray = case args of
      [b, i] -> do
        slot <- bufDoubleSlot b i
        d <- emitV (ILoad TyDouble slot Nothing False)
        ret <- oneRet rets name
        out <- coerceTo (d, TyDouble) ret
        pure (out, ret)
      _ -> lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 2 args")
    readDoubleArray = case args of
      [b, i, _s] -> do
        slot <- bufDoubleSlot b i
        d <- emitV (ILoad TyDouble slot Nothing False)
        buildStruct rets [(d, TyDouble)]
      _ -> lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 3 args")
    writeDoubleArray = case args of
      [b, i, x, _s] -> do
        slot <- bufDoubleSlot b i
        v <- coerceTo x TyDouble
        _ <- emit (IStore v slot Nothing False)
        buildStruct rets []
      _ -> lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 4 args")
    -- Raw address byte slot (See Note [Address Byte Lane]): GEP over
    -- the @i8@ lane with a true byte offset. Unlike 'bufByteSlot',
    -- an 'Addr#' points at real memory, so there is no word-0 count
    -- header to skip.
    addrByteSlot base idx = do
      ptr <- coerceTo base TyPtr
      off <- coerceI64 idx
      emitV (IGetElementPtr True (TyInt 8) ptr [off])
    indexWord8OffAddr = case args of
      [a, i] -> do
        slot <- addrByteSlot a i
        byte <- emitV (ILoad (TyInt 8) slot Nothing False)
        ret <- oneRet rets name
        out <- zextByte ret byte
        pure (out, ret)
      _ -> lowerFail "MstgToLlvmBitcode: indexWord8OffAddr# needs 2 args"
    readWord8OffAddr = case args of
      [a, i, _s] -> do
        slot <- addrByteSlot a i
        byte <- emitV (ILoad (TyInt 8) slot Nothing False)
        case rets of
          [ret] -> do
            out <- zextByte ret byte
            buildStruct rets [(out, ret)]
          _ ->
            lowerFail
              "MstgToLlvmBitcode: readWord8OffAddr# needs one result rep"
      _ -> lowerFail "MstgToLlvmBitcode: readWord8OffAddr# needs 3 args"
    writeWord8OffAddr = case args of
      [a, i, w, _s] -> do
        slot <- addrByteSlot a i
        byte <- coerceTo w (TyInt 8)
        _ <- emit (IStore byte slot Nothing False)
        buildStruct rets []
      _ -> lowerFail "MstgToLlvmBitcode: writeWord8OffAddr# needs 4 args"
    copyByteArray = case args of
      [src, so, dst, do_, n, _s] -> copyBytes src so dst do_ n
      _ -> lowerFail "MstgToLlvmBitcode: copyByteArray# needs 6 args"
    -- 'copyAddrToByteArray#' (See Note [Byte-Array Bulk Operations]):
    -- @Addr# -> MutableByteArray# -> Int# -> Int# -> State# -> State#@.
    -- The source address is absolute (small-'BigNat' literal decoding
    -- copies from a static string), so unlike 'copyBytes' there is no
    -- source offset lane: the address lowers to the pointer lane
    -- directly and the destination offset rides the byte lane.
    copyAddrToByteArray = case args of
      [src, dst, do_, n, _s] -> do
        x <- coerceTo src TyPtr
        y <- bufByteSlot dst do_
        len <- coerceI64 n
        let moveTy = TyFun TyPtr [TyPtr, TyPtr, i64] False
        _ <- emitV
          (ICall TailNone CCC moveTy (ValGlobal "memmove") [y, x, len] [])
        buildStruct rets []
      _ -> lowerFail "MstgToLlvmBitcode: copyAddrToByteArray# needs 5 args"
    copyMutableByteArray = case args of
      [src, so, dst, do_, n, _s] -> copyBytes src so dst do_ n
      _ ->
        lowerFail
          "MstgToLlvmBitcode: copyMutableByteArray# needs 6 args"
    -- 'copyAddrToAddrNonOverlapping#' (see Note [Byte-Array Bulk
    -- Operations]): @Addr# -> Addr# -> Int# -> State# -> State#@.
    -- The primop takes the source address first (verified against
    -- the pinned oracle's 'copyBytes1' unfolding:
    -- @copyAddrToAddrNonOverlapping# src# dest# size# s@). Both
    -- addresses are absolute, so both lower to the pointer lane
    -- directly; @memmove@ admits overlap, so it soundly implements
    -- the non-overlapping contract.
    copyAddrToAddr = case args of
      [src, dst, n, _s] -> do
        x <- coerceTo src TyPtr
        y <- coerceTo dst TyPtr
        len <- coerceI64 n
        let moveTy = TyFun TyPtr [TyPtr, TyPtr, i64] False
        _ <- emitV
          (ICall TailNone CCC moveTy (ValGlobal "memmove") [y, x, len] [])
        buildStruct rets []
      _ -> lowerFail "MstgToLlvmBitcode: copyAddrToAddrNonOverlapping# needs 4 args"
    -- Shared overlap-safe copy core: @memmove@ is a sound
    -- implementation for both the immutable-source and the
    -- mutable-source primop (See Note [Byte-Array Bulk Operations]).
    copyBytes src so dst do_ n = do
      x <- bufByteSlot src so
      y <- bufByteSlot dst do_
      len <- coerceI64 n
      let moveTy = TyFun TyPtr [TyPtr, TyPtr, i64] False
      _ <- emitV
        (ICall TailNone CCC moveTy (ValGlobal "memmove") [y, x, len] [])
      buildStruct rets []
    compareByteArrays = case args of
      [a, i, b, j, n] -> do
        x <- bufByteSlot a i
        y <- bufByteSlot b j
        len <- coerceI64 n
        let cmpTy = TyFun i32 [TyPtr, TyPtr, i64] False
        r <- emitV
          (ICall TailNone CCC cmpTy (ValGlobal "memcmp") [x, y, len] [])
        ret <- oneRet rets name
        out <- coerceTo (r, i32) ret
        pure (out, ret)
      _ -> lowerFail "MstgToLlvmBitcode: compareByteArrays# needs 5 args"
    setByteArray = case args of
      [b, off, len, c, _s] -> do
        dst <- bufByteSlot b off
        n <- coerceI64 len
        byte <- coerceTo c i32
        let setTy = TyFun TyPtr [TyPtr, i32, i64] False
        _ <- emitV
          (ICall TailNone CCC setTy (ValGlobal "memset") [dst, byte, n] [])
        buildStruct rets []
      _ -> lowerFail "MstgToLlvmBitcode: setByteArray# needs 5 args"
    -- A cell holds one value at its natural type (no word
    -- laundering: pointers stay pointers); the allocation is sized
    -- to the type, rounded up to 8 bytes.
    allocCell val ty = do
      let allocTy = TyFun TyPtr [i64] False
      cell <-
        emitV
          (ICall TailNone CCFast allocTy (ValGlobal "mstg.alloc")
            [intConst i64 (cellBytes ty)] [ANoAlias])
      _ <- emit (IStore val cell Nothing False)
      pure cell
    cellBytes ty = 8 * ((typeBytes ty + 7) `div` 8)
    typeBytes (TyInt w) = (toInteger w + 7) `div` 8
    typeBytes TyFloat = 4
    typeBytes TyDouble = 8
    typeBytes TyPtr = 8
    typeBytes (TyStruct _ tys) = sum (map typeBytes tys)
    typeBytes _ = 8
    newMutVar = case args of
      [(xVal, xTy), _s] -> do
        cell <- allocCell xVal xTy
        buildStruct rets [(cell, TyPtr)]
      _ -> lowerFail "MstgToLlvmBitcode: newMutVar# needs 2 args"
    readMutVar = case args of
      [c, _s] -> case rets of
        [t] -> do
          _ <- eitherFail (validateCellType t)
          cell <- coerceTo c TyPtr
          rdInst <- eitherFail (lowerMutVarRead t cell)
          v <- emitV rdInst
          buildStruct rets [(v, t)]
        _ -> lowerFail "MstgToLlvmBitcode: readMutVar# needs one result rep"
      _ -> lowerFail "MstgToLlvmBitcode: readMutVar# needs 2 args"
    writeMutVar = case args of
      [c, (xVal, xTy), _s] -> do
        _ <- eitherFail (validateCellType xTy)
        cell <- coerceTo c TyPtr
        wrInst <- eitherFail (lowerMutVarWrite xTy cell xVal)
        _ <- emit wrInst
        buildStruct rets []
      _ -> lowerFail "MstgToLlvmBitcode: writeMutVar# needs 3 args"
    -- Note [MVar Cells]
    -- ~~~~~~~~~~~~~~~~~~
    -- An 'MVar# s a' cell is 24 bytes from 'mstg.alloc': a 0/1
    -- spinlock at byte offset 0, a 0/1 full flag at byte offset 8,
    -- and the value at its natural type at byte offset 16 (8-byte
    -- aligned for every 'i64'\/'TyPtr' lane; a wider unboxed payload
    -- refuses loudly). 'calloc' zeroes the cell, so a fresh cell is
    -- unlocked and empty. Both 'newMVar#' and 'newEmptyMVar#' create
    -- empty cells: the primop takes only the state token and the
    -- lifted 'newMVar' follows it with 'putMVar#' (the slot is never
    -- loaded while the flag is clear, so its bits are unobservable).
    -- 'takeMVar#' and 'readMVar#' on an empty cell block the thread
    -- (see Note [Threads and Blocking MVars]): the waiter releases
    -- the cell lock, yields its timeslice, and retries, so producers
    -- on other threads (or later in the same thread) make progress;
    -- 'putMVar#' on a full cell blocks the same way. The
    -- non-blocking 'tryTakeMVar#'\/'tryPutMVar#' take the lock for a
    -- single attempt and join both outcomes with 'branchVal' ('Int#'
    -- 0\/1 plus the value, 'undef' when no value is taken), and
    -- 'sameMVar#' builds a lifted 'Bool' from pointer equality
    -- through the 1-based constructor table.
    mvarLockPtr cell =
      emitV (IGetElementPtr True (TyInt 8) cell [intConst i64 0])
    mvarFlag cell =
      emitV (IGetElementPtr True (TyInt 8) cell [intConst i64 8])
    mvarSlot cell =
      emitV (IGetElementPtr True (TyInt 8) cell [intConst i64 16])
    mvarStore cell val = do
      slot <- mvarSlot cell
      _ <- emit (IStore val slot Nothing False)
      pure ()
    mvarSetFull cell full = do
      flag <- mvarFlag cell
      _ <- emit
        (IStore (intConst i64 (if full then 1 else 0)) flag Nothing False)
      pure ()
    mvarIsFull cell = do
      flag <- mvarFlag cell
      loaded <- emitV (ILoad i64 flag Nothing False)
      emitV (ICmp ICmpNe i64 loaded (intConst i64 0))
    -- Yield the calling thread's timeslice (see Note [Threads and
    -- Blocking MVars]): the declaration is unconditional (see
    -- 'schedYieldDecl'), so every blocking spin can call it.
    schedYield = do
      let yieldTy = TyFun i32 [] False
      _ <- emitV (ICall TailNone CCC yieldTy (ValGlobal "sched_yield") [] [])
      pure ()
    -- Acquire the cell spinlock: the winning compare-exchange owns
    -- the cell and losers yield and retry (see Note [Threads and
    -- Blocking MVars]). Sequentially consistent with system scope
    -- on both edges.
    mvarLock cell = do
      lock <- mvarLockPtr cell
      lLoop <- fresh "mvar.lock.loop"
      lHeld <- fresh "mvar.lock.held"
      lSpin <- fresh "mvar.lock.spin"
      _ <- emit (IBr lLoop)
      beginBlock lLoop
      won <- emitV
        (ICmpXchg False lock (intConst i64 0) (intConst i64 1)
          AOSeqCst AOSeqCst SyncSystem (Just 8))
      ok <- emitV (IExtractValue won [1])
      _ <- emit (ICondBr ok lHeld lSpin)
      beginBlock lSpin
      schedYield
      _ <- emit (IBr lLoop)
      beginBlock lHeld
    -- Release the cell spinlock: the holder is exclusive, and the
    -- next holder's sequentially-consistent compare-exchange fences
    -- acquisition, so a plain 8-byte aligned store suffices (the
    -- same release discipline as '@mstg.allocSlow@').
    mvarUnlock cell = do
      lock <- mvarLockPtr cell
      _ <- emit (IStore (intConst i64 0) lock (Just 8) False)
      pure ()
    -- The value slot carries at most 8 bytes; anything wider is a
    -- genuinely unsupported shape, never silently truncated.
    mvarCheckWidth ty =
      if typeBytes ty > 8
        then lowerFail
          ("MstgToLlvmBitcode: MVar# of wide unboxed payload unsupported: "
             ++ show ty)
        else pure ()
    mvarAlloc = emitV
      (ICall TailNone CCFast (TyFun TyPtr [i64] False)
        (ValGlobal "mstg.alloc")
        [intConst i64 24] [ANoAlias])
    -- Both allocation primops take only the state token and return
    -- an empty cell (See Note [MVar Cells]).
    newEmptyCell = do
      cell <- mvarAlloc
      mvarSetFull cell False
      buildStruct rets [(cell, TyPtr)]
    newMVar = case args of
      [_s] -> newEmptyCell
      _ -> lowerFail "MstgToLlvmBitcode: newMVar# needs 1 arg"
    newEmptyMVar = case args of
      [_s] -> newEmptyCell
      _ -> lowerFail "MstgToLlvmBitcode: newEmptyMVar# needs 1 arg"
    -- Block until the cell is full, then take it: every iteration
    -- holds the lock only across one flag check, so a producer on
    -- another thread (or later in this thread) makes progress (see
    -- Note [Threads and Blocking MVars]). The taken value rides a
    -- stack slot out of the loop, never a phi.
    takeMVar = case args of
      [c, _s] -> case rets of
        [t] -> do
          mvarCheckWidth t
          cell <- coerceTo c TyPtr
          -- B3: the taken value crosses a single-predecessor join
          -- (@tTake@ is the only predecessor of @tDone@), so the SSA
          -- value dominates its use directly: no stack slot, no
          -- store/load pair, one fewer @alloca@ per take.
          tLoop <- fresh "mvar.take.loop"
          tTake <- fresh "mvar.take.take"
          tWait <- fresh "mvar.take.wait"
          tDone <- fresh "mvar.take.done"
          _ <- emit (IBr tLoop)
          beginBlock tLoop
          mvarLock cell
          full <- mvarIsFull cell
          _ <- emit (ICondBr full tTake tWait)
          beginBlock tTake
          slot <- mvarSlot cell
          v <- emitV (ILoad t slot Nothing False)
          mvarSetFull cell False
          mvarUnlock cell
          _ <- emit (IBr tDone)
          beginBlock tWait
          mvarUnlock cell
          schedYield
          _ <- emit (IBr tLoop)
          beginBlock tDone
          buildStruct rets [(v, t)]
        _ -> lowerFail "MstgToLlvmBitcode: takeMVar# needs one result rep"
      _ -> lowerFail "MstgToLlvmBitcode: takeMVar# needs 2 args"
    -- Block until the cell is empty, then fill it (see Note [Threads
    -- and Blocking MVars]).
    putMVar = case args of
      [c, (xVal, xTy), _s] -> do
        mvarCheckWidth xTy
        cell <- coerceTo c TyPtr
        pLoop <- fresh "mvar.put.loop"
        pPut <- fresh "mvar.put.put"
        pWait <- fresh "mvar.put.wait"
        pDone <- fresh "mvar.put.done"
        _ <- emit (IBr pLoop)
        beginBlock pLoop
        mvarLock cell
        full <- mvarIsFull cell
        _ <- emit (ICondBr full pWait pPut)
        beginBlock pPut
        mvarStore cell xVal
        mvarSetFull cell True
        mvarUnlock cell
        _ <- emit (IBr pDone)
        beginBlock pWait
        mvarUnlock cell
        schedYield
        _ <- emit (IBr pLoop)
        beginBlock pDone
        buildStruct rets []
      _ -> lowerFail "MstgToLlvmBitcode: putMVar# needs 3 args"
    -- Block until the cell is full, then read it without taking (see
    -- Note [Threads and Blocking MVars]).
    readMVar = case args of
      [c, _s] -> case rets of
        [t] -> do
          mvarCheckWidth t
          cell <- coerceTo c TyPtr
          -- B3: single-predecessor join as in 'takeMVar': the read
          -- value dominates @rDone@ directly, so no slot is emitted.
          rLoop <- fresh "mvar.read.loop"
          rRead <- fresh "mvar.read.read"
          rWait <- fresh "mvar.read.wait"
          rDone <- fresh "mvar.read.done"
          _ <- emit (IBr rLoop)
          beginBlock rLoop
          mvarLock cell
          full <- mvarIsFull cell
          _ <- emit (ICondBr full rRead rWait)
          beginBlock rRead
          slot <- mvarSlot cell
          v <- emitV (ILoad t slot Nothing False)
          mvarUnlock cell
          _ <- emit (IBr rDone)
          beginBlock rWait
          mvarUnlock cell
          schedYield
          _ <- emit (IBr rLoop)
          beginBlock rDone
          buildStruct rets [(v, t)]
        _ -> lowerFail "MstgToLlvmBitcode: readMVar# needs one result rep"
      _ -> lowerFail "MstgToLlvmBitcode: readMVar# needs 2 args"
    -- A single locked attempt: no blocking, no retry (see Note [MVar
    -- Cells]). The lock makes the check-and-act atomic across
    -- threads; both arms release it.
    tryTakeMVar = case args of
      [c, _s] -> case rets of
        [intT, t] -> do
          mvarCheckWidth t
          cell <- coerceTo c TyPtr
          mvarLock cell
          full <- mvarIsFull cell
          (v, _) <- branchValP t full
            (do slot <- mvarSlot cell
                x <- emitV (ILoad t slot Nothing False)
                mvarSetFull cell False
                mvarUnlock cell
                pure (x, t))
            (do mvarUnlock cell
                pure (ValConstTy t ConstUndef, t))
          flag <- branchVal intT full
            (pure (intConst intT 1, intT))
            (pure (intConst intT 0, intT))
          buildStruct rets [(flag, intT), (v, t)]
        _ ->
          lowerFail "MstgToLlvmBitcode: tryTakeMVar# needs two result reps"
      _ -> lowerFail "MstgToLlvmBitcode: tryTakeMVar# needs 2 args"
    tryPutMVar = case args of
      [c, (xVal, xTy), _s] -> case rets of
        [intT] -> do
          mvarCheckWidth xTy
          cell <- coerceTo c TyPtr
          mvarLock cell
          full <- mvarIsFull cell
          flag <- branchVal intT full
            (do mvarUnlock cell
                pure (intConst intT 0, intT))
            (do mvarStore cell xVal
                mvarSetFull cell True
                mvarUnlock cell
                pure (intConst intT 1, intT))
          buildStruct rets [(flag, intT)]
        _ ->
          lowerFail "MstgToLlvmBitcode: tryPutMVar# needs one result rep"
      _ -> lowerFail "MstgToLlvmBitcode: tryPutMVar# needs 3 args"
    -- 'sameMVar#' returns a lifted 'Bool' through the same
    -- 1-based constructor table as 'tagToEnum#' (see Note [tagToEnum
    -- 1-based data tags]): pointer equality selects 'True' (tag 2)
    -- over 'False' (tag 1).
    sameMVar = case (args, tycon) of
      ([a, b], Just tc) -> do
        ret <- oneRet rets name
        x <- coerceTo a TyPtr
        y <- coerceTo b TyPtr
        eq <- emitV (ICmp ICmpEq TyPtr x y)
        tag0 <- emitV (ICast CZExt eq i64)
        tag1 <- emitV (IBinop BAdd [] i64 tag0 (intConst i64 1))
        (obj, _) <- allocTagCon ctx tc tag1
        out <- coerceTo (obj, TyPtr) ret
        pure (out, ret)
      _ ->
        lowerFail
          "MstgToLlvmBitcode: sameMVar# needs 2 args and result_tycon"
    -- Note [Atomic Array Words]
    -- ~~~~~~~~~~~~~~~~~~~~~~~~~
    -- 'casIntArray#', the 'fetchAddIntArray#' family
    -- ('fetchAddIntArray#', 'fetchSubIntArray#', 'fetchOrIntArray#',
    -- 'fetchAndIntArray#', 'fetchXorIntArray#' and
    -- 'fetchNandIntArray#'), 'atomicReadIntArray#' and
    -- 'atomicWriteIntArray#' are the atomic lanes over the same word
    -- slot the plain 'readWordArray#'/'writeWordArray#' family uses
    -- (see 'bufSlot'): the index counts 8-byte words past the exact
    -- byte-count header, so atomic and plain lanes alias exactly.
    -- Ordering is sequentially consistent with system scope on every
    -- operation: the fragment has no weaker-ordering primitive, and
    -- weaker orderings would be unobservable anyway (every
    -- cross-thread handshake in the canonical suite goes through
    -- 'MVar#'). Compare-exchange is strong (never spuriously
    -- fails), so the returned old value is always the true
    -- predecessor. Each fetch lane maps to the matching LLVM
    -- 'atomicrmw' opcode ('RMWAdd', 'RMWSub', 'RMWOr', 'RMWAnd',
    -- 'RMWXor', 'RMWNand') and returns the predecessor word,
    -- exactly like the native backend's locked instructions. The
    -- atomic read is an 'add 0' read-modify-write -- a pure atomic
    -- load with no store -- and the atomic write is a sequentially
    -- consistent 'IStoreAtomic': both reuse instruction kinds the
    -- writer already verifies, so no new encoding is introduced.
    -- Widths other than the machine word refuse loudly (the slot is
    -- one 'i64').
    -- See Note [Atomic Array Words] at 'casIntArray', the
    -- 'fetchRMWOp' family, 'atomicReadIntArray' and
    -- 'atomicWriteIntArray'.
    casIntArray = case args of
      [b, i, old, new, _s] -> case rets of
        [t]
          | t == i64 -> do
              slot <- bufSlot b i
              expect <- coerceI64 old
              replacement <- coerceI64 new
              won <- emitV
                (ICmpXchg False slot expect replacement
                  AOSeqCst AOSeqCst SyncSystem (Just 8))
              prev <- emitV (IExtractValue won [0])
              buildStruct rets [(prev, i64)]
          | otherwise -> lowerFail
              "MstgToLlvmBitcode: casIntArray# needs a word result rep"
        _ -> lowerFail "MstgToLlvmBitcode: casIntArray# needs one result rep"
      _ -> lowerFail "MstgToLlvmBitcode: casIntArray# needs 5 args"
    -- Note [Sub-Word Array CAS]
    -- ~~~~~~~~~~~~~~~~~~~~~~~~~
    -- 'casInt8Array#', 'casInt16Array#', 'casInt32Array#' and
    -- 'casInt64Array#' are the compare-and-swap lanes over the typed
    -- element slots the plain 'read*Array#'/'write*Array#' family
    -- uses: the byte slot ('bufByteSlot') for 8 bits, the narrow
    -- slot ('bufNarrowSlot') for 16 and 32 bits, and the word slot
    -- ('bufSlot') for 64 bits, so the CAS lane aliases the plain
    -- lanes exactly. The index counts elements of the lane width.
    -- Each is one strong, sequentially consistent, system-scope
    -- 'cmpxchg' at the lane type (the writer derives the exchanged
    -- width from the operand types, so no new encoding is
    -- introduced) with natural alignment, returning the predecessor
    -- element -- the same contract as 'casIntArray#' (See Note
    -- [Atomic Array Words]). The expected and replacement values are
    -- truncated to the lane width, and the result keeps the lane
    -- width ('Int8#'..'Int64#'); a result rep list that is not
    -- exactly one integer rep refuses loudly.
    -- See Note [Sub-Word Array CAS] at 'casNarrowArray'.
    casNarrowArray w = case args of
      [b, i, old, new, _s] -> case rets of
        [_] -> do
          slot <- case w of
            8 -> bufByteSlot b i
            64 -> bufSlot b i
            _ -> bufNarrowSlot w b i
          expect <- coerceTo old (TyInt w)
          replacement <- coerceTo new (TyInt w)
          won <- emitV
            (ICmpXchg False slot expect replacement
              AOSeqCst AOSeqCst SyncSystem (Just (w `div` 8)))
          prev <- emitV (IExtractValue won [0])
          buildStruct rets [(prev, TyInt w)]
        _ -> lowerFail
          ("MstgToLlvmBitcode: " ++ name ++ " needs one result rep")
      _ -> lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 5 args")
    fetchAddIntArray = fetchRMWOp RMWAdd "fetchAddIntArray#"
    fetchSubIntArray = fetchRMWOp RMWSub "fetchSubIntArray#"
    fetchOrIntArray = fetchRMWOp RMWOr "fetchOrIntArray#"
    fetchAndIntArray = fetchRMWOp RMWAnd "fetchAndIntArray#"
    fetchXorIntArray = fetchRMWOp RMWXor "fetchXorIntArray#"
    fetchNandIntArray = fetchRMWOp RMWNand "fetchNandIntArray#"
    -- Shared fetch-lane core (see Note [Atomic Array Words]): one
    -- sequentially consistent system-scope 'atomicrmw' of the given
    -- opcode over the word slot, returning the predecessor word.
    fetchRMWOp op pname = case args of
      [b, i, incr, _s] -> case rets of
        [t]
          | t == i64 -> do
              slot <- bufSlot b i
              delta <- coerceI64 incr
              prev <- emitV
                (IAtomicRMW op slot delta
                  AOSeqCst SyncSystem False Nothing)
              buildStruct rets [(prev, i64)]
          | otherwise -> lowerFail
              ("MstgToLlvmBitcode: " ++ pname
                ++ " needs a word result rep")
        _ -> lowerFail
          ("MstgToLlvmBitcode: " ++ pname ++ " needs one result rep")
      _ -> lowerFail
        ("MstgToLlvmBitcode: " ++ pname ++ " needs 4 args")
    atomicReadIntArray = case args of
      [b, i, _s] -> case rets of
        [t]
          | t == i64 -> do
              slot <- bufSlot b i
              prev <- emitV
                (IAtomicRMW RMWAdd slot (intConst i64 0)
                  AOSeqCst SyncSystem False Nothing)
              buildStruct rets [(prev, i64)]
          | otherwise -> lowerFail
              "MstgToLlvmBitcode: atomicReadIntArray# needs a word result rep"
        _ -> lowerFail
          "MstgToLlvmBitcode: atomicReadIntArray# needs one result rep"
      _ -> lowerFail "MstgToLlvmBitcode: atomicReadIntArray# needs 3 args"
    atomicWriteIntArray = case args of
      [b, i, v, _s] -> case rets of
        [] -> do
            slot <- bufSlot b i
            val <- coerceI64 v
            _ <- emit (IStoreAtomic val slot 8 AOSeqCst SyncSystem)
            buildStruct rets []
        _ -> lowerFail
          "MstgToLlvmBitcode: atomicWriteIntArray# needs no result rep"
      _ -> lowerFail "MstgToLlvmBitcode: atomicWriteIntArray# needs 4 args"
    -- Note [Atomic Address Words]
    -- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
    -- 'atomicReadWordAddr#', 'atomicWriteWordAddr#',
    -- 'atomicCasWordAddr#', 'atomicExchangeWordAddr#' and the
    -- 'fetch*WordAddr#' family ('fetchAddWordAddr#',
    -- 'fetchSubWordAddr#', 'fetchAndWordAddr#', 'fetchNandWordAddr#',
    -- 'fetchOrWordAddr#' and 'fetchXorWordAddr#') are the full-word
    -- atomic lanes over a raw 'Addr#'. Unlike 'casIntArray#'
    -- (See Note [Atomic Array Words]) there is no byte-array header
    -- and no index: the address is the slot. GHC 9.14 types every
    -- value lane as 'Word#' (one machine word), so a result rep
    -- other than 'i64', or an address that is not a pointer, refuses
    -- loudly. Ordering is sequentially consistent with system scope
    -- on every operation, matching the array family: the fragment
    -- has no weaker-ordering primitive. The read is one
    -- 'ILoadAtomic' (a pure atomic load). The write is one
    -- 'IStoreAtomic'. Compare-exchange is strong (never spuriously
    -- fails) and returns the predecessor word via 'ICmpXchg'.
    -- Exchange is 'RMWXchg'. Each fetch lane maps to the matching
    -- 'atomicrmw' opcode and returns the predecessor word. All of
    -- these instruction kinds are already verified by the bitcode
    -- writer, so no new encoding is introduced. A misaligned address
    -- is out of contract (the primops are can_fail): this lowering
    -- does not invent a fallback, and the sub-word address family
    -- ('atomicCasWord8Addr#' and friends) keeps refusing at
    -- 'lowerPrimop'. The frontend binds the address with a
    -- default-only 'PrimAlt' (See Note [Non-Integer PrimAlt]).
    -- See Note [Atomic Address Words] at 'atomicReadWordAddr',
    -- 'atomicWriteWordAddr', 'atomicCasWordAddr',
    -- 'atomicExchangeWordAddr' and 'fetchAddrRMW'.
    addrWordPtr _pname (p, TyPtr) = pure p
    addrWordPtr pname (_, _) =
      lowerFail
        ("MstgToLlvmBitcode: " ++ pname ++ " needs an address")
    wordResult pname act = case rets of
      [t]
        | t == i64 -> act
        | otherwise ->
            lowerFail
              ("MstgToLlvmBitcode: " ++ pname
                ++ " needs a word result rep")
      _ ->
        lowerFail
          ("MstgToLlvmBitcode: " ++ pname ++ " needs one result rep")
    atomicReadWordAddr = case args of
      [a, _s] -> wordResult "atomicReadWordAddr#" $ do
        slot <- addrWordPtr "atomicReadWordAddr#" a
        prev <- emitV (ILoadAtomic i64 slot 8 AOSeqCst SyncSystem)
        buildStruct rets [(prev, i64)]
      _ -> lowerFail "MstgToLlvmBitcode: atomicReadWordAddr# needs 2 args"
    atomicWriteWordAddr = case args of
      [a, v, _s] -> case rets of
        [] -> do
          slot <- addrWordPtr "atomicWriteWordAddr#" a
          val <- coerceI64 v
          _ <- emit (IStoreAtomic val slot 8 AOSeqCst SyncSystem)
          buildStruct rets []
        _ ->
          lowerFail
            "MstgToLlvmBitcode: atomicWriteWordAddr# needs no result rep"
      _ -> lowerFail "MstgToLlvmBitcode: atomicWriteWordAddr# needs 3 args"
    atomicCasWordAddr = case args of
      [a, old, new, _s] -> wordResult "atomicCasWordAddr#" $ do
        slot <- addrWordPtr "atomicCasWordAddr#" a
        expect <- coerceI64 old
        replacement <- coerceI64 new
        won <- emitV
          (ICmpXchg False slot expect replacement
            AOSeqCst AOSeqCst SyncSystem (Just 8))
        prev <- emitV (IExtractValue won [0])
        buildStruct rets [(prev, i64)]
      _ -> lowerFail "MstgToLlvmBitcode: atomicCasWordAddr# needs 4 args"
    atomicExchangeWordAddr =
      fetchAddrRMW RMWXchg "atomicExchangeWordAddr#"
    fetchAddWordAddr = fetchAddrRMW RMWAdd "fetchAddWordAddr#"
    fetchSubWordAddr = fetchAddrRMW RMWSub "fetchSubWordAddr#"
    fetchAndWordAddr = fetchAddrRMW RMWAnd "fetchAndWordAddr#"
    fetchNandWordAddr = fetchAddrRMW RMWNand "fetchNandWordAddr#"
    fetchOrWordAddr = fetchAddrRMW RMWOr "fetchOrWordAddr#"
    fetchXorWordAddr = fetchAddrRMW RMWXor "fetchXorWordAddr#"
    -- Shared address fetch/exchange core (See Note [Atomic Address Words]):
    -- one sequentially consistent system-scope 'atomicrmw'
    -- of the given opcode at the address, returning the predecessor
    -- word.
    fetchAddrRMW op pname = case args of
      [a, incr, _s] -> wordResult pname $ do
        slot <- addrWordPtr pname a
        delta <- coerceI64 incr
        prev <- emitV
          (IAtomicRMW op slot delta
            AOSeqCst SyncSystem False Nothing)
        buildStruct rets [(prev, i64)]
      _ ->
        lowerFail
          ("MstgToLlvmBitcode: " ++ pname ++ " needs 3 args")
    -- Note [Pinned Byte Arrays]
    -- ~~~~~~~~~~~~~~~~~~~~~~~~
    -- 'newPinnedByteArray#' allocates exactly like 'newByteArray#'
    -- (see 'newByteArray'): the fragment has no moving collector,
    -- so every buffer is immobile and pinning is unobservable. The
    -- exact byte-count header and zeroed payload words match
    -- 'newByteArray#' bit for bit.
    -- 'mutableByteArrayContents#' and its immutable twin
    -- 'byteArrayContents#' are the payload-base address: the
    -- buffer pointer plus one 8-byte word (past the header), formed
    -- with an in-bounds GEP (the payload always exists -- even an
    -- empty buffer allocates the header word -- so the address is
    -- always in bounds). No arithmetic, no casts. The GEP itself is
    -- emitted by the policy helper 'lowerByteArrayContents' (See
    -- Note [ByteArray and Addr Foreign Pointer Lanes] in
    -- @MstgToLlvm@), so the 'Addr#' lane a C foreign call receives
    -- is the payload address, never the header.
    -- See Note [Pinned Byte Arrays] at 'newPinnedByteArray' and
    -- 'mutableByteArrayContents'.
    newPinnedByteArray = case args of
      [n, _s] -> do
        bytes <- coerceI64 n
        bytes7 <- emitV (IBinop BAdd [] i64 bytes (intConst i64 7))
        nWords <- emitV (IBinop BUDiv [] i64 bytes7 (intConst i64 8))
        n1 <- emitV (IBinop BAdd [] i64 nWords (intConst i64 1))
        buf <- callocLimbs n1
        _ <- wordStore buf (intConst i64 0) bytes
        buildStruct rets [(buf, TyPtr)]
      _ -> lowerFail "MstgToLlvmBitcode: newPinnedByteArray# needs 2 args"
    mutableByteArrayContents = case args of
      [b] -> do
        buf <- coerceTo b TyPtr
        inst <- eitherFail (lowerByteArrayContents buf TyPtr)
        addr <- emitV inst
        ret <- oneRet rets name
        out <- coerceTo (addr, TyPtr) ret
        pure (out, ret)
      _ ->
        lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 1 arg")
    -- Note [TVar Cells]
    -- ~~~~~~~~~~~~~~~~~~
    -- A 'TVar# s a' cell is one 'mstg.alloc' slot holding one value
    -- at its natural type (pointers stay pointers, no laundering):
    -- the exact 'MutVar#' representation ('allocCell').
    -- 'newTVar#' allocates the slot, 'readTVar#' and 'readTVarIO#'
    -- are plain typed loads, and 'writeTVar#' is a plain store. The
    -- STM and IO tokens are operationally null (erased state, like
    -- every other state token here): the single-threaded memory
    -- order the optimizer observes is the semantics, exactly as for
    -- 'MutVar#'. A non-pointer cell refuses loudly (the slot address
    -- is a heap reference, never a word), as does any arity but the
    -- documented one or any result count but one value ('readTVar#',
    -- 'readTVarIO#') or zero ('writeTVar#', like 'writeMutVar#').
    -- Every other STM primop ('retry#', ...) still refuses loudly
    -- at 'lowerPrimop' (see Note [STM Transactions Run Inline]).
    newTVar = case args of
      [(xVal, xTy), _s] -> do
        cell <- allocCell xVal xTy
        buildStruct rets [(cell, TyPtr)]
      _ -> lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 2 args")
    readTVar = case args of
      [(cell, TyPtr), _s] -> case rets of
        [t] -> do
          v <- emitV (ILoad t cell Nothing False)
          buildStruct rets [(v, t)]
        _ ->
          lowerFail
            ("MstgToLlvmBitcode: " ++ name ++ " needs one result rep")
      [_c, _s] ->
        lowerFail
          ("MstgToLlvmBitcode: " ++ name ++ " needs a lifted (pointer) cell")
      _ -> lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 2 args")
    writeTVar = case args of
      [(cell, TyPtr), (xVal, _), _s] -> do
        _ <- emit (IStore xVal cell Nothing False)
        buildStruct rets []
      [_, _, _] ->
        lowerFail
          ("MstgToLlvmBitcode: " ++ name ++ " needs a lifted (pointer) cell")
      _ -> lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 3 args")
    -- 'sameTVar#' (see Note [STM Transactions Run Inline]):
    -- @TVar# s a -> TVar# s a -> Int#@. The primop is pure (no
    -- state token, unlike the other 'TVar#' primops). Cells are
    -- heap references, so pointer equality is the answer on the
    -- unboxed 'Int#' lane (like 'reallyUnsafePtrEquality#').
    sameTVar = case args of
      [(c1, TyPtr), (c2, TyPtr)] -> do
        ret <- oneRet rets name
        cmp <- emitV (ICmp ICmpEq TyPtr c1 c2)
        out <- coerceTo (cmp, i1) ret
        pure (out, ret)
      [_, _] ->
        lowerFail
          "MstgToLlvmBitcode: sameTVar# needs lifted (pointer) cells"
      _ -> lowerFail "MstgToLlvmBitcode: sameTVar# needs 2 args"
    -- Note [Scheduler Yield]
    -- ~~~~~~~~~~~~~~~~~~~~~~~
    -- 'yield#' takes the (erased) state token and answers the empty
    -- struct, but the sequencing point is real: 'fork#' spawns real
    -- operating-system threads (see Note [Threads and Blocking
    -- MVars]), so the yield calls @sched_yield@ and gives up the
    -- timeslice exactly like the blocking 'MVar#' spins do. The
    -- continuation runs inline with live variables intact, which is
    -- exactly what the LLVM optimizer observes. Any arity but one
    -- refuses loudly (the W279 shape gate fires first).
    yieldPrim = case (args, rets) of
      ([_s], []) -> do
        _ <- emitV
          (ICall TailNone CCC (TyFun i32 [] False)
            (ValGlobal "sched_yield") [] [])
        buildStruct rets []
      ([_s], _) ->
        lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs no result rep")
      _ -> lowerFail ("MstgToLlvmBitcode: " ++ name ++ " needs 1 arg")
    -- See Note [W279 RTS Concurrency and Weak/Stable Hooks] in
    -- 'MstgToLlvm': 'delay#' sleeps for a microsecond count via
    -- @nanosleep@ over a stack @timespec@ {sec, nsec}. The split
    -- mirrors 'delayTimespec' instruction for instruction: clamp a
    -- negative count to zero with a select, then @sdiv@\/@srem@ by
    -- 1000000 and scale the remainder to nanoseconds. The result of
    -- the call is discarded (an interrupted sleep is a scheduling
    -- detail no canonical program observes), and the primop answers
    -- the empty struct like 'yield#' does.
    delayPrim = case args of
      [(usVal, usTy), _s] -> do
        usRaw <- coerceI64 (usVal, usTy)
        isNeg <- emitV (ICmp ICmpSlt i64 usRaw (intConst i64 0))
        us <- emitV (ISelect i64 isNeg (intConst i64 0) usRaw)
        sec <- emitV (IBinop BSDiv [] i64 us (intConst i64 1000000))
        remUs <- emitV (IBinop BSRem [] i64 us (intConst i64 1000000))
        nsec <- emitV (IBinop BMul [] i64 remUs (intConst i64 1000))
        let tsTy = TyStruct False [i64, i64]
        ts <- emitV (IAlloca tsTy (intConst i64 1) (Just 8))
        secSlot <- emitV
          (IGetElementPtr False tsTy ts [intConst i64 0, intConst i64 0])
        _ <- emit (IStore sec secSlot Nothing False)
        nsecSlot <- emitV
          (IGetElementPtr False tsTy ts [intConst i64 0, intConst i64 1])
        _ <- emit (IStore nsec nsecSlot Nothing False)
        _ <- noteForeignDecl "nanosleep" i32 [TyPtr, TyPtr]
        _ <- emitV
          (ICall TailNone CCC (TyFun i32 [TyPtr, TyPtr] False)
            (ValGlobal "nanosleep")
            [ts, ValConstTy TyPtr ConstNull] [])
        buildStruct rets []
      _ -> lowerFail "MstgToLlvmBitcode: delay# needs 2 args"
    noDuplicate = case args of
      [_x] -> buildStruct rets []
      _ -> lowerFail "MstgToLlvmBitcode: noDuplicate# needs 1 arg"

-- | Unify a computed integer width with the declared result width.
unifyInt :: LlvmType -> LlvmType -> M LlvmType
unifyInt (TyInt w) (TyInt _) = pure (TyInt w)
unifyInt t _ = lowerFail ("MstgToLlvmBitcode: not an integer type: " ++ show t)

-- | Float operand type for a comparison returning the given type.
floatTyOf :: LlvmType -> (LlvmValue, LlvmType) -> LlvmType
floatTyOf _ (_, TyFloat) = TyFloat
floatTyOf _ (_, TyDouble) = TyDouble
floatTyOf _ (ValConst (ConstFloat _), _) = TyFloat
floatTyOf _ (ValConst (ConstDouble _), _) = TyDouble
floatTyOf ret _ = ret

-- ---------------------------------------------------------------------------
-- * Case expressions
-- ---------------------------------------------------------------------------

-- | Bind a case or let binder to a value, coercing to its declared rep.
-- Multiple reps denote an unboxed tuple and bind a struct as-is.
bindBinder :: AstBinder -> (LlvmValue, LlvmType) -> M ()
bindBinder binder val = case binderReps binder of
  [] -> bindEnv (binderIdent binder) (EVVal (fst val) (snd val))
  [rep] -> do
    want <- eitherFail (repType rep)
    coerced <- coerceTo val want
    bindEnv (binderIdent binder) (EVVal coerced want)
  reps -> case val of
    (_, TyStruct _ tys)
      | length tys == length reps ->
          bindEnv (binderIdent binder) (EVVal (fst val) (snd val))
    _ ->
      lowerFail
        ("MstgToLlvmBitcode: multi-rep binder on non-tuple: "
           ++ show (binderIdent binder)
        )

-- | A block that aborts: for partial cases with no default alternative.
trapBlock :: String -> M ()
trapBlock name = do
  beginBlock name
  let abortTy = TyFun TyVoid [] False
  _ <- emit (ICall TailNone CCC abortTy (ValGlobal "mstg.abort") [] [])
  _ <- emit IUnreachable
  pure ()

-- | Assign one fresh block per alternative, preserving source order.
assignAltBlocks :: [AstAlt] -> M [(String, AstAlt)]
assignAltBlocks alts = mapM assign (zip alts [0 :: Int ..])
  where
    assign (alt, idx) = do
      name <- fresh ("case." ++ show idx)
      pure (name, alt)

-- Note [Float Case Dispatch]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- LLVM @switch@ accepts only integer case values: @llvm-as@ rejects
-- @switch double@/@switch float@ outright, while @opt
-- -passes=verify@ and @llc@ silently accept them, so only an
-- @llvm-as@ roundtrip closes this gate. A 'PrimAlt' case over
-- 'Float#'/'Double#' therefore never emits 'ISwitch': it lowers to
-- an ordered @fcmp oeq@ + @condbr@ chain ('emitFloatDispatch'),
-- one test per literal alternative in source order, falling through
-- to the default (or to an 'mstg.abort' trap block when the case is
-- partial, exactly like the integer lane). Ordered equality matches
-- GHC semantics bit for bit: a NaN scrutinee (or a NaN literal arm)
-- compares unequal to everything, so matching falls through to the
-- default exactly as natively. Integer 'PrimAlt' cases keep the
-- single 'ISwitch'. The Cmm lane ('CmmLlvmToBitcode.lowerStmt')
-- never sees a float switch from GHC's code generator and refuses
-- one loudly instead of emitting invalid IR.
-- See Note [Float Case Dispatch] at 'litConstAs',
-- 'emitFloatDispatch', 'lowerCaseVal' and 'lowerCaseTail'.

-- | Literal as a switch case value of the given type. Integer and
-- character literals ride the dispatch type directly; float
-- literals carry exact bit patterns ('FloatBits'/'DoubleBits') and
-- ride only their matching float lane (See Note [Float Case
-- Dispatch]). Anything else refuses loudly.
litConstAs :: LlvmType -> AstLiteral -> M LlvmConst
litConstAs rt lit = case lit of
  NumberLiteral _ text
    | isFloatDispatchTy rt ->
        lowerFail
          "MstgToLlvmBitcode: integer case literal needs integer dispatch"
    | otherwise -> ConstInt rt <$> eitherFail (parseNum text)
  CharLiteral text
    | isFloatDispatchTy rt ->
        lowerFail
          "MstgToLlvmBitcode: character case literal needs integer dispatch"
    | otherwise -> ConstInt rt <$> eitherFail (parseNum text)
  FloatBits hex
    | rt == TyFloat -> case readHex hex of
        [(w, "")] ->
          pure (ConstFloat (castWord32ToFloat (fromInteger w :: Word32)))
        _ -> lowerFail "MstgToLlvmBitcode: bad float bits in case literal"
    | otherwise ->
        lowerFail
          "MstgToLlvmBitcode: float case literal needs Float# dispatch"
  DoubleBits hex
    | rt == TyDouble -> case readHex hex of
        [(w, "")] ->
          pure (ConstDouble (castWord64ToDouble (fromInteger w :: Word64)))
        _ -> lowerFail "MstgToLlvmBitcode: bad double bits in case literal"
    | otherwise ->
        lowerFail
          "MstgToLlvmBitcode: double case literal needs Double# dispatch"
  _ ->
    lowerFail
      ("MstgToLlvmBitcode: unsupported case literal: " ++ show lit)

-- | Whether a case-dispatch type needs float lowering (See Note
-- [Float Case Dispatch]). Integer reps use 'ISwitch'. Every other
-- rep is See Note [Non-Integer PrimAlt]. The match is total (no
-- wildcard), so a future lane fails loudly at compile time.
isFloatDispatchTy :: LlvmType -> Bool
isFloatDispatchTy TyFloat = True
isFloatDispatchTy TyDouble = True
isFloatDispatchTy TyVoid = False
isFloatDispatchTy (TyInt _) = False
isFloatDispatchTy TyPtr = False
isFloatDispatchTy (TyPtrAddr _) = False
isFloatDispatchTy (TyArray _ _) = False
isFloatDispatchTy (TyVector _ _) = False
isFloatDispatchTy (TyStruct _ _) = False
isFloatDispatchTy (TyFun _ _ _) = False
isFloatDispatchTy TyLabel = False
isFloatDispatchTy TyMetadata = False

-- Note [Non-Integer PrimAlt]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- LLVM 'switch' accepts only integer selectors
-- (See Note [Float Case Dispatch] for the float lane). A 'PrimAlt'
-- whose rep is neither an integer nor a float (the pinned
-- frontend's 'case' on 'Addr#' from 'mutableByteArrayContents#'
-- is one) cannot be an 'ISwitch'. Real GHC output for that case
-- is a binder plus
-- one 'DefaultAlt' and no literal arm: the lowering is one 'IBr'
-- to the default block, and the case binder already holds the
-- scrutinee. A literal arm on such a rep has no honest encoding
-- and refuses. Integer reps keep 'ISwitch', including a
-- default-only integer case.
-- See Note [Non-Integer PrimAlt] at 'emitPrimAltDispatch'.
emitPrimAltDispatch
  :: LlvmValue -> LlvmType -> [(LlvmConst, String)] -> String -> M ()
emitPrimAltDispatch key rt caseTargets defBlock = case rt of
  TyFloat -> emitFloatDispatch key rt caseTargets defBlock
  TyDouble -> emitFloatDispatch key rt caseTargets defBlock
  TyInt _ -> do
    -- Validated jump table (See Note [W272 Wide Switch Jump Tables]
    -- in 'MstgToLlvm'): duplicate, out-of-range or mistyped case
    -- constants from an untrusted document refuse here, at lowering,
    -- instead of encoding bitcode only the external verifier refuses.
    inst <- eitherFail (lowerSwitchJumpTable rt key defBlock caseTargets)
    _ <- emit inst
    pure ()
  TyVoid -> nonInteger
  TyPtr -> nonInteger
  TyPtrAddr _ -> nonInteger
  TyArray _ _ -> nonInteger
  TyVector _ _ -> nonInteger
  TyStruct _ _ -> nonInteger
  TyFun _ _ _ -> nonInteger
  TyLabel -> nonInteger
  TyMetadata -> nonInteger
  where
    nonInteger
      | null caseTargets = do
          _ <- emit (IBr defBlock)
          pure ()
      | otherwise =
          lowerFail
            ("MstgToLlvmBitcode: non-integer PrimAlt cannot switch: "
              ++ show rt)

-- | Float case dispatch (See Note [Float Case Dispatch]): an ordered
-- @fcmp oeq@ + @condbr@ chain over the literal arms in source
-- order. Emitted in the current block; each test branches to its
-- alternative block or to the next test, and the last test falls
-- through to the default block. With no literal arms the current
-- block branches straight to the default.
emitFloatDispatch
  :: LlvmValue -> LlvmType -> [(LlvmConst, String)] -> String -> M ()
emitFloatDispatch key rt litCases defBlock = go litCases
  where
    go [] = do
      _ <- emit (IBr defBlock)
      pure ()
    go ((litC, blk) : rest) = do
      next <- fresh "case.float.next"
      cmp <- emitV (FCmp FCmpOeq rt key (ValConst litC))
      _ <- emit (ICondBr cmp blk next)
      beginBlock next
      go rest

-- | Constructor tag for a data alternative.
altTag :: Ctx -> AstIdent -> M Integer
altTag ctx ident = fst <$> findCon ctx ident

-- | Bind alternative binders for literal/default alternatives: zero
-- binders binds nothing, one binder binds the scrutinee value.
bindSimpleBinders :: (LlvmValue, LlvmType) -> [AstBinder] -> M ()
bindSimpleBinders _ [] = pure ()
bindSimpleBinders val [binder] = bindBinder binder val
bindSimpleBinders _ _ =
  lowerFail "MstgToLlvmBitcode: literal alternative with several binders"

-- | Bind data-alternative field binders from typed payload lanes:
-- pointers load from the pointer lane, all other reps from the word
-- lane. Payload @k@ corresponds to the @k@-th binder.
bindFieldBinders
  :: LlvmValue -> Int -> [AstBinder] -> M ()
bindFieldBinders _ _ [] = pure ()
bindFieldBinders obj k (binder : rest) = do
  val <- case binderReps binder of
    [] -> do
      w <- loadWord obj k
      pure (w, i64)
    [rep] -> do
      want <- eitherFail (repType rep)
      v <- loadTypedPayload obj k want
      pure (v, want)
    _ ->
      lowerFail
        "MstgToLlvmBitcode: multi-rep field binder (unboxed tuple field)"
  bindBinder binder val
  bindFieldBinders obj (k + 1) rest

-- | Struct component by index (indices are checked by callers).
structElem :: LlvmType -> Int -> LlvmType
-- See Note [Total Indexing] in 'LlvmBitcodeAst': the total lookup below
-- is the old two-sided bounds guard (@idx >= 0 && idx < length tys@)
-- with the same @i64@ fallback for out-of-range indices.
structElem (TyStruct _ tys) idx = case indexList tys idx of
  Just t -> t
  Nothing -> i64
structElem _ _ = i64

-- | Extract a struct component value.
extractComponent :: LlvmValue -> LlvmType -> Int -> M (LlvmValue, LlvmType)
extractComponent sval sty idx = do
  comp <- emitV (IExtractValue sval [idx])
  pure (comp, structElem sty idx)

-- Note [Solo Unboxed Scrutinees]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A single-alternative 'MultiAlt' unwraps one payload whose
-- representation depends on the producer, never on the 'MkSolo#'
-- spelling: runtime helpers (e.g. 'hPutStr2Builtin') return a
-- one-lane struct (bound by the 'extractComponent' path), lifted
-- applications heap-allocate the payload object ('lowerCon' keeps
-- the historical heap object for single-field unboxed
-- constructors), and foreign calls and primops returning one
-- unboxed value yield the bare scalar. 'bindSoloPayload' binds the
-- lone binder from the object payload at slot 0 ('bindFieldBinders',
-- the same slot 'lowerCon' stores) or from the scalar itself;
-- zero-binder ('MMultiAlt 0') cases bind nothing (the scrutinee was
-- already forced by 'lowerVal'). A binderless 'DefaultAlt' next to
-- the data alternative (pipeline-synthesized totality; GHC's own STG
-- carries only the data alternative) is unreachable and dropped by
-- 'soloMultiAlt'. A lifted 'FieldReps' constructor or
-- any other binder shape refuses loudly: silently binding would
-- miscompile.
-- See Note [Solo Unboxed Scrutinees] at 'bindSoloPayload',
-- 'lowerCaseVal' and 'lowerCaseTail'.
-- Note [Erased State-Tuple Projection]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A state-erased unboxed pair @(# s, x #)@ reaches the backend with the
-- state token dropped upstream, so the single remaining payload IS the
-- value (See Note [Unboxed Tuple Returns]): 'lowerCon' returns a
-- single lifted payload directly and never heap-allocates that shape.
-- The optimizer spells the fully erased pair as the single-field
-- @MkSolo# [x]@ ('MUnboxedReturn' over a 'MMultiAlt 1' case), so the
-- consumer side ('bindSoloPayload') must bind the single binder to the
-- forced scrutinee itself, never to payload lane 0. Lane 0 is the
-- token's null pointer lane here: projecting it binds word 2 of the
-- bare record instead of the value (observed live: every Tier 1-3 cell
-- segfaulted at startup in 'runBenchmark1' entry, on small inputs as
-- well as canonical sizes, with and without the trampoline slice).
-- Genuine @MkSolo#@ heap objects are different: they carry the
-- unlifted @i64@ state token, so their single binder is never lifted
-- and they keep the lane-0 projection below. The discriminator is
-- therefore the spelling plus a single lifted binder, never the
-- constructor name alone: @MkSolo#@ with one @lifted@ binder binds the
-- scrutinee, anything else projects lane 0 as before.
-- See Note [Erased State-Tuple Projection] at 'bindSoloPayload'.
bindSoloPayload :: Ctx -> AstAltCon -> (LlvmValue, LlvmType) -> [AstBinder] -> M ()
bindSoloPayload ctx con (sv, st) binders = case con of
  DataAlt ident -> case conLayoutOf ctx ident of
    Just (FieldReps _) ->
      lowerFail
        "MstgToLlvmBitcode: MultiAlt solo binds a lifted constructor"
    _ -> go (Just ident)
  _ -> go Nothing
  where
    go mIdent = case (st, binders) of
      (_, []) -> pure ()
      (TyPtr, [b])
        | isErasedStatePair mIdent b -> do
            -- State-erased solo pair (see Note [Erased State-Tuple
            -- Projection]): the forced scrutinee IS the payload, so
            -- bind it directly instead of projecting lane 0.
            obj <- forceObj sv
            bindBinder b (obj, TyPtr)
        | isAddrBinder b -> do
            -- Raw address (see Note [Address Escape Lowering]): an
            -- 'Addr#' is an unboxed pointer, never a heap object, so
            -- bind it directly exactly like the non-pointer lane
            -- below; forcing it would fault on the address itself.
            bindBinder b (sv, TyPtr)
        | otherwise -> do
            obj <- forceObj sv
            bindFieldBinders obj 0 [b]
      (_, [b]) -> bindBinder b (sv, st)
      _ ->
        lowerFail "MstgToLlvmBitcode: MultiAlt solo shape mismatch"
    -- A fully state-erased @(# s, x #)@, spelled @MkSolo# [x]@ with a
    -- single lifted binder (see Note [Erased State-Tuple
    -- Projection]): the single lifted payload IS the value itself.
    -- Genuine @MkSolo#@ heap objects carry the unlifted @i64@ state
    -- token and keep the lane-0 projection above.
    isErasedStatePair (Just ident) b =
      identName ident == "MkSolo#"
        && map repSpelling (binderReps b) == ["lifted"]
    isErasedStatePair _ _ = False
    -- A lone @Addr#@ binder (see Note [Address Escape Lowering]):
    -- the scrutinee is the address itself, never a heap object.
    isAddrBinder b = map repSpelling (binderReps b) == ["addr"]

-- | Scrutinee lowering with an expected object type for unknown
-- function applications (see Note [Expected-Type Higher-Order
-- Apply]). Anything else lowers exactly as before.
lowerScrutinee
  :: Ctx -> AstExpr -> AstAltType -> [AstAlt] -> M (LlvmValue, LlvmType)
lowerScrutinee ctx scrut alttype alts = case scrut of
  AstApp callee args
    | isBottomCallee callee || isWfcErrorTail callee args ->
        lowerBottomScrutinee ctx scrut alttype alts
  AstApp callee args -> case expectedScrutineeObject alttype alts of
    Just want -> do
      found <- lookupEnv callee
      case found of
        Just (EVVal fv TyPtr) ->
          applyClosureExpected TailNone ctx callee fv args want
        _ -> lowerVal ctx scrut
    Nothing -> lowerVal ctx scrut
  _ -> lowerVal ctx scrut

-- | A bottom callee in scrutinee position (see Note [Diagnostic
-- Bottoms] and See Note [Frozen Call Stacks and IO Errors]): the call
-- traps, so no alternative is reachable. The call still lowers first
-- (emitting the abort into the dead path), then the scrutinee value
-- is an 'undef' shaped by the lanes the alternatives bind (their
-- declared representation types), so the downstream binder and lane
-- projection match the scrutinee shape exactly. The case value
-- itself still comes from the normal (dead) alternative lowering
-- downstream, hence from the same first-alternative right-hand side
-- 'inferTypesPure' types. An empty alternative list refuses loudly.
lowerBottomScrutinee
  :: Ctx -> AstExpr -> AstAltType -> [AstAlt] -> M (LlvmValue, LlvmType)
lowerBottomScrutinee ctx scrut alttype alts = do
  _ <- lowerVal ctx scrut
  lanes <- case alttype of
    MultiAlt _ -> case alts of
      (AstAlt _ binders _ : _) ->
        mapM (eitherFail . repType) (concatMap binderReps binders)
      [] -> lowerFail
        "MstgToLlvmBitcode: bottom scrutinee with no alternatives"
    PolyAlt -> case alts of
      [AstAlt _ binders _] ->
        case concatMap binderReps binders of
          [] -> pure [TyPtr]
          reps -> mapM (eitherFail . repType) reps
      _ -> lowerFail
        "MstgToLlvmBitcode: bottom scrutinee needs one PolyAlt alternative"
    PrimAlt rep -> (: []) <$> eitherFail (repType rep)
    AlgAlt _ -> pure [TyPtr]
  let ty = tupleOf lanes
  pure (ValConstTy ty ConstUndef, ty)

-- | The payload alternative of a solo-unboxed case (see Note [Solo
-- Unboxed Scrutinees]): exactly one data alternative, plus an
-- optional binderless default the pipeline synthesizes for totality.
-- GHC's own STG carries only the data alternative for these cases
-- (verified on the canonical @read @Int@@ chain: @MkSolo#@ alone),
-- so the default is unreachable by construction and the backend
-- lowers the data path unconditionally. Anything else is 'Nothing'
-- and refuses downstream.
soloMultiAlt :: [AstAlt] -> Maybe (AstAltCon, [AstBinder], AstExpr)
soloMultiAlt [AstAlt con binders rhs] = Just (con, binders, rhs)
soloMultiAlt [AstAlt con binders rhs, AstAlt DefaultAlt [] _] =
  Just (con, binders, rhs)
soloMultiAlt [AstAlt DefaultAlt [] _, AstAlt con binders rhs] =
  Just (con, binders, rhs)
soloMultiAlt _ = Nothing

-- | Whether every alternative is a data alternative of an unboxed-sum
-- constructor (See Note [W277 Unboxed Sums and ByteArray Bulk Policy]
-- in 'MstgToLlvm'): such a 'MultiAlt' case dispatches on the marked
-- tag exactly like an 'AlgAlt' case, instead of refusing as a
-- multi-lane tuple projection.
isUnboxedSumAlts :: Ctx -> [AstAlt] -> Bool
isUnboxedSumAlts ctx alts = case alts of
  (_ : _ : _) -> all isSumAlt alts
  _ -> False
  where
    isSumAlt (AstAlt (DataAlt ident) _ _) =
      conLayoutOf ctx ident == Just (UnboxedLayout "sum")
    isSumAlt _ = False

-- | Single-lane object type pinned by a one-field-unwrap case: a
-- single-alternative case scrutinizing exactly one lifted value
-- through a data alternative ('MkSolo#'-style state-pair unwraps and
-- single-constructor projections). The scrutinee is the one-field
-- heap object the alternative binds, so an unknown function
-- application in scrutinee position must produce it.
expectedScrutineeObject :: AstAltType -> [AstAlt] -> Maybe LlvmType
expectedScrutineeObject alttype alts = case soloMultiAlt alts of
  Just (DataAlt _, [binder], _)
    | isSingleLiftedBinder binder
    , pinsHeapObject alttype -> Just TyPtr
  _ -> Nothing
  where
    isSingleLiftedBinder b = map repSpelling (binderReps b) == ["lifted"]
    pinsHeapObject (AlgAlt _) = True
    pinsHeapObject (MultiAlt 1) = True
    pinsHeapObject _ = False

-- | Value-position case: every alternative block branches to a join
-- block carrying a phi of the alternative values.
lowerCaseVal
  :: Ctx -> AstExpr -> AstBinder -> AstAltType -> [AstAlt]
  -> M (LlvmValue, LlvmType)
lowerCaseVal ctx scrut binder alttype alts = do
  (sv, st) <- lowerScrutinee ctx scrut alttype alts
  bindBinder binder (sv, st)
  case alttype of
    PolyAlt -> case alts of
      [AstAlt DefaultAlt binders rhs] -> do
        bindSimpleBinders (sv, st) binders
        lowerVal ctx rhs
      _ ->
        lowerFail "MstgToLlvmBitcode: PolyAlt needs one default alternative"
    MultiAlt arity -> case soloMultiAlt alts of
      Just (con, binders, rhs) ->
        if length binders /= fromInteger arity
          then
            lowerFail
              "MstgToLlvmBitcode: MultiAlt binder count differs from arity"
          else case st of
            TyStruct _ tys -> do
              components <- mapM (extractComponent sv st) [0 .. length tys - 1]
              mapM_ (uncurry bindBinder) (zip binders components)
              lowerVal ctx rhs
            -- See Note [Solo Unboxed Scrutinees].
            _ -> do
              bindSoloPayload ctx con (sv, st) binders
              lowerVal ctx rhs
      Nothing
        | isUnboxedSumAlts ctx alts -> do
            -- Unboxed-sum 'MultiAlt' (See Note [W277 Unboxed Sums and
            -- ByteArray Bulk Policy] in 'MstgToLlvm'): tagged switch.
            (obj, hasObj, tag) <- algScrut ctx binder (sv, st)
            assigned <- assignAltBlocks alts
            (defBlock, needsTrap) <- defaultName assigned
            tagCases <- mapM (tagCase ctx)
              [entry | entry@(_, AstAlt (DataAlt _) _ _) <- assigned]
            _ <- emit (ISwitch i64 tag defBlock tagCases)
            if needsTrap
              then trapBlock defBlock
              else pure ()
            lowerJoinedAlts ctx (sv, st) (bindAlgAlts ctx obj hasObj) assigned
        | otherwise ->
            lowerFail
              ("MstgToLlvmBitcode: MultiAlt needs exactly one alternative; got arity="
                ++ show arity ++ " alts="
                ++ take 600 (show (map altHead alts)))
      where
        altHead (AstAlt con bs _) = show con ++ "/" ++ show (length bs)
    PrimAlt rep -> do
      rt <- eitherFail (repType rep)
      key <- coerceTo (sv, st) rt
      assigned <- assignAltBlocks alts
      (defBlock, needsTrap) <- defaultName assigned
      let litCases =
            [(lit, blk) | (blk, AstAlt (LitAlt lit) _ _) <- assigned]
      caseVals <- mapM (litConstAs rt . fst) litCases
      let caseTargets = zip caseVals (map snd litCases)
      -- See Note [Float Case Dispatch].
      -- See Note [Non-Integer PrimAlt].
      emitPrimAltDispatch key rt caseTargets defBlock
      if needsTrap
        then trapBlock defBlock
        else pure ()
      lowerJoinedAlts ctx (sv, st) bindPrimAlts assigned
    AlgAlt _ -> do
      (obj, hasObj, tag) <- algScrut ctx binder (sv, st)
      assigned <- assignAltBlocks alts
      (defBlock, needsTrap) <- defaultName assigned
      tagCases <- mapM (tagCase ctx)
        [entry | entry@(_, AstAlt (DataAlt _) _ _) <- assigned]
      _ <- emit (ISwitch i64 tag defBlock tagCases)
      if needsTrap
        then trapBlock defBlock
        else pure ()
      lowerJoinedAlts ctx (sv, st) (bindAlgAlts ctx obj hasObj) assigned

-- | Bind literal/default alternative binders to the scrutinee value.
bindPrimAlts :: (LlvmValue, LlvmType) -> AstAltCon -> [AstBinder] -> M ()
bindPrimAlts scrut _ binders = bindSimpleBinders scrut binders

-- | Bind algebraic alternative binders: fields from payload slots for
-- data alternatives, the scrutinee for defaults.
bindAlgAlts :: Ctx -> LlvmValue -> Bool -> (LlvmValue, LlvmType) -> AstAltCon -> [AstBinder] -> M ()
bindAlgAlts ctx obj hasObj scrut con binders = case con of
  DataAlt ident -> do
    _ <- altTag ctx ident
    if hasObj || null binders
      then bindFieldBinders obj 0 binders
      else
        lowerFail
          "MstgToLlvmBitcode: data alternative binds fields of a tag-only scrutinee"
  DefaultAlt -> bindSimpleBinders scrut binders
  LitAlt _ ->
    lowerFail
      "MstgToLlvmBitcode: literal alternative in algebraic case"

-- | Default block name plus whether a trap block must be created.
defaultName :: [(String, AstAlt)] -> M (String, Bool)
defaultName assigned =
  case [blk | (blk, AstAlt DefaultAlt _ _) <- assigned] of
    [blk] -> pure (blk, False)
    [] -> do
      name <- fresh "case.trap"
      pure (name, True)
    _ ->
      lowerFail "MstgToLlvmBitcode: case with two default alternatives"

-- | Tag cases for the switch: data alternatives only.
tagCase :: Ctx -> (String, AstAlt) -> M (LlvmConst, String)
tagCase ctx (blk, AstAlt con _ _) = case con of
  DataAlt ident -> do
    tag <- altTag ctx ident
    pure (ConstInt i64 tag, blk)
  DefaultAlt ->
    lowerFail "MstgToLlvmBitcode: internal: default in tag cases"
  LitAlt _ ->
    lowerFail "MstgToLlvmBitcode: literal alternative in algebraic case"

-- | Algebraic scrutinee: the object pointer (when available), whether
-- payload slots exist, and the i64 tag.
algScrut
  :: Ctx -> AstBinder -> (LlvmValue, LlvmType) -> M (LlvmValue, Bool, LlvmValue)
algScrut _ctx binder (sv, st) = do
  heap <- case map repSpelling (binderReps binder) of
    ["lifted"] -> pure True
    ["boxed"] -> pure True
    _ -> pure False
  case st of
    TyInt _ -> do
      tag <- coerceTo (sv, st) i64
      pure (sv, False, tag)
    TyPtr
      | heap -> do
          obj <- forceObj sv
          tag <- loadTag obj
          pure (obj, True, tag)
      | otherwise -> do
          tag <- loadTag sv
          pure (sv, True, tag)
    _ ->
      lowerFail "MstgToLlvmBitcode: AlgAlt on unsupported scrutinee type"

-- | Lower value-position alternatives into their blocks and join
-- them with a phi in a fresh join block.
lowerJoinedAlts
  :: Ctx
  -> (LlvmValue, LlvmType)
  -> ((LlvmValue, LlvmType) -> AstAltCon -> [AstBinder] -> M ())
  -> [(String, AstAlt)]
  -> M (LlvmValue, LlvmType)
lowerJoinedAlts ctx scrut bindAlt assigned = do
  joinName <- fresh "case.join"
  results <- mapM (lowerOne joinName) assigned
  beginBlock joinName
  joinPhi joinName results
  where
    lowerOne joinName (blk, AstAlt con binders rhs) = do
      beginBlock blk
      bindAlt scrut con binders
      (v, t) <- lowerVal ctx rhs
      -- The value emerges from the current block, which differs from
      -- the alternative block when the RHS itself branches (a nested
      -- case joins in its own block before reaching this join). The
      -- phi must name the actual predecessor.
      src <- currentBlock
      _ <- emit (IBr joinName)
      pure (src, (v, t))
    joinPhi _ [] =
      lowerFail "MstgToLlvmBitcode: case without alternatives"
    joinPhi jn ((blk, (v, t)) : rest) = do
      arms <- mapM (coerceArm jn t) rest
      phi <- emitV (IPhi t ((v, blk) : arms))
      pure (phi, t)
    -- | Coerce an arm value to the join type. A same-typed arm joins
    -- directly; anything else is routed through a fresh trampoline
    -- block (the arm's trailing branch is retargeted at it), because
    -- the join block must start with the phi: the writer and LLVM
    -- reject any instruction ahead of it.
    coerceArm jn t (blk, (v, vt))
      | vt == t = pure (v, blk)
      | otherwise = do
          tramp <- fresh "case.join.tramp"
          let trampBody = do
                x <- coerceTo (v, vt) t
                _ <- emit (IBr jn)
                pure x
              -- Total strict retarget: explicit tail recursion
              -- with evaluated accumulators instead of 'foldr'.
              -- Each block is classified independently and order is
              -- preserved (build reversed, reverse once), so the
              -- result agrees with the former right fold exactly;
              -- 'found' is the OR of the per-block hits either way.
              retarget done = goRetarget done [] False
                where
                  goRetarget [] !acc !found = (reverse acc, found)
                  goRetarget (b@(LlvmBlock name insts) : rest) !acc !found
                    | name == blk = case reverse insts of
                        (IBr dst : revRest)
                          | dst == jn ->
                              goRetarget rest
                                (LlvmBlock name (reverse (IBr tramp : revRest))
                                  : acc)
                                True
                        _ -> goRetarget rest (b : acc) found
                    | otherwise = goRetarget rest (b : acc) found
          M $ \st ->
            case unM trampBody (st { stCur = tramp, stRev = [] }) of
              Left err -> Left err
              Right (x, st') ->
                let (done', hit) = retarget (stDone st')
                 in if not hit
                      then
                        Left
                          ("MstgToLlvmBitcode: internal: join edge lost for "
                             ++ blk
                          )
                      else
                        -- Finalize whatever block the coercion left
                        -- open: usually the trampoline itself, but a
                        -- representation-crossing coercion ('unboxTo')
                        -- opens its own check blocks and leaves its
                        -- join block open (already terminated onto the
                        -- module join by 'trampBody').
                        let openBlock =
                              LlvmBlock (stCur st') (reverse (stRev st'))
                            -- 'stDone' is newest-first and 'retarget'
                            -- is order-preserving, so the freshly
                            -- finalized block conses on (see Note
                            -- [B3 LLVM Emit Perf]).
                            st'' =
                              st'
                                { stCur = stCur st
                                , stRev = stRev st
                                , stDone = openBlock : done'
                                }
                         in Right ((x, stCur st'), st'')

-- ---------------------------------------------------------------------------
-- * Value and tail expressions
-- ---------------------------------------------------------------------------

-- Note [Tail-Call Fastcc Continuation Jumps]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Self-tail-recursive top-level functions lower to SSA phi backedge
-- loops; every other tail call must still hold O(1) native stack or
-- deep mutual recursion (100k+ iterations) overflows it
-- ('INV-STACK-001', 'INV-STACK-004'). Direct tail-position calls
-- ('lowerDirectTail') pick their jump shape by register and overflow
-- layout, so saturated worker loops through local join points (which
-- no single-function phi loop covers) also hold O(1) stack:
--
-- * A uniform-signature direct callee (identical register parameters
--   and result, so the LLVM verifier accepts a guaranteed tail call)
--   with no packed @%overflow@ parameters lowers to @musttail@,
--   holding O(1) stack without any RTS bounce.
-- * A register-only callee (no @%overflow@ parameters) with a
--   differing parameter list but the same result lowers to a @tail@
--   hint: only registers cross the jump, so no caller-stack address
--   can dangle wherever the backend honors it.
-- * A spilling callee whose overflow layout matches the caller's
--   reuses the caller's incoming @ptr %overflow@ slot as loop
--   scratch: the next lanes are stored there ('storeOverflowArgs')
--   and the same pointer crosses a @musttail@ jump (the
--   'lowerLoopFun' backedge trick, generalized to cross-function
--   same-layout tail calls). Sound: the slot names ancestor-owned
--   memory that outlives the jump, the caller is dead past the jump,
--   and every reader consumed the lanes at entry, so no live reader
--   observes the overwrite.
-- * Any other spilling callee heap-allocates its overflow struct
--   ('heapOverflowArgs': one libc-'malloc' cell, sized at 8 bytes
--   per lane, which always covers the backend's scalar lanes) and
--   crosses by @musttail@ when the parameter counts verify, else by
--   @tail@ hint. Heap memory outlives the jump, so no caller-stack
--   address crosses; one small allocation per call keeps O(1)
--   native stack with heap growth linear in tail-call count (freed
--   at process exit), matching this backend's existing per-iteration
--   constructor traffic.
--
-- Any other tail-position direct call ('lowerDirectTail' fallback),
-- closure-dispatch call ('dispatchApply' tail mode, whose arms
-- return directly with no join block), trampoline call
-- ('emitApplyTramp', always directly returned) and trampoline-arm
-- call ('emitApplyCall' in tail mode) carries the @tail@ marker: a
-- pure optimization hint the backend honors with a jump wherever
-- the shape allows (and silently ignores elsewhere), so it can
-- never change semantics. The bounded direct-depth fuel counter
-- keeps ticking in the fallback path, accounting-only until the
-- top-level scheduler loop exists.
--
-- A tail call (hint or guarantee) hands the callee the caller's stack
-- frame when the backend acts on it, so no caller-stack address may
-- cross one. The packed @%overflow@ struct built by 'callWith' is
-- caller-allocated ('buildOverflowStruct' uses 'alloca'); passing
-- its address across a frame-reusing jump leaves the callee reading
-- clobbered stack (its own spills land on the popped frame first),
-- miscompiling to nondeterministic garbage. That is why spilling
-- tail shapes never forward the 'callWith' alloca: they either reuse
-- the incoming slot (same layout) or a heap cell (any other layout).
-- Value-position calls ('callWith' via 'directCall') keep the old
-- demotion ('tailKindFor' drops the marker for spilling shapes).
-- Purely a codegen-safety discipline, never a semantics change.
--
-- Value-position calls always carry 'TailNone': identical codegen to
-- before on every non-tail path.
-- See Note [Tail-Call Fastcc Continuation Jumps] at 'callWith',
-- 'lowerAppPlain', 'emitApplyTramp', 'dispatchApply',
-- 'lowerDirectTail', 'tailCallActuals', 'finishDirectTail' and
-- 'heapOverflowArgs'.
--
-- | Value-position expression: produces an SSA value in the current block.
-- A nullary application is a variable reference, not a call.
lowerVal :: Ctx -> AstExpr -> M (LlvmValue, LlvmType)
lowerVal ctx expr = case expr of
  AstApp callee [] -> do
    found <- lookupEnv callee
    case found of
      -- A zero-argument call supplies only the callee's captured
      -- leading parameters (no explicit actuals): this is exactly a
      -- jump to a nullary local function or join point. Packed
      -- captures ride the overflow struct ('callWith' packs them, the
      -- callee unpacks them per See Note [Spilled Capture Environment]),
      -- so only the no-explicit-arguments shape matters, never the
      -- register budget. Anything else (a function expecting explicit
      -- arguments) stays a loud 'lowerVar' refusal, as before.
      Just (EVFun name sig freevals)
        | sigUserRegs sig ++ sigOverflow sig == map snd freevals ->
            callWith TailNone ctx name sig freevals
      -- Nullary base-library calls (division error helpers) lower
      -- through the builtin table; anything else stays a loud
      -- 'lowerVar' refusal, as before.
      _ -> do
        builtin <- lowerBuiltinApp ctx callee []
        case builtin of
          Just lowered -> pure lowered
          Nothing -> lowerVar callee
  AstApp callee args -> lowerApp TailNone ctx callee args
  -- A string literal in value position denotes the same interned
  -- read-only global as in argument position ('internString'): GHC
  -- floats 'Addr#'-typed string literals (notably 'unpackCString#'
  -- call sites) into lets whose bound variable is used as a value.
  AstLit (StringLiteral bytes) -> internString bytes
  AstLit lit -> eitherFail (litConst lit)
  AstCon con args _ -> lowerCon ctx con args
  AstOp op args reps tycon -> do
    retTys <- mapM (eitherFail . repType) reps
    case op of
      -- See 'keepAliveRaw': the continuation is a raw reference, so
      -- it dispatches before argument lowering (like the other raw
      -- primops below): lowering it first would resolve references
      -- the raw lowering never needs.
      PrimOp "keepAlive#" -> keepAliveRaw ctx args retTys
      -- See Note [Exceptions Are Uncatchable]: 'catch#' discards its
      -- handler without lowering it, and the masking primops run
      -- their action inline; all three take raw references, so they
      -- dispatch before argument lowering (lowering the handler
      -- first would refuse programs whose handler names a library
      -- closure with no definition in the link unit).
      PrimOp "catch#" -> catchRaw ctx args retTys
      PrimOp "maskAsyncExceptions#" -> maskRaw ctx args retTys
      PrimOp "unmaskAsyncExceptions#" -> maskRaw ctx args retTys
      -- See Note [STM Transactions Run Inline]: 'atomically#' runs
      -- its STM action inline and 'catchSTM#' runs its action and
      -- discards its handler (never lowered); both take raw
      -- references, so they dispatch before argument lowering like
      -- 'catch#' (lowering a handler naming a library closure with
      -- no definition in the link unit would refuse a program that
      -- can never invoke it).
      PrimOp "atomically#" -> atomicallyRaw ctx args retTys
      PrimOp "catchSTM#" -> catchSTMRaw ctx args retTys
      -- See Note [Threads and Blocking MVars]: 'fork#' spawns a real
      -- thread through raw references (see 'forkRaw'), so it
      -- dispatches before argument lowering like the other raw
      -- primops.
      PrimOp "fork#" -> forkRaw ctx args retTys
      _ -> do
        actuals <- mapM lowerArg args
        case op of
          PrimOp name -> lowerPrimop ctx name actuals retTys tycon
          PrimCall label unit ->
            lowerFail
              ("MstgToLlvmBitcode: primcall unsupported: " ++ label
                ++ " (" ++ unit ++ ")")
          ForeignDynamic _ _ ->
            lowerFail "MstgToLlvmBitcode: foreign dynamic calls unsupported"
          ForeignStatic conv safety label isFunc
            | isMonotonicClockCall conv safety label isFunc args retTys ->
                -- See Note [Monotonic Clock Foreign Calls].
                clockMonotonicBuiltin retTys
            | otherwise ->
                foreignStaticCall conv safety label isFunc args retTys
  AstCase scrut binder alttype alts -> lowerCaseVal ctx scrut binder alttype alts
  AstLet rec binds body -> do
    lowerLetBinds ctx rec binds
    lowerVal ctx body
  AstLetNoEscape rec binds body -> do
    lowerLetBinds ctx rec binds
    lowerVal ctx body
  AstTick _ body -> lowerVal ctx body

-- | Tail-position expression inside a loop-mode function: every path
-- ends the current block with a return or a loop backedge branch.
lowerTail :: Ctx -> AstIdent -> Sig -> AstExpr -> M ()
lowerTail ctx self sig expr = case expr of
  AstTick _ body -> lowerTail ctx self sig body
  AstLet rec binds body -> do
    lowerLetBinds ctx rec binds
    lowerTail ctx self sig body
  AstLetNoEscape rec binds body -> do
    lowerLetBinds ctx rec binds
    lowerTail ctx self sig body
  AstCase scrut binder alttype alts ->
    lowerCaseTail ctx self sig scrut binder alttype alts
  AstApp callee args -> do
    loop <- getLoop
    case loop of
      Just info
        | callee == self -> do
            actuals <- mapM lowerArg args
            let full = sigUserRegs sig ++ sigOverflow sig
            if length actuals /= length full
              then lowerFail
                ("MstgToLlvmBitcode: self tail call arity differs from parameters")
              else pure ()
            coerced <- mapM (uncurry coerceTo') (zip actuals full)
            let (keptU, ovfU) =
                  splitAt (length (sigUserRegs sig)) coerced
            capVs <- if sigCap sig then (: []) <$> capActual else pure []
            case sigOverflow sig of
              [] -> pure ()
              _ -> do
                triple <- getTriple
                storeOverflowArgs sig
                  (ValArg (targetFastccGprLimit triple - 1)) ovfU
            current <- currentBlock
            recordBackedge current (capVs ++ keptU)
            _ <- emit (IBr (liHdr info))
            pure ()
      _ | null args -> case expr of
        -- A bottom tail never produces a value: return the expected
        -- type's 'undef' in the dead continuation block (see
        -- 'isBottomCallee'). Anything else reuses 'lowerVal', which
        -- already encodes the bare-variable-versus-nullary-function
        -- decision, and returns.
        AstApp bottomCallee _ | isBottomCallee bottomCallee -> do
          _ <- lowerVal ctx expr
          retBottom (sigRet sig)
        AstApp joinCallee [] -> do
          -- A tail-position jump to a known local function (a join
          -- continuation such as a worker loop's @$j@ exits) is a
          -- genuine tail call, not a value: route it through
          -- 'lowerDirectTail' so it carries @musttail@ or a @tail@
          -- hint instead of consuming a native frame per iteration
          -- (See Note [Tail-Call Fastcc Continuation Jumps]).
          -- Unknown callees keep the value-position lowering below.
          foundJoin <- lookupEnv joinCallee
          case foundJoin of
            Just (EVFun _ joinSig joinVals)
              | sigRet joinSig == sigRet sig
                && map snd joinVals
                  == sigUserRegs joinSig ++ sigOverflow joinSig ->
                lowerDirectTail ctx self sig joinCallee []
            _ -> do
              (v, t) <- lowerVal ctx expr
              out <- coerceTo (v, t) (sigRet sig)
              _ <- emit (IRet (Just (sigRet sig, out)))
              pure ()
        _ -> do
          (v, t) <- lowerVal ctx expr
          out <- coerceTo (v, t) (sigRet sig)
          _ <- emit (IRet (Just (sigRet sig, out)))
          pure ()
      _ -> lowerDirectTail ctx self sig callee args
  _ -> do
    (v, t) <- lowerVal ctx expr
    out <- coerceTo (v, t) (sigRet sig)
    _ <- emit (IRet (Just (sigRet sig, out)))
    pure ()
  where
    coerceTo' (v, t) want = coerceTo (v, t) want

-- | Store packed overflow arguments into an overflow allocation
-- (the caller's struct, or the incoming @ptr %overflow@ reused as
-- loop scratch): lane @i@ lands at struct index @i@.
storeOverflowArgs :: Sig -> LlvmValue -> [LlvmValue] -> M ()
storeOverflowArgs sig slot vals = do
  if length vals /= length (sigOverflow sig)
    then lowerFail "MstgToLlvmBitcode: internal: overflow arity drift"
    else pure ()
  let sty = overflowStructTy sig
      store (idx, val) = do
        addr <-
          emitV
            (IGetElementPtr True sty slot
              [intConst i64 0, intConst i32 (fromIntegral idx)])
        _ <- emit (IStore val addr Nothing False)
        pure ()
  mapM_ store (zip [0 :: Int ..] vals)

-- | Capability-forwarding actuals for a direct tail call (see Note
-- [Tail-Call Fastcc Continuation Jumps]): captured values plus
-- explicit arguments coerced to the callee's user slots, split into
-- the leading '%cap', register lanes, and overflow lanes.
tailCallActuals
  :: Sig -> [(LlvmValue, LlvmType)] -> [AstArg] -> M ([LlvmValue], [LlvmValue], [LlvmValue])
tailCallActuals calleeSig freevals args = do
  actuals <- mapM lowerArg args
  let given = freevals ++ actuals
      full = sigUserRegs calleeSig ++ sigOverflow calleeSig
  if length given /= length full
    then lowerFail
      ("MstgToLlvmBitcode: tail call arity differs from parameters")
    else pure ()
  coerced <- mapM (uncurry coerceTo') (zip given full)
  let (keptU, ovfU) =
        splitAt (length (sigUserRegs calleeSig)) coerced
  capVs <- if sigCap calleeSig then (: []) <$> capActual else pure []
  pure (capVs, keptU, ovfU)
  where
    coerceTo' (v, t) want = coerceTo (v, t) want

-- | Emit a direct tail call and return its value directly (the
-- @musttail@ discipline: the call value, or nothing for @void@,
-- flows straight into @ret@). User callees are @tailcc@ (See Note
-- [W273 Tailcc Mutual Recursion and Frame Invariants] in
-- 'MstgToLlvm'), and @canonicalizeModule@ rewrites the call to the
-- callee definition's convention regardless; see Note [Tail-Call
-- Fastcc Continuation Jumps]. Direct-worker shapes are pinned by
-- 'isDirectWorkerSig' (See Note [W278 Direct Fastcc Workers]).
-- Note [W291 Direct Tail Fastcc Demotion]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'finishDirectTail' serves user-code tail jumps, whose frames are
-- all @tailcc@, but it hardcoded both the call convention (@CCTail@)
-- and the requested marker. A callee pinned @fastcc@ in the
-- prototype table (a direct worker or runtime helper reached by
-- 'lowerDirectTail') canonicalizes to a @musttail@ @fastcc@ call
-- inside a @tailcc@ frame -- exactly the mixed pair LLVM 21 rejects
-- -- and only the late frame audit refused it. The call now spells
-- the callee's own convention ('resolveTailCalleeCc': prototype
-- table first, then the direct-worker fallback) and a @musttail@
-- marker demotes to the @tail@ hint unless it agrees with the
-- enclosing frame ('keepMusttailForFrame'); semantics never change,
-- the guaranteed jump simply becomes a hinted one.

-- | Calling convention for a direct tail jump to one callee: the
-- prototype table's pinned convention when present, else @fastcc@
-- for an unboxed direct-worker signature and @tailcc@ for a user
-- function (See Note [W291 Direct Tail Fastcc Demotion]).
resolveTailCalleeCc :: Maybe CallConv -> Bool -> CallConv
resolveTailCalleeCc (Just cc) _ = cc
resolveTailCalleeCc Nothing True = CCFast
resolveTailCalleeCc Nothing False = CCTail

-- | Keep a @musttail@ marker only when callee and enclosing-frame
-- conventions agree; every other marker passes through unchanged
-- (See Note [W291 Direct Tail Fastcc Demotion]).
keepMusttailForFrame :: CallConv -> CallConv -> TailKind -> TailKind
keepMusttailForFrame frameCc calleeCc tk
  | tk == TailMustTail && calleeCc /= frameCc = TailCall
  | otherwise = tk

finishDirectTail :: Ctx -> TailKind -> Sig -> String -> [LlvmValue] -> M ()
finishDirectTail ctx tk calleeSig name argVals = do
  let funTy =
        TyFun (sigRet calleeSig) (sigParams calleeSig) False
      calleeCc = resolveTailCalleeCc
        (cfpCC <$> Map.lookup name (ctxProtos ctx))
        (isDirectWorkerSig calleeSig)
      call =
        ICall (keepMusttailForFrame CCTail calleeCc tk) calleeCc
          funTy (ValGlobal name) argVals []
  if sigRet calleeSig == TyVoid
    then do
      _ <- emit call
      _ <- emit (IRet Nothing)
      pure ()
    else do
      val <- emitV call
      _ <- emit (IRet (Just (sigRet calleeSig, val)))
      pure ()

-- | Heap-allocate a spilling callee's overflow argument struct for a
-- tail call (See Note [Tail-Call Fastcc Continuation Jumps]): one
-- libc-'malloc' cell holding the overflow lanes in declaration
-- order. Every backend lane is at most 8 bytes wide with at most
-- 8-byte alignment ('repType'), so 8 bytes per lane always covers
-- the struct; heap memory outlives the frame-reusing jump, so no
-- caller-stack address crosses it.
heapOverflowArgs :: Sig -> [LlvmValue] -> M LlvmValue
heapOverflowArgs calleeSig ovfU = do
  let nLanes = length (sigOverflow calleeSig)
      bytes = intConst i64 (8 * toInteger nLanes)
  heap <-
    emitV
      (ICall TailNone CCC (TyFun TyPtr [i64] False)
        (ValGlobal "malloc")
        [bytes]
        [])
  storeOverflowArgs calleeSig heap ovfU
  pure heap

-- | Tail-position direct call (ADR 0033 mitigation 1): the jump shape
-- follows the register/overflow table in Note [Tail-Call Fastcc
-- Continuation Jumps]. A @musttail@ call hands the callee the
-- caller's stack frame, so no caller-stack address may cross it:
-- uniform register-only shapes carry @musttail@, same-layout
-- spilling shapes reuse the caller's incoming @%overflow@ slot, and
-- any other spilling shape heap-allocates its struct. Any remaining
-- cross-function tail call decrements the bounded
-- 'capDirectDepthInit' fuel ('INV-STACK-004') and lowers to a direct
-- call plus return: the marker is a pure hint, so semantics never
-- change while eligible shapes (direct self/mutual recursion,
-- closure dispatch) compile to jumps.
lowerDirectTail
  :: Ctx -> AstIdent -> Sig -> AstIdent -> [AstArg] -> M ()
lowerDirectTail ctx _self sig callee args = do
  found <- lookupEnv callee
  target <- case found of
    Just (EVFun name calleeSig freevals) ->
      pure (Just (name, calleeSig, freevals))
    _ -> case lookup callee (ctxTops ctx) of
      Just (EVFun name calleeSig freevals) ->
        pure (Just (name, calleeSig, freevals))
      _ -> pure Nothing
  case target of
    Just (name, calleeSig, freevals)
      | sigParams calleeSig == sigParams sig
        && sigRet calleeSig == sigRet sig
        -- A @musttail@ call hands the callee the caller's stack
        -- frame, so no caller-stack address may cross it. The packed
        -- @%overflow@ struct built by 'callWith' is caller-allocated
        -- ('buildOverflowStruct' uses 'alloca'), hence spilling tail
        -- shapes take the branches below instead (see Note
        -- [Tail-Call Fastcc Continuation Jumps]).
        && null (sigOverflow calleeSig) -> do
          (capVs, keptU, _) <- tailCallActuals calleeSig freevals args
          -- An unboxed direct-worker pair (See Note [W278 Direct
          -- Fastcc Workers] in 'MstgToLlvm', 'isDirectWorkerSig')
          -- takes the same static-global @musttail@ jump with no
          -- closure allocation; user callees stay @tailcc@ here and
          -- the @fastcc@ helpers emit through 'lowerDirectWorkerSeq'.
          finishDirectTail ctx (tailKindFor calleeSig TailMustTail) calleeSig name
            (capVs ++ keptU)
    Just (name, calleeSig, freevals)
      | sigRet calleeSig == sigRet sig
        && null (sigOverflow calleeSig) -> do
          -- Register-only callee with differing parameters: only
          -- registers cross, so a @tail@ hint is sound (see Note
          -- [Tail-Call Fastcc Continuation Jumps]).
          (capVs, keptU, _) <- tailCallActuals calleeSig freevals args
          finishDirectTail ctx TailCall calleeSig name (capVs ++ keptU)
    Just (name, calleeSig, freevals)
      | sigRet calleeSig == sigRet sig
        && not (null (sigOverflow calleeSig))
        && sigOverflow calleeSig == sigOverflow sig -> do
          -- Same overflow layout as the caller: store the next lanes
          -- into the caller's incoming @ptr %overflow@ slot
          -- (ancestor-owned memory that outlives the jump). The slot
          -- is the caller's trailing register parameter ('mkSig'
          -- packs exactly there). Crossing by @musttail@ additionally
          -- demands positional agreement with the caller's parameters
          -- (the verifier's @musttail@ prototype rule: a guaranteed
          -- tail call needs identical parameter lists, and the rule
          -- applies across functions, not just to self recursion), so
          -- the jump keeps @musttail@ only under full agreement and
          -- falls back to a @tail@ hint otherwise (see Note
          -- [Tail-Call Fastcc Continuation Jumps]).
          (capVs, keptU, ovfU) <- tailCallActuals calleeSig freevals args
          let incoming = ValArg (length (sigParams sig) - 1)
          storeOverflowArgs calleeSig incoming ovfU
          let tk =
                if sigParams calleeSig == sigParams sig
                  then TailMustTail
                  else TailCall
          finishDirectTail ctx tk calleeSig name
            (capVs ++ keptU ++ [incoming])
    Just (name, calleeSig, freevals)
      | sigRet calleeSig == sigRet sig
        && not (null (sigOverflow calleeSig)) -> do
          -- Any other spilling callee: heap-allocate the overflow
          -- struct so no caller-stack address crosses the jump, then
          -- @musttail@ when the counts verify, else a @tail@ hint
          -- (See Note [Tail-Call Fastcc Continuation Jumps]).
          (capVs, keptU, ovfU) <- tailCallActuals calleeSig freevals args
          heap <- heapOverflowArgs calleeSig ovfU
          let tk =
                if sigParams calleeSig == sigParams sig
                  then TailMustTail
                  else TailCall
          finishDirectTail ctx tk calleeSig name (capVs ++ keptU ++ [heap])
    _ -> do
      tickDirectDepth
      emitStackBound CcDirect True
      -- An unknown function value in tail position must produce the
      -- enclosing return (see Note [Expected-Type Higher-Order
      -- Apply]); anything else lowers exactly as before.
      case found of
        Just (EVVal fv TyPtr) -> do
          -- Tail-mode dispatch returns through exactly one arm (or
          -- traps) and yields a dead value: the block is terminated,
          -- so nothing further is emitted (see Note [Tail-Call
          -- Fastcc Continuation Jumps]). Tail mode needs a real
          -- application: this branch is unreachable on nullary
          -- applications (handled by the value/return guard above).
          _ <- applyClosureExpected TailCall ctx callee fv args (sigRet sig)
          pure ()
        _ -> do
          (v, t) <- lowerApp TailCall ctx callee args
          -- A bottom tail never produces a value (see 'isBottomCallee'
          -- and 'isWfcErrorTail').
          if isBottomCallee callee || isWfcErrorTail callee args
            then retBottom (sigRet sig)
            else do
              out <- coerceTo (v, t) (sigRet sig)
              _ <- emit (IRet (Just (sigRet sig, out)))
              pure ()

currentBlock :: M String
currentBlock = M $ \st -> Right (stCur st, st)

-- ---------------------------------------------------------------------------
-- * Let bindings (outlining)
-- ---------------------------------------------------------------------------

-- | One captured free variable for outlining: a plain value word, or a
-- local function captured by code name plus its leading-argument
-- values (which are live at the capture site, so no transitive
-- closure is needed). Function captures used to be silently dropped,
-- which broke any thunk or nested function calling a local function
-- (e.g. a @let-no-escape@ worker called from a thunk body): the call
-- site then failed with @unknown callee@.
data Capture
  = CapVal AstIdent (LlvmValue, LlvmType)
  | CapFun AstIdent String Sig [(LlvmValue, LlvmType)]

-- | Leading-parameter slots one capture occupies: a value is one
-- slot; a function contributes its leading-argument values (calls go
-- through the code global, so no address slot is needed).
captureSlots :: Capture -> [(LlvmValue, LlvmType)]
captureSlots (CapVal _ vt) = [vt]
captureSlots (CapFun _ _ _ vals) = vals

-- | Leading-parameter types one capture occupies.
captureTypes :: Capture -> [LlvmType]
captureTypes = map snd . captureSlots

-- | A recursive-group member prepared for outlining.
data Member = Member
  { mBinder :: AstBinder
  , mCode :: String
  , mSig :: Sig
  , mRetTys :: [LlvmType]
  , mFree :: [Capture]
  , mArgs :: [AstBinder]
  , mBody :: AstExpr
  , mThunk :: Bool
  }

-- | Single-rep binder type. A binder with no reps is STG's zero-width
-- @void@ formal: it carries no information and is never inspected, so
-- it takes a dummy word slot. Callers pass 'voidDummy' for it, which
-- keeps every call arity uniform with no erasure masks. Functions
-- whose formals are all void stay functions (distinct from
-- no-formal thunks, which are memoized).
argRepType :: AstBinder -> M LlvmType
argRepType binder
  | null (binderReps binder) = pure i64
  | otherwise = eitherFail (singleRepType (binderReps binder))

-- | Dummy word for zero-width @void@: carries no information and is
-- never inspected by any construct this lowering supports.
voidDummy :: LlvmValue
voidDummy = intConst i64 0

-- | The compiler-known unboxed-void value: referenced, never bound,
-- wherever STG passes the dummy argument of a void-formal function.
-- The pinned frontend emits two spellings for the zero-width void
-- actual: @void#@ (@GHC.Internal.Prim@) and @(##)@
-- (@GHC.Internal.Types@, used for GHC-generated pattern-match
-- fallthrough closures applied to a void argument). The identity match
-- is exact (unit, module, namespace and name), so user code -- which
-- lives in unit @main@ -- can never collide with it. Anything else
-- unbound is still refused loudly.
isVoidPrim :: AstIdent -> Bool
isVoidPrim ident =
  identEntity ident == BindingEntity
    && identUnit ident == Just "ghc-internal"
    && identNamespace ident == "v"
    && identParent ident == Nothing
    && identOrdinal ident == Nothing
    && case (identModule ident, identName ident) of
      (Just "GHC.Internal.Prim", "void#") -> True
      (Just "GHC.Internal.Types", "(##)") -> True
      _ -> False

-- | The compiler-known unlifted state token ('State# RealWorld').
-- Like every state token in this lowering it is an opaque null
-- pointer, never inspected. Only the erased shape is supported: any
-- other use is refused loudly by the surrounding construct.
isRealWorldPrim :: AstIdent -> Bool
isRealWorldPrim ident =
  identEntity ident == BindingEntity
    && identUnit ident == Just "ghc-internal"
    && identModule ident == Just "GHC.Internal.Prim"
    && identNamespace ident == "v"
    && identName ident == "realWorld#"
    && identParent ident == Nothing
    && identOrdinal ident == Nothing

-- | Whether an identifier names the given compiler-known base
-- binding in unit @ghc-internal@. The exact (unit, module,
-- namespace, name) match keeps user code -- which lives in unit
-- @main@ -- from ever colliding with it.
isBaseFn :: AstIdent -> String -> String -> Bool
isBaseFn ident modName target =
  identEntity ident == BindingEntity
    && identUnit ident == Just "ghc-internal"
    && identModule ident == Just modName
    && identNamespace ident == "v"
    && identName ident == target

-- | Version-tolerant variant of 'isBaseFn' for GHC-generated
-- specialization workers (See Note [Read-Int Token Lowering]): GHC
-- numbers '$w$sreadNumber<N>', '$fReadInt<N>' and 'readEither<N>'
-- per module, so the pinned '@...2@'\/'@...7@'\/'@...8@' spellings
-- only match modules whose specialization census happens to agree.
-- The stem (plus an all-digit version suffix, possibly empty) keeps
-- user code -- which lives in unit @main@ -- from ever colliding,
-- while the surrounding guards (dictionary instance, precision
-- shape, continuation module) still select exactly the intended
-- chain: an 'Integer'\/'Double' worker carries a different
-- dictionary stem and falls through to the honest refusal.
isVersionedBaseFn :: String -> String -> AstIdent -> Bool
isVersionedBaseFn modName stem ident =
  identEntity ident == BindingEntity
    && identUnit ident == Just "ghc-internal"
    && identModule ident == Just modName
    && identNamespace ident == "v"
    && identParent ident == Nothing
    && identOrdinal ident == Nothing
    && (identName ident == stem
        || (stem `isPrefixOf` identName ident
            && not (null rest) && all isDigit rest))
  where
    rest = drop (length stem) (identName ident)

-- | Digit-suffixed-only variant of 'isVersionedBaseFn' for callee
-- sites where the bare stem also names a real base function: the
-- general full-consumption filter must only match 'readEither<N>'
-- workers, never a partial application of 'readEither' itself (which
-- takes a dictionary plus a string, so a one-argument pap would
-- otherwise miscompile as a filter over a pair list).
isSuffixedBaseFn :: String -> String -> AstIdent -> Bool
isSuffixedBaseFn modName stem ident =
  identEntity ident == BindingEntity
    && identUnit ident == Just "ghc-internal"
    && identModule ident == Just modName
    && identNamespace ident == "v"
    && identParent ident == Nothing
    && identOrdinal ident == Nothing
    && stem `isPrefixOf` identName ident
    && not (null rest)
    && all isDigit rest
  where
    rest = drop (length stem) (identName ident)

-- | A library function identity that ignores the package version:
-- 'identUnit' carries the full installed version (observed
-- @"bytestring-0.12.2.0"@ for 'Data.ByteString'), which rots across
-- pins, while the (module, name) pair identifies the function. Used
-- only for diagnostic bottoms outside 'ghc-internal' (see Note
-- [Diagnostic Bottoms]); the entity\/namespace checks keep
-- constructors and locals from ever matching.
isExtFn :: AstIdent -> String -> String -> Bool
isExtFn ident modName target =
  identEntity ident == BindingEntity
    && identModule ident == Just modName
    && identNamespace ident == "v"
    && identName ident == target

-- | The exception-raising 'IO' bottoms (see Note [Frozen Call Stacks
-- and IO Errors]): 'GHC.Internal.IO.Exception.ioError', its worker
-- 'ioError1' and the underlying 'ioException' raiser (which the
-- workers unfold to) raise the given 'IOException'. The supported
-- fragment has no exception handlers, so a taken path traps instead
-- of continuing with a fabricated value. Matching is by exact name:
-- the digit-suffixed lookalikes ('ioError2'..'ioError5',
-- 'ioException1'..'ioException4') are 'SrcLoc'\/'[Char]'\/'Addr#'
-- allocation-site CAFs, never callees, so a version-tolerant stem
-- match would mistake data for a raise.
isIoErrorFn :: AstIdent -> Bool
isIoErrorFn f =
  isBaseFn f "GHC.Internal.IO.Exception" "ioError"
    || isBaseFn f "GHC.Internal.IO.Exception" "ioError1"
    || isBaseFn f "GHC.Internal.IO.Exception" "ioException"

-- | A 'withFrozenCallStack' application whose body is an 'ioError'
-- raise (See Note [Frozen Call Stacks and IO Errors]): the frozen
-- evidence supplies the body's own evidence argument, so the whole
-- application traps exactly like the 'ioError' bottom itself. Any
-- other body shape refuses loudly at lowering ('withFrozenCallStack'
-- is the identity, but the frozen evidence cannot be materialized
-- for bodies that must observe it).
isWfcErrorTail :: AstIdent -> [AstArg] -> Bool
isWfcErrorTail callee args =
  isBaseFn callee "GHC.Internal.Stack" "withFrozenCallStack"
    && case args of
      (_ : AstVar f : _) -> isIoErrorFn f
      _ -> False

-- | Bottom callees (See Note [Diagnostic Bottoms] and the
-- division-error helpers): calls that trap and never produce a value.
-- A tail call to one returns the expected type's 'undef' in the dead
-- continuation block (see 'retBottom') instead of coercing the
-- placeholder the value-position lowering produces.
isBottomCallee :: AstIdent -> Bool
isBottomCallee callee =
  isBaseFn callee "GHC.Internal.Real" "divZeroError"
    || isBaseFn callee "GHC.Internal.Real" "overflowError"
    || isBaseFn callee "GHC.Internal.Err" "errorWithoutStackTrace"
    || isBaseFn callee "GHC.Internal.Err" "error"
    || isBaseFn callee "GHC.Internal.System.Exit" "exitFailure"
    || isIoErrorFn callee
    || isBaseFn callee "GHC.Internal.Control.Exception.Base" "patError"
    || isBaseFn callee "GHC.Internal.Control.Monad.Fail" "$fMonadFailIO_$cfail"
    || isExtFn callee "Data.ByteString" "moduleError"

-- | Terminate a dead bottom tail with the expected type's 'undef' (a
-- bare return for @void@). The callee already trapped
-- ('lowerVal'/'lowerApp' emitted the abort into the dead path), so no
-- value is ever observed; the 'undef' only satisfies the
-- terminator's type, which 'coerceTo' cannot conjure from the
-- single-lane placeholder (notably for multi-lane pair returns).
retBottom :: LlvmType -> M ()
retBottom ret
  | ret == TyVoid = do
      _ <- emit (IRet Nothing)
      pure ()
  | otherwise = do
      _ <- emit (IRet (Just (ret, ValConstTy ret ConstUndef)))
      pure ()

-- | Nullary base constants that the constructor table does not carry:
-- statically-allocated 'Char'/'Int' values GHC floats for 'Show'
-- rendering. Anything else stays a loud unknown-identifier failure.
baseConst :: AstIdent -> Maybe (LlvmValue, LlvmType)
baseConst ident
  | isBaseFn ident "GHC.Internal.Show" "$fShowCallStack2" =
      Just (ValConst (ConstInt i32 41), i32)
  | isBaseFn ident "GHC.Internal.Show" "$fShowCallStack3" =
      Just (ValConst (ConstInt i32 40), i32)
  | isBaseFn ident "GHC.Internal.Show" "$fShowModule2" =
      Just (intConst i64 0, i64)
  | isBaseFn ident "GHC.Internal.Float" "$fShowDouble_ds" =
      Just (ValConst (ConstInt i32 45), i32)
  | otherwise = Nothing

-- | Tuple of result types: one value stays scalar, several become a
-- struct (post-unarise unboxed tuples and state pairs).
tupleOf :: [LlvmType] -> LlvmType
tupleOf [t] = t
tupleOf ts = TyStruct False ts

-- Note [Case-Binder Capture Completion]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A nested closure (@let@\/@let-no-escape@ thunk or function) is
-- outlined to direct @fastcc@ code whose only inputs are its
-- captured free variables plus explicit parameters: the outlined
-- body starts from 'ctxTops' ('withFuncBody'), so every locally
-- bound name the body references must arrive as a capture. The
-- declared @free@ list comes from the producer pipeline and is
-- occasionally stale: a case-scrutinee binder (GHC's @ds@\/@ds1@
-- default binders, e.g. the @sieve (p : xs)@ spine matched in
-- @thunk-sieve@ and @wheel-sieve1@) referenced inside a nested
-- thunk\/@let@\/@lam@ is live in the enclosing environment
-- ('lowerCaseVal' binds it before lowering alternatives) but
-- missing from the declared list, so outlining refused loudly
-- (@free variable not in scope@) instead of capturing it.
--
-- 'completedNames' repairs the missing side generally, with no
-- binder-name special-casing: the body's own syntactic free
-- variables ('freeInExpr', which mirrors lowering's binding
-- structure exactly -- closure parameters, the case scrutinee
-- binder plus alternative binders, let\/let-no-escape binders, and
-- nested closure parameters are removed) resolve best-effort
-- ('resolveCompleted'), dropping names that resolve without an
-- environment entry (zero-width @void@ actuals, erased state
-- tokens, nullary base constants, standard handles, 'Eq'
-- dictionaries and the synthesized 'fst' projection, see 'lowerVar' and See Note [Strict Higher-Order List Combinators]).
-- 'keepDeclared' repairs the stale side: declared entries the body
-- never uses (e.g. a variable abstracted into a nested closure's
-- parameters without updating the enclosing list, as in the
-- @thunk-sieve@\/@wheel-sieve1@ @ds@\/@ds1@ closures) are dropped
-- instead of failing the capture. Dropping is sound: captures only
-- supply body uses, and fellow-call forwarding always goes through
-- a body use of the fellow. Completed names that resolve nowhere
-- are skipped, leaving their use sites to the existing handling
-- (identity-consumed builtin arguments keep working; genuinely
-- unbound names still refuse loudly at the use). When the declared
-- list is already accurate and complete both repairs are no-ops,
-- so working programs lower bit-identically.
-- See Note [Case-Binder Capture Completion] at 'completedNames',
-- 'keepDeclared', 'resolveCompleted', 'freeInExpr', 'lowerLocalBind'
-- and 'memberInfo'.
--
-- | Free variables referenced by an argument (literals bind nothing).
freeInArg :: AstArg -> [AstIdent]
freeInArg (AstVar ident) = [ident]
freeInArg (AstLitArg _) = []

-- | Free variables referenced by an expression, in order of first
-- occurrence (See Note [Case-Binder Capture Completion]). The
-- traversal mirrors lowering's binding structure ('lowerVal' binds
-- the case scrutinee binder and alternative binders before their
-- bodies, 'lowerLetBinds' binds let binders, 'emitFunCode' binds
-- closure parameters), so every name reported is genuinely live at
-- its use site. Names bound by an enclosing construct are removed
-- by 'freeInAlt'\/'freeInExpr' (case and let binders) or by the
-- caller ('completeFree' drops closure parameters, 'expandRecFree'
-- drops fellow rec-group members).
freeInExpr :: AstExpr -> [AstIdent]
freeInExpr expr = case expr of
  AstApp callee args -> callee : concatMap freeInArg args
  AstLit _ -> []
  AstCon _ args _ -> concatMap freeInArg args
  AstOp _ args _ _ -> concatMap freeInArg args
  AstCase scrut binder _ alts ->
    freeInExpr scrut
      ++ filter (/= binderIdent binder) (concatMap freeInAlt alts)
  AstLet _ binds body ->
    exceptAll (bindIdents binds) (concatMap freeInBind binds ++ freeInExpr body)
  AstLetNoEscape _ binds body ->
    exceptAll (bindIdents binds) (concatMap freeInBind binds ++ freeInExpr body)
  AstTick _ body -> freeInExpr body
  where
    bindIdents binds = [binderIdent binder | AstBind binder _ <- binds]
    exceptAll idents = filter (`notElem` idents)

-- | Free variables referenced by one case alternative: the body
-- minus the alternative binders (the scrutinee binder is removed by
-- 'freeInExpr', See Note [Case-Binder Capture Completion]).
freeInAlt :: AstAlt -> [AstIdent]
freeInAlt (AstAlt _ binders body) =
  filter (`notElem` map binderIdent binders) (freeInExpr body)

-- | Free variables referenced by one binding's right-hand side
-- (See Note [Case-Binder Capture Completion]): a nested closure
-- contributes its body minus its own parameters (bound, never free
-- from the outside), exactly as lowering binds them in 'emitFunCode'.
freeInBind :: AstBind -> [AstIdent]
freeInBind (AstBind _ rhs) = case rhs of
  AstClosure _ _ _ args body _ _ ->
    filter (`notElem` map binderIdent args) (freeInExpr body)
  AstConRhs _ _ args _ -> concatMap freeInArg args

-- | Names that never need capturing because their use sites consume
-- them without an environment entry: the zero-width void actual,
-- the erased state token, and nullary base constants (see
-- 'lowerVar'); the standard handles (compared by identity in
-- 'hPutStr2Builtin', See Note [Standard Handles]); and
-- GHC-generated 'Eq' dictionaries (matched by identity and ignored
-- in 'lookupBuiltin', See Note [Structural Assoc Lookup]); and the
-- external 'fst' projection (matched by identity and synthesized in
-- 'mapBuiltin', See Note [Strict Higher-Order List Combinators]).
keepFree :: AstIdent -> Bool
keepFree ident
  | isVoidPrim ident = False
  | isRealWorldPrim ident = False
  | ident == stdoutIdent || ident == stderrIdent = False
  | isEqDictIdent ident = False
  | isBaseFn ident "GHC.Internal.Data.Tuple" "fst" = False
  | otherwise = case baseConst ident of
      Just _ -> False
      Nothing -> True

-- | GHC-generated 'Eq' dictionary identifier (see 'isEqDictArg' and
-- See Note [Structural Assoc Lookup]): matched by identity at 'lookup'
-- use sites and never resolved through the environment, so it needs
-- no capture.
isEqDictIdent :: AstIdent -> Bool
isEqDictIdent ident =
  identEntity ident == BindingEntity
    && identNamespace ident == "v"
    && "$fEq" `isPrefixOf` identName ident
    && identParent ident == Nothing
    && identOrdinal ident == Nothing
    && identUnit ident /= Nothing
    && (identModule ident == Just "GHC.Internal.Classes"
          || identModule ident == Just "GHC.Internal.Base"
          || "$s$" `isInfixOf` identName ident)

-- | First-occurrence-order deduplication over identifiers (see
-- Note [B3 LLVM Emit Perf]): 'AstIdent' has no 'Ord' instance, so
-- the strict seen-set is keyed by 'show' (the established
-- 'identKey' idiom). Output order matches 'nub' exactly.
nubIdent :: [AstIdent] -> [AstIdent]
nubIdent = go Set.empty
  where
    go !_ [] = []
    go !seen (x : xs)
      | Set.member (show x) seen = go seen xs
      | otherwise = x : go (Set.insert (show x) seen) xs

-- | Strict membership set for an identifier list, keyed by 'show'
-- (see 'nubIdent').
identSet :: [AstIdent] -> Set.Set String
identSet = Set.fromList . map show

-- | Ordered set difference over identifiers (see Note [B3 LLVM Emit
-- Perf]): keeps the first list's order, drops anything in the
-- second. Equivalent to the old per-element 'notElem' filter.
minusIdent :: [AstIdent] -> [AstIdent] -> [AstIdent]
minusIdent xs ys =
  let banned = identSet ys
  in [x | x <- xs, not (Set.member (show x) banned)]

-- | Names added by body completion (see Note [Case-Binder Capture
-- Completion]): body references minus the declared list, minus
-- closure parameters, and minus names that need no environment
-- entry. A no-op when the declared list is complete.
--
-- Single-pass membership (see Note [B3 LLVM Emit Perf]): the body's
-- free variables are deduplicated once and tested against strict
-- sets instead of rescanning with 'notElem'.
completedNames :: [AstBinder] -> [AstIdent] -> AstExpr -> [AstIdent]
completedNames params declared body =
  [ ident
  | ident <- bodyUses
  , not (Set.member (show ident) declaredSet)
  , not (Set.member (show ident) paramSet)
  , keepFree ident
  ]
  where
    paramSet = identSet (map binderIdent params)
    declaredSet = identSet declared
    bodyUses = nubIdent (freeInExpr body)

-- | Declared names the body actually uses (see Note [Case-Binder
-- Capture Completion]): stale pipeline entries (referenced nowhere
-- in the body, e.g. a variable abstracted into a nested closure's
-- parameters without updating the enclosing list, as in the
-- @thunk-sieve@\/@wheel-sieve1@ @ds@\/@ds1@ closures) are dropped
-- instead of failing the capture. Dropping is sound: captures only
-- supply body uses, and fellow-call forwarding always goes through
-- a body use of the fellow.
--
-- Single-pass membership (see Note [B3 LLVM Emit Perf]): one strict
-- set replaces the per-element 'elem' scan.
keepDeclared :: [AstIdent] -> AstExpr -> [AstIdent]
keepDeclared declared body =
  [ident | ident <- declared, Set.member (show ident) useSet]
  where
    useSet = identSet (freeInExpr body)

-- | Resolve a free variable in the enclosing environment for capture.
-- Top-level functions resolve through 'ctxTops' in every outlined
-- body and are skipped; local functions are captured by code name
-- plus leading-argument values. A value-namespace use of a nullary
-- constructor ('conTwin', e.g. @[]@ captured by a list-building
-- closure) resolves through its shared nullary global. Anything else
-- missing is a loud refusal.
-- | Attempt capture resolution: 'Just (Just cap)' is capturable,
-- 'Just Nothing' resolves globally and is skipped, 'Nothing' is
-- unresolvable in the enclosing environment (see Note [Case-Binder
-- Capture Completion]).
tryResolveFree :: Ctx -> AstIdent -> M (Maybe (Maybe Capture))
tryResolveFree ctx ident = do
  found <- lookupEnv ident
  case found of
    Just (EVVal v t) -> pure (Just (Just (CapVal ident (v, t))))
    Just (EVFun code sig vals) -> case lookup ident (ctxTops ctx) of
      Just (EVFun _ _ _) -> pure (Just Nothing)
      _ -> pure (Just (Just (CapFun ident code sig vals)))
    Just (EVStr name len) -> do
      (v, t) <- useString name len
      pure (Just (Just (CapVal ident (v, t))))
    Nothing -> do
      twin <- lookupEnv (conTwin ident)
      case twin of
        Just (EVVal v t) -> pure (Just (Just (CapVal ident (v, t))))
        -- Top-level, external, and builtin callees resolve globally
        -- at their direct-call use sites ('lowerAppPlain' and
        -- 'lowerBuiltinApp'), so capturing them is never needed.
        _ | isGlobalCallee ctx ident -> pure (Just Nothing)
        _ -> pure Nothing

resolveFreeOpt :: Ctx -> AstIdent -> M (Maybe Capture)
resolveFreeOpt ctx ident = do
  mcap <- tryResolveFree ctx ident
  case mcap of
    Just cap -> pure cap
    Nothing ->
      lowerFail
        ("MstgToLlvmBitcode: free variable not in scope: " ++ show ident)

-- | Callees that resolve globally at direct-call use sites and never
-- need capturing: module tops, module/external signatures, and the
-- fixed-shape base-library builtins (including 'withFile1', whose
-- action is captured separately).
isGlobalCallee :: Ctx -> AstIdent -> Bool
isGlobalCallee ctx ident =
  case lookup ident (ctxTops ctx) of
    Just _ -> True
    Nothing ->
      Map.member (mangleTop ident) (ctxSigMap ctx)
        || Map.member (mangleTop ident) (ctxExternal ctx)
        || isBaseFn ident "GHC.Internal.IO.Handle.FD" "withFile1"
        || case builtinInferredType ident of
          Just _ -> True
          Nothing -> False

-- | Resolve capturable free variables, skipping top-level function
-- references (they resolve through 'ctxTops').
resolveCaptured :: Ctx -> [AstIdent] -> M [Capture]
resolveCaptured ctx free = do
  resolved <- mapM (resolveFreeOpt ctx) free
  pure [entry | Just entry <- resolved]

-- | Best-effort capture for body-completed names (see Note
-- [Case-Binder Capture Completion]): names that resolve nowhere in
-- the enclosing environment are skipped, leaving their use sites to
-- the existing handling (identity-consumed builtin arguments keep
-- working; genuinely unbound names still refuse loudly at the
-- use). The declared list stays strict ('resolveCaptured').
resolveCompleted :: Ctx -> [AstIdent] -> M [Capture]
resolveCompleted ctx idents = do
  mcaps <- mapM (tryResolveFree ctx) idents
  pure [cap | Just (Just cap) <- mcaps]

checkNonRecSelf :: AstBinder -> [AstIdent] -> M ()
checkNonRecSelf binder free =
  if binderIdent binder `elem` free
    then
      lowerFail
        "MstgToLlvmBitcode: self-reference in nonrecursive binding"
    else pure ()

-- | Nonrecursive single binding: functions become callable references,
-- thunks are allocated, constructors are built inline. A nullary
-- @jumped-to@ closure is a join point (never a heap value: every
-- occurrence jumps to it), so it lowers exactly like a function --
-- direct @fastcc@ code with captured free variables as leading
-- parameters, zero heap allocation -- instead of a thunk object. A
-- value-position occurrence materializes it as a first-class
-- closure object instead (See Note [First-Class Function Values]).
lowerLocalBind :: Ctx -> AstBind -> M ()
lowerLocalBind ctx (AstBind binder rhs) = case rhs of
  AstClosure update _ free args body _ _ -> do
    -- See Note [Case-Binder Capture Completion]: the used declared
    -- names resolve strictly, body-completed names best-effort.
    let newNames = completedNames args free body
        keepDecl = keepDeclared free body
    checkNonRecSelf binder (free ++ newNames)
    resultTys <- rhsTypes ctx (binderIdent binder) [] rhs
    declCaps <- resolveCaptured ctx keepDecl
    newCaps <- resolveCompleted ctx newNames
    let caps = declCaps ++ newCaps
    if null args && update /= "jumped-to"
      then do
        codeName <- freshCode "let.thunk"
        emitThunkCode ctx codeName Nothing caps resultTys [] body
        obj <- allocThunkObject codeName caps
        bindEnv (binderIdent binder) (EVVal obj TyPtr)
      else do
        codeName <- freshCode "let.fun"
        paramTys <- mapM argRepType args
        triple <- getTriple
        let sig =
              mkSig triple (rhsNeedsCap rhs)
                (concatMap captureTypes caps ++ paramTys)
                (tupleOf resultTys)
        emitFunCode ctx (binderIdent binder) codeName sig caps args [] body
        registerClosure codeName sig (concatMap captureTypes caps)
        bindEnv
          (binderIdent binder)
          (EVFun codeName sig (concatMap captureSlots caps))
  AstConRhs _ con args _ -> do
    (obj, _) <- lowerCon ctx con args
    bindEnv (binderIdent binder) (EVVal obj TyPtr)

-- Note [Recursive Group Shared Capture Environment]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Every member of a recursive group is outlined to its own direct
-- @fastcc@ function, and member bodies see fellow members through
-- 'resolveFellow', which re-resolves the fellow's captures in the
-- current member body. That works exactly when every member needs
-- the same outer identifiers: a fellow's captures are then part of
-- every member body's parameters. GHC's worker\/specialization
-- split breaks the coincidence: e.g. @bernoulli_int@ nests
-- @$s$wgoSum@ (calling the specialized join point @$s$j@) and
-- @$wgoSum@ (calling @$j@) in one recursive @let-no-escape@ group,
-- so in @$wgoSum@'s body the fellow @$s$wgoSum@ needs @$s$j@, which
-- is nowhere in scope, and lowering refuses with @unknown callee@
-- at a genuine use site.
--
-- The fix shares one capture environment across the group: when
-- the members' needed outer-identifier sets differ, every member
-- takes the union (first-occurrence order across the group, so the
-- scratch replay in See Note [Closure Registry Pre-Pass] computes
-- identical signatures) as leading parameters. Fellow resolution
-- then always succeeds (every fellow capture is every member's
-- parameter), direct fellow calls keep working with zero heap
-- traffic, and first-class uses stay consistent through the shared
-- registry. Groups whose members already need the same set keep
-- their per-member environments bit-identically (no codegen churn
-- on working programs).
-- See Note [Recursive Group Shared Capture Environment] at
-- 'lowerRecGroup' and 'memberInfo'.
--
-- | Outer identifiers one recursive member needs captured
-- (See Note [Recursive Group Shared Capture Environment]): used
-- declared names plus body-completed names, with fellow members
-- expanded to their own outer needs. Pure: resolution happens once
-- for the whole group in 'groupSharedCaps'.
groupMemberNeeded
  :: ([AstIdent] -> [AstIdent]) -> AstBind -> ([AstIdent], [AstIdent])
groupMemberNeeded expandRecFree (AstBind _ rhs) = case rhs of
  AstClosure _upd _ccs free args body _reps _end ->
    let newNames = completedNames args free body
        keepDecl = keepDeclared free body
        declExpanded = expandRecFree keepDecl
        allExpanded = expandRecFree (keepDecl ++ newNames)
        newExpanded = minusIdent allExpanded declExpanded
     in (declExpanded, newExpanded)
  AstConRhs {} -> ([], [])

-- | Shared capture environment for a recursive group
-- (See Note [Recursive Group Shared Capture Environment]):
-- 'Nothing' when every member already needs the same
-- outer-identifier set (their per-member environments coincide, so
-- member bodies resolve every fellow as today, bit-identically);
-- otherwise the union, resolved once in the enclosing environment
-- (strict for used declared names, best-effort for completed
-- names, exactly as 'memberInfo').
groupSharedCaps
  :: Ctx -> ([AstIdent] -> [AstIdent]) -> [AstBind] -> M (Maybe [Capture])
groupSharedCaps ctx expandRecFree binds
  | allCoincident neededSets = pure Nothing
  | otherwise = do
      declCaps <- resolveCaptured ctx unionDecl
      newCaps <- resolveCompleted ctx unionNew
      pure (Just (declCaps ++ newCaps))
  where
    neededPairs = map (groupMemberNeeded expandRecFree) binds
    neededSets = [decl ++ new | (decl, new) <- neededPairs]
    -- Single-pass set operations (see Note [B3 LLVM Emit Perf]):
    -- order-preserving 'nubIdent' for the unions, set equality for
    -- coincidence (equivalent to the old pairwise 'elem' checks).
    unionDecl = nubIdent (concatMap fst neededPairs)
    unionAll = nubIdent (concatMap (\(decl, new) -> decl ++ new) neededPairs)
    unionDeclSet = identSet unionDecl
    unionNew =
      [x | x <- unionAll, not (Set.member (show x) unionDeclSet)]
    allCoincident [] = True
    allCoincident (first : rest) = all (sameIdents firstSet) rest
      where
        firstSet = identSet first
        sameIdents s b = identSet b == s

-- | Recursive group: outline every member, bind all entries, then
-- lower bodies (members see each other, sharing one capture
-- environment; See Note [Recursive Group Shared Capture
-- Environment]). Constructor RHSs are refused (they would need
-- backpatching).
lowerRecGroup :: Ctx -> [AstBind] -> M ()
lowerRecGroup ctx binds = do
  let -- Single-pass closure (see Note [B3 LLVM Emit Perf]): the
      -- fellow map and member set are indexed once by 'show' key
      -- instead of rescanned per root and per step.
      funMap :: Map.Map String [AstIdent]
      funMap = Map.fromList
        [ (show (binderIdent b), free)
        | AstBind b (AstClosure update _ free args _ _ _) <- binds
        , not (null args && update /= "jumped-to")
        ]
      memberSet :: Set.Set String
      memberSet = identSet [binderIdent b | AstBind b _ <- binds]
      expandRecFree :: [AstIdent] -> [AstIdent]
      -- Total strict closure: explicit tail recursion with an
      -- evaluated seen-set threads a worklist ('subFree ++ rest')
      -- instead of nested 'Data.List.foldl''. Members already seen
      -- stay skipped, fellow-map hits expand depth-first
      -- left-to-right, group members mark without collecting, and
      -- anything else collects once -- exactly the former fold's
      -- visit order (built reversed, reversed once).
      expandRecFree roots = reverse (snd (goVisit (Set.empty, []) roots))
        where
          goVisit (!seen, acc) [] = (seen, acc)
          goVisit (!seen, acc) (ident : rest)
            | Set.member key seen = goVisit (seen, acc) rest
            | Just subFree <- Map.lookup key funMap =
                goVisit (Set.insert key seen, acc) (subFree ++ rest)
            | Set.member key memberSet =
                goVisit (Set.insert key seen, acc) rest
            | otherwise = goVisit (Set.insert key seen, ident : acc) rest
            where
              key = show ident
  mapM_ checkNoCon binds
  types <- eitherFail (memberResultTypes ctx binds)
  sharedCaps <- groupSharedCaps ctx expandRecFree binds
  infos <- mapM (memberInfo ctx expandRecFree sharedCaps types) binds
  mapM_ bindMember infos
  mapM_ (lowerMemberBody ctx infos) infos
  where
    checkNoCon (AstBind binder rhs) = case rhs of
      AstConRhs {} ->
        lowerFail
          ("MstgToLlvmBitcode: recursive constructor binding: "
             ++ show (binderIdent binder)
          )
      _ -> pure ()

eitherFail :: Either String a -> M a
eitherFail (Right val) = pure val
eitherFail (Left err) = lowerFail err

-- | Result types for every member of a recursive group by fixpoint:
-- members annotated with @type_reps@ (or direct shapes) seed the map
-- until every member resolves; the rest is a loud refusal.
memberResultTypes
  :: Ctx -> [AstBind] -> Either String [(AstIdent, [LlvmType])]
memberResultTypes ctx binds =
  fixResultTypes (ctxTopTypes ctx) [(binderIdent b, r) | AstBind b r <- binds]

-- | Three-way triage for the result-type fixpoint.
data Triage
  = TriDone (AstIdent, [LlvmType])
  | TriDefer
  | TriHard String

-- | Fixpoint over binding result types.
fixResultTypes
  :: [(AstIdent, [LlvmType])]
  -> [(AstIdent, AstRhs)]
  -> Either String [(AstIdent, [LlvmType])]
fixResultTypes base binds = go [] binds
  where
    go acc [] = Right acc
    go acc rest =
      let known = base ++ acc
          (done, errs, pending) = triage known rest
       in case errs of
            (err : _) -> Left err
            [] ->
              if null done && not (null rest)
                then
                  Left
                    ("MstgToLlvmBitcode: cannot infer result types for: "
                       ++ show [ident | (ident, _) <- rest]
                    )
                else go (acc ++ done) pending
    -- Total strict triage: explicit tail recursion instead of
    -- 'foldr'. Each item classifies independently and each bucket
    -- preserves input order (built reversed, reversed once), so the
    -- result agrees with the former right fold exactly.
    triage known items = goTriage items [] [] []
      where
        goTriage [] !done !errs !pending =
          (reverse done, reverse errs, reverse pending)
        goTriage ((ident, rhs) : rest) !done !errs !pending =
          case triageOne known ident rhs of
            TriDone pair -> goTriage rest (pair : done) errs pending
            TriHard err -> goTriage rest done (err : errs) pending
            TriDefer -> goTriage rest done errs ((ident, rhs) : pending)
    triageOne known ident rhs = case rhs of
      AstClosure _ _ _ _ _ (Just reps) _ -> case mapM repType reps of
        Right tys -> TriDone (ident, tys)
        Left err -> TriHard err
      AstClosure _ _ _ _ body Nothing _ -> case inferTypesPure known body of
        Just tys -> TriDone (ident, tys)
        Nothing -> TriDefer
      AstConRhs {} -> TriDone (ident, [TyPtr])

-- | Outlining plan for one recursive member under the group's
-- shared capture environment
-- (See Note [Recursive Group Shared Capture Environment]): 'Just'
-- shares the precomputed union; 'Nothing' keeps the member's own
-- captures.
memberInfo
  :: Ctx -> ([AstIdent] -> [AstIdent]) -> Maybe [Capture]
  -> [(AstIdent, [LlvmType])] -> AstBind -> M Member
memberInfo ctx expandRecFree sharedCaps types (AstBind binder rhs) = do
  resultTys <- case lookup (binderIdent binder) types of
    Just tys -> pure tys
    Nothing ->
      lowerFail "MstgToLlvmBitcode: internal: member type lost"
  case rhs of
    AstClosure update _ free args body _ _ -> do
      codeName <- freshCode "let.rec"
      caps <- case sharedCaps of
        Just unionCaps -> pure unionCaps
        Nothing -> do
          -- See Note [Case-Binder Capture Completion]: the used declared
          -- names expand and resolve strictly, body-completed names
          -- expand with them and resolve best-effort.
          let newNames = completedNames args free body
              keepDecl = keepDeclared free body
              declExpanded = expandRecFree keepDecl
              allExpanded = expandRecFree (keepDecl ++ newNames)
              newExpanded = minusIdent allExpanded declExpanded
          declCaps <- resolveCaptured ctx declExpanded
          newCaps <- resolveCompleted ctx newExpanded
          pure (declCaps ++ newCaps)
      paramTys <- mapM argRepType args
      triple <- getTriple
      let sig =
            mkSig triple (rhsNeedsCap rhs)
              (concatMap captureTypes caps ++ paramTys)
              (tupleOf resultTys)
      -- A nullary @jumped-to@ member is a (possibly recursive) join
      -- point, not a thunk: it becomes a direct function, so
      -- recursive join loops lower to direct calls with zero heap
      -- allocation. Any value-position use still fails loudly.
      pure
        (Member binder codeName sig resultTys caps args body
          (null args && update /= "jumped-to"))
    AstConRhs {} ->
      lowerFail "MstgToLlvmBitcode: internal: recursive constructor survived"

-- | Bind one outlined member: allocate thunk objects, register function
-- references (function members also join the generic-apply registry;
-- See Note [First-Class Function Values]).
bindMember :: Member -> M ()
bindMember info
  | mThunk info = do
      obj <- allocThunkObject (mCode info) (mFree info)
      bindEnv (binderIdent (mBinder info)) (EVVal obj TyPtr)
  | otherwise = do
      registerClosure (mCode info) (mSig info)
        (concatMap captureTypes (mFree info))
      bindEnv
        (binderIdent (mBinder info))
        (EVFun (mCode info) (mSig info) (concatMap captureSlots (mFree info)))

-- | Lower one outlined member body. Every member sees its fellow
-- function members (see 'resolveFellow'), so directly recursive and
-- mutually recursive local functions lower to direct calls.
lowerMemberBody :: Ctx -> [Member] -> Member -> M ()
lowerMemberBody ctx infos info
  | mThunk info =
      -- See Note [Recursive Thunk Self-Reference]: a 'Rec' thunk
      -- body resolves its own name to its object.
      emitThunkCode ctx (mCode info) (Just (binderIdent (mBinder info)))
        (mFree info) (mRetTys info) funFellows (mBody info)
  | otherwise =
      emitFunCode ctx (binderIdent (mBinder info)) (mCode info) (mSig info)
        (mFree info) (mArgs info)
        funFellows
        (mBody info)
  where
    funFellows = [fellow | fellow <- infos, not (mThunk fellow)]

-- | Resolve one fellow rec-group member for a member body already in
-- scope (function parameters, unpacked environment, or module tops):
-- 'Nothing' when the member is already bound (notably the member
-- itself, whose leading slots the emitter binds directly per Note
-- [Spilled Capture Environment]) or when any captured value is
-- unavailable there, in which case the member stays unbound and the
-- existing loud refusal applies if it is actually referenced.
-- Fellow thunk members are never passed here (their objects live in
-- the enclosing frame, not in any outlined body).
resolveFellow
  :: Member
  -> M (Maybe (AstIdent, EnvVal))
resolveFellow fellow = do
  already <- lookupEnv (binderIdent (mBinder fellow))
  case already of
    Just _ -> pure Nothing
    Nothing -> do
      mapped <- mapM resolveOne (mFree fellow)
      pure
        (case sequence mapped of
           Just slotLists ->
             Just
               ( binderIdent (mBinder fellow)
               , EVFun (mCode fellow) (mSig fellow) (concat slotLists)
               )
           Nothing -> Nothing
        )
  where
    resolveOne (CapVal ident _) = do
      found <- lookupEnv ident
      case found of
        Just (EVVal v t) -> pure (Just [(v, t)])
        Just (EVStr name len) -> do
          (v, t) <- useString name len
          pure (Just [(v, t)])
        _ -> pure Nothing
    resolveOne (CapFun ident _ _ _) = do
      found <- lookupEnv ident
      case found of
        Just (EVFun _ _ vals) -> pure (Just vals)
        _ -> pure Nothing

lowerLetBinds :: Ctx -> Bool -> [AstBind] -> M ()
lowerLetBinds ctx rec binds
  | rec = lowerRecGroup ctx binds
  | otherwise = case binds of
      [bind] -> lowerLocalBind ctx bind
      _ ->
        lowerFail
          "MstgToLlvmBitcode: nonrecursive group with several bindings"

-- ---------------------------------------------------------------------------
-- * Outlined code and thunk objects
-- ---------------------------------------------------------------------------

-- | Uniform thunk code return: an @(i64 word, ptr link)@ lane pair.
thunkRetTy :: LlvmType
thunkRetTy = TyStruct False [i64, TyPtr]

-- | Uniform thunk code type: @TyFun { i64, ptr } [TyPtr, TyPtr]@
-- for every thunk in the module (so the forcer's indirect call
-- always agrees with its target). The code receives its own heap
-- object, then the forwarded '%cap': one uniform dynamic-entry
-- signature across the module (ADR 0033 mitigation 1).
thunkCodeTy :: LlvmType
thunkCodeTy = TyFun thunkRetTy [TyPtr, TyPtr] False

-- | Emit a uniform @TyFun { i64, ptr } [TyPtr]@ thunk code function.
-- The environment holds one fat-slot payload per free variable
-- (payload 0 is the code pointer); results fit the lane pair
-- (integers, words, float\/double bits, heap pointers). A heap
-- reference result is entered to WHNF before returning, so a thunk
-- value is always a value and never another thunk.
-- Note [Recursive Thunk Self-Reference]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A recursive @Rec@ thunk (notably @cycle@'s inlined @xs' = xs ++
-- xs'@ worker) names itself in its own body. The uniform thunk
-- code receives its own heap object as @ValArg 0@ (see
-- 'thunkCodeTy'), so the member's own identifier is bound to that
-- object on entry: a self-use lowers to the lazy object pointer
-- (entered if and when a consumer forces it), never to an eager
-- self-force (which would blackhole immediately). Genuine value
-- loops still abort at runtime through the forcer's blackhole
-- check; a self-use that cannot resolve (outside its own body)
-- keeps refusing loudly at the use site. See Note [Recursive
-- Thunk Self-Reference] at 'emitThunkCode' and 'lowerMemberBody'.
emitThunkCode
  :: Ctx
  -> String
  -> Maybe AstIdent
  -> [Capture]
  -> [LlvmType]
  -> [Member]
  -> AstExpr
  -> M ()
emitThunkCode ctx code self caps resultTys fellows body = do
  _ <- checkThunkable resultTys
  ((), blocks, _) <-
    withFuncBody (code ++ ".entry") (ctxTops ctx) (do
      setCap (Just (ValArg 1))
      case self of
        Just ident -> bindEnv ident (EVVal (ValArg 0) TyPtr)
        Nothing -> pure ()
      unpackValueEnv caps
      resolved <- mapM resolveFellow fellows
      mapM_ (uncurry bindEnv) [entry | Just entry <- resolved]
      (v, vt) <- lowerVal ctx body
      res <- thunkResult (v, vt)
      _ <- emit (IRet (Just (thunkRetTy, res)))
      pure ())
  checkBlocks blocks
  addFunc
    (mkFunc code LInternal CCFast thunkRetTy
      [(TyPtr, []), (TyPtr, [ANoAlias, ANonNull])] [] [] blocks)

-- | Build the uniform thunk result pair: heap references are
-- entered to WHNF first; scalars ride the word lane with a null
-- link. No cast in either direction. A 'ByteString' triple is
-- neither: triples only flow through scrutinee positions (see Note
-- [ByteString Builders]), so a thunk body producing one -- a bound
-- 'empty' CAF or a local 'let'-bound triple -- fails closed here
-- instead of squeezing lanes into the pair.
thunkResult :: (LlvmValue, LlvmType) -> M LlvmValue
thunkResult (v, vt)
  | vt == TyPtr = do
      obj <- forceObj v
      let base = ValConstTy thunkRetTy ConstUndef
      withWord <- emitV (IInsertValue base (intConst i64 0) [0])
      emitV (IInsertValue withWord obj [1])
  | vt == TyStruct False [TyPtr, TyPtr, TyInt 64] =
      lowerFail
        "MstgToLlvmBitcode: ByteString triple cannot fill a thunk lane pair"
  | otherwise = do
      w <- coerceWord (v, vt)
      let base = ValConstTy thunkRetTy ConstUndef
      withWord <- emitV (IInsertValue base w [0])
      emitV (IInsertValue withWord (ValConstTy TyPtr ConstNull) [1])

-- | Unpack a value environment (fat-slot payloads) into scope:
-- values bind directly, captured functions rebind by code name with
-- their unpacked leading-argument values. Payload 0 is the code
-- pointer; capture @j@ starts at payload @1 + j@.
unpackValueEnv :: [Capture] -> M ()
unpackValueEnv [] = pure ()
unpackValueEnv caps = do
  let envPtr = ValArg 0
  _ <- foldM (unpackOne envPtr) 0 caps
  pure ()
  where
    unpackOne envPtr idx (CapVal ident (_, t)) = do
      val <- loadTypedPayload envPtr (1 + idx) t
      bindEnv ident (EVVal val t)
      pure (idx + 1)
    unpackOne envPtr idx (CapFun ident code sig vals) = do
      slots <- mapM (unpackSlot envPtr) (zip [idx ..] (map snd vals))
      bindEnv ident (EVFun code sig slots)
      pure (idx + length vals)
    unpackSlot envPtr (i, t) = do
      val <- loadTypedPayload envPtr (1 + i) t
      pure (val, t)

-- | Emit a direct @fastcc@ function. Captured free variables become
-- leading parameters. Fellow rec-group members (including the
-- function itself) bind before the body lowers (see
-- 'resolveFellow'), so recursive local functions are direct calls.
emitFunCode
  :: Ctx
  -> AstIdent
  -> String
  -> Sig
  -> [Capture]
  -> [AstBinder]
  -> [Member]
  -> AstExpr
  -> M ()
emitFunCode ctx self code sig caps argBinders fellows body = do
  let capOff = if sigCap sig then 1 else 0
      packed = not (null (sigOverflow sig))
      nKept = length (sigParams sig) - (if packed then 1 else 0)
      -- User slot types in declaration order: captures, then explicit
      -- arguments.
      keptUser g = g < nKept
  capTys <- mapM argRepType argBinders
  triple <- getTriple
  let limit = targetFastccGprLimit triple
      slotTys = concatMap captureTypes caps ++ capTys
  ((), blocks, _) <-
    withFuncBody (code ++ ".entry") (ctxTops ctx) (do
      setCap (if sigCap sig then Just (ValArg 0) else Nothing)
      ovfVals <-
        if packed
          then loadOverflowArgs sig (ValArg (limit - 1))
          else pure []
      -- Note [Spilled Capture Environment]
      -- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      -- Captured slots denote the leading user parameters (the
      -- signature is built that way): the first slots ride register
      -- parameters, the rest ride the packed @%overflow@ struct the
      -- call site builds ('callWith'). 'slotVal' resolves every slot
      -- -- captured value or captured function -- exactly like the
      -- matching explicit-argument slot ('bindTopArgs' resolves
      -- top-level parameters the same way), so a capture environment
      -- past the register budget lowers the same way the call site
      -- passes it. The budget ('targetFastccGprLimit') only decides
      -- the register/overflow split, never soundness.
      -- See Note [Spilled Capture Environment] at 'slotVal'.
      let slotVal pos ty
            | keptUser (capOff + pos) = (ValArg (capOff + pos), ty)
            -- See Note [Spilled Capture Environment] (above): past the
            -- register budget every slot rides the packed @%overflow@
            -- struct, so the lookup below always succeeds; an
            -- unreachable mismatch fails loudly instead of throwing
            -- 'Prelude.!!'. See Note [Total Indexing] in
            -- 'LlvmBitcodeAst'.
            | otherwise =
                ( fromMaybe
                    (error "MstgToLlvmBitcode.slotVal: overflow slot out of range")
                    (indexList ovfVals (capOff + pos - (limit - 1)))
                , ty
                )
          -- See Note [Spilled Capture Environment].
          rebind _ [] = []
          rebind i (CapVal ident (_, t) : rest) =
            let (v, t') = slotVal i t
             in (ident, EVVal v t') : rebind (i + 1) rest
          rebind i (CapFun ident fcode fsig vals : rest) =
            (ident, EVFun fcode fsig
              [slotVal (i + j) t | (j, t) <- zip [0 :: Int ..] (map snd vals)])
              : rebind (i + length vals) rest
      mapM_ (uncurry bindEnv) (rebind 0 caps)
      -- The function itself resolves to its own leading slots (direct
      -- self-calls), exactly like a captured function; 'resolveFellow'
      -- skips it as already bound.
      bindEnv self
        (EVFun code sig
          [slotVal i t | (i, t) <- zip [0 :: Int ..] (concatMap captureTypes caps)]
        )
      let bindSlot pos (mbBinder, ty) =
            bindEnv' mbBinder (slotVal pos ty)
          bindEnv' Nothing _ = pure ()
          bindEnv' (Just ident) (v, t) = bindEnv ident (EVVal v t)
          slots =
            concatMap capSlot caps ++ map (Just . binderIdent) argBinders
          capSlot (CapVal ident _) = [Just ident]
          capSlot (CapFun _ _ _ vals) = replicate (length vals) Nothing
      mapM_ (uncurry bindSlot) (zip [0 :: Int ..] (zip slots slotTys))
      resolved <- mapM resolveFellow fellows
      mapM_ (uncurry bindEnv) [entry | Just entry <- resolved]
      lowerTail ctx self sig body)
  checkBlocks blocks
  addFunc (mkFunc code LInternal CCTail (sigRet sig) (sigParamAttrs sig) [] [] blocks)

-- | Allocate a local thunk object: payload 0 is the code pointer
-- (first-class 'TyPtr', never laundered), then one typed payload
-- per capture slot. The call carries @noalias@ on its return group
-- (fresh object).
allocThunkObject
  :: String -> [Capture] -> M LlvmValue
allocThunkObject code caps = do
  let payloads =
        (ValConstTy TyPtr (ConstGlobalAddr code), TyPtr)
          : concatMap captureSlots caps
  (obj, _) <- allocObject (intConst i64 thunkTag) payloads
  pure obj

-- | Every block is non-empty and ends with a terminator. The entry
-- block rides first, so failures name it: the entry label is the
-- function code name plus @.entry@, which identifies the binder under
-- lowering when a join dangles.
checkBlocks :: [LlvmBlock] -> M ()
checkBlocks blocks = mapM_ check blocks
  where
    entryName = case blocks of
      (b : _) -> blockName b
      [] -> "<no-blocks>"
    -- See Note [Total Indexing] in 'LlvmBitcodeAst': one total split
    -- covers both the empty block and the trailing-terminator check.
    check blk = case snocView (blockInsts blk) of
      Nothing -> lowerFail ("MstgToLlvmBitcode: empty block: " ++ blockName blk
                        ++ " (entry " ++ entryName ++ ")")
      Just (_, term)
        | isTerminator term -> pure ()
        | otherwise ->
            lowerFail
              ("MstgToLlvmBitcode: block without terminator: "
                 ++ blockName blk
                 ++ " (entry " ++ entryName ++ ")"
              )
    isTerminator (IRet _) = True
    isTerminator (IBr _) = True
    isTerminator (ICondBr _ _ _) = True
    isTerminator (ISwitch _ _ _ _) = True
    isTerminator IUnreachable = True
    isTerminator _ = False

-- | Build a function definition value.
mkFunc
  :: String
  -> Linkage
  -> CallConv
  -> LlvmType
  -> [(LlvmType, [LlvmAttr])]
  -> [LlvmAttr]
  -> [LlvmAttr]
  -> [LlvmBlock]
  -> LlvmFunc
mkFunc name linkage cc ret params retAttrs attrs blocks =
  LlvmFunc
    name
    linkage
    VDefault
    cc
    ret
    params
    retAttrs
    attrs
    Nothing
    Nothing
    UANone
    Nothing
    (Just blocks)

-- | External declaration: like 'mkFunc' but with no body, so the
-- writer emits only the module-level @FUNCTION@ record (with the
-- @isproto@ bit) and no @FUNCTION_BLOCK@. A declaration built with
-- 'mkFunc' and an empty block list would instead emit an empty
-- @FUNCTION_BLOCK@, which LLVM rejects as an invalid record.
mkDecl
  :: String
  -> Linkage
  -> CallConv
  -> LlvmType
  -> [(LlvmType, [LlvmAttr])]
  -> [LlvmAttr]
  -> [LlvmAttr]
  -> LlvmFunc
mkDecl name linkage cc ret params retAttrs attrs =
  LlvmFunc
    name
    linkage
    VDefault
    cc
    ret
    params
    retAttrs
    attrs
    Nothing
    Nothing
    UANone
    Nothing
    Nothing

-- | Tail-position case: alternatives return or jump, never join.
lowerCaseTail
  :: Ctx -> AstIdent -> Sig -> AstExpr -> AstBinder -> AstAltType -> [AstAlt]
  -> M ()
lowerCaseTail ctx self sig scrut binder alttype alts = do
  (sv, st) <- lowerScrutinee ctx scrut alttype alts
  bindBinder binder (sv, st)
  case alttype of
    PolyAlt -> case alts of
      [AstAlt DefaultAlt binders rhs] -> do
        bindSimpleBinders (sv, st) binders
        lowerTail ctx self sig rhs
      _ ->
        lowerFail "MstgToLlvmBitcode: PolyAlt needs one default alternative"
    MultiAlt arity -> case soloMultiAlt alts of
      Just (con, binders, rhs) ->
        if length binders /= fromInteger arity
          then
            lowerFail
              "MstgToLlvmBitcode: MultiAlt binder count differs from arity"
          else case st of
            TyStruct _ tys -> do
              components <- mapM (extractComponent sv st) [0 .. length tys - 1]
              mapM_ (uncurry bindBinder) (zip binders components)
              lowerTail ctx self sig rhs
            -- See Note [Solo Unboxed Scrutinees].
            _ -> do
              bindSoloPayload ctx con (sv, st) binders
              lowerTail ctx self sig rhs
      Nothing
        | isUnboxedSumAlts ctx alts -> do
            -- Unboxed-sum 'MultiAlt' in tail position: tagged switch
            -- exactly like the 'AlgAlt' arm below.
            (obj, hasObj, tag) <- algScrut ctx binder (sv, st)
            assigned <- assignAltBlocks alts
            (defBlock, needsTrap) <- defaultName assigned
            tagCases <- mapM (tagCase ctx)
              [entry | entry@(_, AstAlt (DataAlt _) _ _) <- assigned]
            _ <- emit (ISwitch i64 tag defBlock tagCases)
            if needsTrap
              then trapBlock defBlock
              else pure ()
            mapM_ (tailAlt (sv, st) (bindAlgebraic obj hasObj)) assigned
        | otherwise ->
            lowerFail
              ("MstgToLlvmBitcode: MultiAlt needs exactly one alternative; got arity="
                ++ show arity ++ " alts="
                ++ take 600 (show (map altHead alts)))
      where
        altHead (AstAlt con bs _) = show con ++ "/" ++ show (length bs)
    PrimAlt rep -> do
      rt <- eitherFail (repType rep)
      key <- coerceTo (sv, st) rt
      assigned <- assignAltBlocks alts
      (defBlock, needsTrap) <- defaultName assigned
      let litCases =
            [(lit, blk) | (blk, AstAlt (LitAlt lit) _ _) <- assigned]
      caseVals <- mapM (litConstAs rt . fst) litCases
      let caseTargets = zip caseVals (map snd litCases)
      -- See Note [Float Case Dispatch].
      -- See Note [Non-Integer PrimAlt].
      emitPrimAltDispatch key rt caseTargets defBlock
      if needsTrap
        then trapBlock defBlock
        else pure ()
      mapM_ (tailAlt (sv, st) bindSimple) assigned
    AlgAlt _ -> do
      (obj, hasObj, tag) <- algScrut ctx binder (sv, st)
      assigned <- assignAltBlocks alts
      (defBlock, needsTrap) <- defaultName assigned
      tagCases <- mapM (tagCase ctx)
        [entry | entry@(_, AstAlt (DataAlt _) _ _) <- assigned]
      _ <- emit (ISwitch i64 tag defBlock tagCases)
      if needsTrap
        then trapBlock defBlock
        else pure ()
      mapM_ (tailAlt (sv, st) (bindAlgebraic obj hasObj)) assigned
  where
    tailAlt
      :: (LlvmValue, LlvmType)
      -> ((LlvmValue, LlvmType) -> AstAltCon -> [AstBinder] -> M ())
      -> (String, AstAlt)
      -> M ()
    tailAlt cur bind (blk, AstAlt con binders rhs) = do
      beginBlock blk
      bind cur con binders
      lowerTail ctx self sig rhs
    bindSimple cur _ binders = bindSimpleBinders cur binders
    bindAlgebraic obj hasObj cur con binders = case con of
      DataAlt ident -> do
        _ <- altTag ctx ident
        if hasObj || null binders
          then bindFieldBinders obj 0 binders
          else
            lowerFail
              "MstgToLlvmBitcode: data alternative binds fields of a tag-only scrutinee"
      DefaultAlt -> bindSimpleBinders cur binders
      LitAlt _ ->
        lowerFail
          "MstgToLlvmBitcode: literal alternative in algebraic case"

-- ---------------------------------------------------------------------------
-- * Top-level bindings
-- ---------------------------------------------------------------------------

-- | Signature of a known top-level function.
topFunSig :: Ctx -> AstIdent -> M Sig
topFunSig ctx ident = case lookup ident (ctxTops ctx) of
  Just (EVFun _ sig _) -> pure sig
  _ ->
    lowerFail
      ("MstgToLlvmBitcode: internal: function signature lost: " ++ show ident)

-- | Lower one top-level binding.
lowerTopBind :: Ctx -> AstBind -> M ()
lowerTopBind ctx (AstBind binder rhs) = case rhs of
  AstClosure _ _ free args body _ _ ->
    if null args
      then lowerTopThunk ctx binder free body
      else lowerTopFun ctx binder args body
  AstConRhs _ con args _ ->
    lowerTopThunkCon ctx binder con args

-- | Bind top-level user arguments (no captures): register-kept
-- arguments bind their 'ValArg' directly, packed overflow arguments
-- bind prologue loads from the trailing @ptr %overflow@ register.
bindTopArgs :: Sig -> [AstBinder] -> M ()
bindTopArgs sig args = do
  triple <- getTriple
  let limit = targetFastccGprLimit triple
      capOff = if sigCap sig then 1 else 0
      packed = not (null (sigOverflow sig))
      nKept = length (sigParams sig) - (if packed then 1 else 0)
  argTys <- mapM argRepType args
  if argTys /= sigUserRegs sig ++ sigOverflow sig
    then lowerFail "MstgToLlvmBitcode: internal: parameter count drift"
    else pure ()
  ovfVals <-
    if packed
      then loadOverflowArgs sig (ValArg (limit - 1))
      else pure []
  let bind (j, (b, ty))
        | capOff + j < nKept =
            bindEnv (binderIdent b) (EVVal (ValArg (capOff + j)) ty)
        -- Packed overflow arguments reload from the trailing
        -- @ptr %overflow@ register (see 'bindTopArgs' above), so the
        -- lookup below always succeeds; an unreachable mismatch fails
        -- loudly instead of throwing 'Prelude.!!'. See Note [Total
        -- Indexing] in 'LlvmBitcodeAst'.
        | otherwise =
            bindEnv (binderIdent b)
              (EVVal (fromMaybe
                (error "MstgToLlvmBitcode.bindTopArgs: overflow slot out of range")
                (indexList ovfVals (capOff + j - (limit - 1)))) ty)
  mapM_ bind (zip [0 :: Int ..] (zip args argTys))

-- | Top-level function: direct form, or an SSA phi backedge loop when
-- the function is self-tail-recursive.
lowerTopFun :: Ctx -> AstBinder -> [AstBinder] -> AstExpr -> M ()
lowerTopFun ctx binder args body = do
  let self = binderIdent binder
      funName = mangleTop self
  sig <- topFunSig ctx self
  let retTy = sigRet sig
  linkage <- case binderExported binder of
    Just True -> pure LExternal
    _ -> pure LInternal
  if isSelfTail self body
    then lowerLoopFun ctx funName self sig linkage args body
    else do
      -- The body is in tail position: 'lowerTail' exposes
      -- uniform-signature callees to @musttail@ (and accounts all
      -- other cross-function tail calls against the direct-depth
      -- fuel); every non-call tail lowers exactly as before.
      ((), blocks, _) <-
        withFuncBody (funName ++ ".entry") (ctxTops ctx) (do
          setCap (if sigCap sig then Just (ValArg 0) else Nothing)
          bindTopArgs sig args
          lowerTail ctx self sig body)
      checkBlocks blocks
      addFunc (mkFunc funName linkage CCTail retTy (sigParamAttrs sig) [] [] blocks)

-- | Self-tail-recursive function as a phi backedge loop. Register
-- parameters (including a forwarded '%cap') circulate as header
-- phis; packed overflow arguments reload from the incoming
-- @ptr %overflow@ allocation each iteration, and backedges store
-- the next iteration's overflow values there before branching, so
-- the loop holds O(1) native stack across any arity
-- ('INV-STACK-001').
lowerLoopFun
  :: Ctx
  -> String
  -> AstIdent
  -> Sig
  -> Linkage
  -> [AstBinder]
  -> AstExpr
  -> M ()
lowerLoopFun ctx funName self sig linkage args body = do
  let entry = funName ++ ".entry"
      hdr = funName ++ ".loop"
      ptys = sigParams sig
      retTy = sigRet sig
      packed = not (null (sigOverflow sig))
      nPhi = length ptys - (if packed then 1 else 0)
  triple <- getTriple
  let limit = targetFastccGprLimit triple
      capOff = if sigCap sig then 1 else 0
  argTys <- mapM argRepType args
  if argTys /= sigUserRegs sig ++ sigOverflow sig
    then lowerFail "MstgToLlvmBitcode: internal: parameter count drift"
    else pure ()
  ((), blocks, backs) <-
    withFuncBody entry (ctxTops ctx) (do
      setCap (if sigCap sig then Just (ValArg 0) else Nothing)
      _ <- emit (IBr hdr)
      beginBlock hdr
      phis <-
        mapM (\(i, ty) -> emitV (IPhi ty [(ValArg i, entry)]))
          (zip [0 :: Int ..] (take nPhi ptys))
      setLoop (Just (LoopInfo hdr entry (map phiIndex phis) ptys self))
      ovfVals <-
        if packed
          then loadOverflowArgs sig (ValArg (limit - 1))
          else pure []
      -- Register-kept slots circulate as header phis (see 'patchLoop'
      -- below); packed overflow slots reload per iteration, so both
      -- lookups below always succeed. An unreachable mismatch fails
      -- loudly instead of throwing 'Prelude.!!'. See Note [Total
      -- Indexing] in 'LlvmBitcodeAst'.
      let bindArg (j, (b, ty))
            | capOff + j < nPhi =
                bindEnv (binderIdent b)
                  (EVVal (phiAt (capOff + j)) (ptyAt (capOff + j)))
            | otherwise =
                bindEnv (binderIdent b)
                  (EVVal (ovfAt (capOff + j - (limit - 1))) ty)
          phiAt k = fromMaybe
            (error "MstgToLlvmBitcode.lowerLoopFun: phi index out of range")
            (indexList phis k)
          ptyAt k = fromMaybe
            (error "MstgToLlvmBitcode.lowerLoopFun: param type index out of range")
            (indexList ptys k)
          ovfAt k = fromMaybe
            (error "MstgToLlvmBitcode.lowerLoopFun: overflow slot out of range")
            (indexList ovfVals k)
      mapM_ bindArg (zip [0 :: Int ..] (zip args argTys))
      lowerTail ctx self sig body)
  patched <- patchLoop hdr entry ptys nPhi backs blocks
  checkBlocks patched
  addFunc (mkFunc funName linkage CCTail retTy (sigParamAttrs sig) [] [] patched)
  where
    phiIndex (ValTmp k) = k
    phiIndex _ = -1

-- | Complete loop header phis once backedges are known.
-- | Complete loop header phis: @nPhi@ leading parameters (the
-- register file, including a forwarded '%cap') circulate as phis;
-- packed overflow arguments reload per iteration and never join the
-- phi prefix.
patchLoop
  :: String -> String -> [LlvmType] -> Int -> [(String, [LlvmValue])] -> [LlvmBlock] -> M [LlvmBlock]
patchLoop hdr entry ptys nPhi backs blocks = mapM patch blocks
  where
    kept = take nPhi ptys
    patch blk
      | blockName blk == hdr = do
          let (prefix, rest) = splitAt nPhi (blockInsts blk)
          mapM_ requirePhi prefix
          mapM_ checkBack backs
          pure blk { blockInsts = completed ++ rest }
      | otherwise = pure blk
    requirePhi (IPhi _ _) = pure ()
    requirePhi _ =
      lowerFail "MstgToLlvmBitcode: loop header top is not a phi"
    checkBack (_, vals)
      | length vals == nPhi = pure ()
      | otherwise =
          lowerFail
            "MstgToLlvmBitcode: self tail call arity differs from parameters"
    -- 'checkBack' above fails closed unless every backedge carries
    -- exactly @nPhi@ values, and @kept@ holds exactly @nPhi@ entries,
    -- so the lookup below always succeeds; an unreachable mismatch
    -- fails loudly instead of throwing 'Prelude.!!'. See Note [Total
    -- Indexing] in 'LlvmBitcodeAst'.
    completed =
      [ IPhi ty ((ValArg i, entry) : [(backVal i b vals, b) | (b, vals) <- backs])
      | (i, ty) <- zip [0 :: Int ..] kept
      ]
      where
        backVal i _ vals = fromMaybe
          (error "MstgToLlvmBitcode.patchLoop: backedge value index out of range")
          (indexList vals i)

-- | Top-level nullary closure: a memoized global thunk object plus
-- a uniform 'thunkCodeTy' code function. Payload 0 is the code
-- pointer; each captured global address rides its own pointer lane.
lowerTopThunk :: Ctx -> AstBinder -> [AstIdent] -> AstExpr -> M ()
lowerTopThunk ctx binder free body = do
  let self = binderIdent binder
      objName = mangleTop self
      codeName = objName ++ ".code"
  resultTys <- case lookup self (ctxTopTypes ctx) of
    Just tys -> pure tys
    Nothing -> lowerFail "MstgToLlvmBitcode: internal: result type lost"
  _ <- checkThunkable resultTys
  addrVals <- mapM (topFreeAddrOpt ctx) free
  let captured = [entry | Just entry <- addrVals]
  ((), blocks, _) <-
    withFuncBody (codeName ++ ".entry") (ctxTops ctx) (do
      unpackGlobalEnv captured
      (v, vt) <- lowerVal ctx body
      res <- thunkResult (v, vt)
      _ <- emit (IRet (Just (thunkRetTy, res)))
      pure ())
  checkBlocks blocks
  addFunc
    (mkFunc codeName LInternal CCFast thunkRetTy [(TyPtr, [])] [] [] blocks)
  let nPayloads = 1 + length captured
      sty = objType nPayloads
      lanes =
        ConstInt i64 0
          : ConstGlobalAddr codeName
          : concat
            [[ConstInt i64 0, ConstGlobalAddr g] | (_, _, g) <- captured]
      initConst =
        ConstStruct
          (ConstInt i64 thunkTag : lanes)
  addGlobal
    (LlvmGlobal objName LInternal VDefault False sty
      (Just initConst) Nothing Nothing UANone [])

-- | Top-level constructor RHS: a lazy global thunk building the value.
lowerTopThunkCon :: Ctx -> AstBinder -> AstIdent -> [AstArg] -> M ()
lowerTopThunkCon ctx binder con args =
  lowerTopThunk ctx binder [] (AstCon con args [])

-- | Single lane-pair-compatible result type for thunk code.
checkThunkable :: [LlvmType] -> M LlvmType
checkThunkable [t]
  | thunkable t = pure t
  where
    thunkable (TyInt _) = True
    thunkable TyPtr = True
    thunkable TyFloat = True
    thunkable TyDouble = True
    thunkable _ = False
checkThunkable _ =
  lowerFail "MstgToLlvmBitcode: thunk with multi-value or unsupported result"

-- | Unpack an address environment: each payload holds the address of
-- a global; forcing it yields the value (memoized, single
-- evaluation). Scalar globals load the word lane of the forced
-- (indirection) object.
unpackGlobalEnv :: [(AstIdent, LlvmType, String)] -> M ()
unpackGlobalEnv [] = pure ()
unpackGlobalEnv captured = do
  let envPtr = ValArg 0
  mapM_ (unpackOne envPtr) (zip [0 :: Int ..] captured)
  where
    unpackOne envPtr (idx, (ident, ty, _)) = do
      addr <- loadPtr envPtr (1 + idx)
      forced <- forceObj addr
      val <- case ty of
        TyPtr -> pure forced
        _ -> do
          w <- loadWord forced 0
          coerceFromWord (w, i64) ty
      bindEnv ident (EVVal val ty)

-- | Address of a module-global free variable, or 'Nothing' for
-- function references (direct calls resolve through the module).
topFreeAddrOpt
  :: Ctx -> AstIdent -> M (Maybe (AstIdent, LlvmType, String))
topFreeAddrOpt ctx ident = case lookup ident (ctxTops ctx) of
  Just (EVVal (ValGlobal g) _) -> do
    ty <- case lookup ident (ctxTopTypes ctx) of
      Just [t] -> pure t
      _ ->
        lowerFail
          ("MstgToLlvmBitcode: global free variable without scalar type: "
             ++ show ident
          )
    pure (Just (ident, ty, g))
  Just (EVFun {}) -> pure Nothing
  Just (EVStr name _) -> pure (Just (ident, TyPtr, name))
  _ ->
    lowerFail
      ("MstgToLlvmBitcode: free variable not in module: " ++ show ident)

-- ---------------------------------------------------------------------------
-- * Self-contained runtime prelude
-- ---------------------------------------------------------------------------

-- | External @malloc@ declaration (fresh memory; @noalias@ return).
mallocDecl :: LlvmFunc
mallocDecl =
  mkDecl "malloc" LExternal CCC TyPtr [(i64, [])] [ANoAlias] []

-- | External @llvm.trap@ declaration.
trapDecl :: LlvmFunc
trapDecl =
  mkDecl "llvm.trap" LExternal CCC TyVoid [] [] [ANoreturn]

-- | External @putchar@ declaration.
putcharDecl :: LlvmFunc
putcharDecl =
  mkDecl "putchar" LExternal CCC i32 [(i32, [])] [] []

-- | External POSIX @write@ declaration (file-descriptor byte output
-- for 'mstg.putErr'; See Note [Standard Handles]).
writeDecl :: LlvmFunc
writeDecl =
  mkDecl "write" LExternal CCC i64 [(i32, []), (TyPtr, []), (i64, [])] [] []

-- | External @exit@ declaration (See Note [Diagnostic Bottoms]).
exitDecl :: LlvmFunc
exitDecl =
  mkDecl "exit" LExternal CCC TyVoid [(i32, [])] [] [ANoreturn]

-- | External libc file declarations (See Note [Harness File Writes]):
-- 'fopen'/'fclose' bracket withFile handles, 'fwrite'/'fputc' sink
-- bytes, 'strlen' sizes NUL-terminated paths, 'free' releases the
-- packed path buffer after 'fopen' has consumed it.
fopenDecl, fcloseDecl, fwriteDecl, fputcDecl, strlenDecl, freeDecl :: LlvmFunc
fopenDecl =
  mkDecl "fopen" LExternal CCC TyPtr [(TyPtr, []), (TyPtr, [])] [] []
fcloseDecl =
  mkDecl "fclose" LExternal CCC i32 [(TyPtr, [])] [] []
fwriteDecl =
  mkDecl "fwrite" LExternal CCC i64
    [(TyPtr, []), (i64, []), (i64, []), (TyPtr, [])] [] []
fputcDecl =
  mkDecl "fputc" LExternal CCC i32 [(i32, []), (TyPtr, [])] [] []
strlenDecl =
  mkDecl "strlen" LExternal CCC i64 [(TyPtr, [])] [] []
freeDecl =
  mkDecl "free" LExternal CCC TyVoid [(TyPtr, [])] [] []

-- ---------------------------------------------------------------------------
-- * Base-library runtime builtins (Show/IO fragment)
-- ---------------------------------------------------------------------------
--
-- The benchmark programs print their results with ordinary 'print' and
-- sequence 'IO' with the state token. The whole fragment below gives
-- those base calls executable meaning inside freestanding LLVM bitcode
-- (no @.ll@, no external runtime beyond libc 'malloc'/'calloc',
-- 'putchar', 'ecvt' and 'strtod'):
--
-- * 'hPutStr2' on the 'stdout' handle writes a @[Char]@ heap spine
--   byte by byte with 'putchar', and on the 'stderr' handle with
--   POSIX 'write' to file descriptor 2 (See Note [Standard Handles]),
--   appending @'\n'@ when its flag is the 'True' constructor
--   ('hPutStrLn'); any other handle or a malformed spine aborts
--   loudly instead of misprinting.
-- * 'GHC.Internal.Err.error' prints its message to file descriptor 2
--   and aborts; 'GHC.Internal.System.Exit.exitFailure' exits with
--   status 1 (See Note [Diagnostic Bottoms]).
-- * 'hSetBuffering1' is a write-through no-op returning the state
--   (See Note [Buffering Is Write-Through]).
-- * 'itos'/'showWord' render exact decimal digits (correct for every
--   'Int#'/'Word#', including 'minBound', via unsigned arithmetic).
-- * 'show' for 'Double' computes the shortest round-trip decimal with
--   a libc 'ecvt' precision loop plus 'strtod' verification and
--   formats it exactly per 'formatRealFloat' 'FFGeneric' ('0.1' to
--   '9999999' plain, scientific otherwise, @".0"@ for integral values).
-- * @ShowS@ difference-list fragments ('$fShowTuple2_go',
--   '$fShowTuple3_go', specialized 'sshowSignedFloat', 'reverse1'
--   results) evaluate to ordinary @[Char]@ heap values.
-- * 'ByteArray#'/'MutableByteArray#' are zeroed 'calloc' word arrays
--   ('unsafeFreezeByteArray#' is identity); 'MutVar#' cells are single
--   fresh words. Every state token is operationally null: effects are
--   pure memory sequencing, which is exactly what the LLVM optimizer
--   (and its loop vectorizer) observes.
--
-- Anything outside this fragment -- a non-standard handle, an unknown
-- 'showPos' function, a non-'ShowS' element in a tuple fragment list,
-- a malformed string spine -- aborts the program ('mstg.abort') or
-- fails lowering loudly. No silent miscompilation.
--
-- Note [Standard Handles]
-- ~~~~~~~~~~~~~~~~~~~~~~~
-- Handles are erased at the builtin boundary: 'hPutStr2Builtin' matches
-- the handle argument by identity and dispatches to a fixed descriptor
-- ('stdout' to file descriptor 1 via 'putchar' in 'mstg.putStr',
-- 'stderr' to file descriptor 2 via POSIX 'write' in 'mstg.putErr').
-- 'withFile1' (See Note [Harness File Writes]) passes the 'FILE*' its
-- 'fopen' returned through the same boundary. No other handle has a
-- lowering, so any other handle refuses loudly at compile time; a
-- malformed spine or a short write traps at run time.
-- See Note [Standard Handles] at 'hPutStr2Builtin' and 'emitPutErrHelp'.
--
-- Note [Diagnostic Bottoms]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'GHC.Internal.Err.error' and 'GHC.Internal.System.Exit.exitFailure'
-- are the program's fail-loudly exits. 'error' forces its message to
-- weak head normal form, writes the evaluated prefix to file
-- descriptor 2 with 'mstg.putErr' (the @prog: @ prefix and 'CallStack'
-- rendering native prints are diagnostics-only bytes on a stream the
-- runner never compares, so they are omitted), then traps through
-- 'mstg.abort'. 'exitFailure' calls libc 'exit' with status 1
-- directly. Both are dead paths on every valid benchmark input (the
-- native oracle proves it); a genuine trigger fails loudly instead of
-- continuing with a fabricated value. The nullary division-error
-- helpers ('divZeroError', 'overflowError') trap the same way, as do
-- the 'ioError' family (See Note [Frozen Call Stacks and IO Errors]),
-- 'Data.ByteString.moduleError' (the bytestring bounds-error bottom:
-- semantically 'error' with a module prefix, so the same
-- force-print-trap contract; its unit is matched version-agnostically
-- (see 'isExtFn') because 'identUnit' pins the installed version) and
-- 'patError' (the incomplete-pattern bottom, whose unboxed message
-- aborts like 'errorWithoutStackTrace') and
-- 'GHC.Internal.Control.Monad.Fail.$fMonadFailIO_$cfail' (the
-- 'MonadFail IO' 'fail' method behind do-notation pattern-match
-- failure: semantically 'ioError' of 'userError', an abort carrying
-- the message on the handler-free fragment, so it forces and prints
-- its message exactly like 'error').
-- A bottom in scrutinee position traps the same way and binds
-- 'undef' lanes ('lowerBottomScrutinee'). Every bottom produces only
-- a single-lane placeholder in value position, so a tail call to one
-- ('isBottomCallee') returns the expected type's 'undef' ('retBottom')
-- in the dead continuation block instead of coercing: notably, a
-- dead divisor check inside a multi-lane pair-returning join point
-- terminates with a pair-typed 'undef' no live path observes.
-- See Note [Diagnostic Bottoms] at 'errorBuiltin',
-- 'exitFailureBuiltin', 'divErrorBuiltin', 'isBottomCallee',
-- 'retBottom', 'moduleErrorBuiltin', 'patErrorBuiltin',
-- 'failBuiltin' and 'lowerBottomScrutinee'.
--
-- Note [Buffering Is Write-Through]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'hSetBuffering1' is lowered to a no-op returning the state: every
-- 'hPutStr2' already writes through to its descriptor immediately, so
-- the observable byte stream on each descriptor is identical with any
-- buffering mode for single-threaded programs (buffering only changes
-- syscall batching, never bytes). Modes other than 'LineBuffering'
-- ('BlockBuffering', 'NoBuffering') are accepted on the same
-- grounds; programs racing two descriptors from multiple Haskell
-- threads are outside the supported fragment and refuse elsewhere.
-- See Note [Buffering Is Write-Through] at 'hSetBufferingBuiltin'.

-- | 'ShowS' heap-object tag (distinct from thunk/indirection tags and
-- every data constructor tag).
showsTag, showsKindFun, showsKindSshow, showsFkDouble2 :: Integer
showsTag = 911
showsKindFun = 1
showsKindSshow = 2
showsFkDouble2 = 0

-- | A compiler-known base binding identity.
baseIdent :: String -> String -> AstIdent
baseIdent modName name =
  AstIdent BindingEntity (Just "ghc-internal") (Just modName) "v" name
    Nothing
    Nothing

-- | A compiler-known data constructor identity. Constructor table
-- entries parse with 'ConstructorEntity' in namespace @"d"@
-- ('readIdent' enforces @ns == "d"@), so the exact-identity match in
-- 'findCon' needs the same entity and namespace; a @"v"@ binding
-- identity never compares equal.
conIdent :: String -> String -> AstIdent
conIdent modName name =
  AstIdent ConstructorEntity (Just "ghc-internal") (Just modName) "d" name
    Nothing
    Nothing

-- | The 'stdout' handle (See Note [Standard Handles]).
stdoutIdent :: AstIdent
stdoutIdent = baseIdent "GHC.Internal.IO.Handle.FD" "stdout"

-- | The 'stderr' handle (See Note [Standard Handles]).
stderrIdent :: AstIdent
stderrIdent = baseIdent "GHC.Internal.IO.Handle.FD" "stderr"

-- | The only supported 'showPos' argument of specialized
-- 'sshowSignedFloat': 'Double' rendering.
showDoubleFnIdent :: AstIdent
showDoubleFnIdent = baseIdent "GHC.Internal.Float" "$fShowDouble2"

-- | The precedence constant @show@ passes to the specialized
-- 'sshowSignedFloat' (see 'sshowDoubleBuiltin'): the pinned oracle
-- evaluates @GHC.Internal.Float.minExpt@ to @0@.
minExptIdent :: AstIdent
minExptIdent = baseIdent "GHC.Internal.Float" "minExpt"

-- | Constructor identities the builtins resolve dynamically (tags come
-- from the document's own constructor table, never hard-coded).
listConsIdent, listNilIdent, boolTrueIdent, boolFalseIdent :: AstIdent
listConsIdent = conIdent "GHC.Internal.Types" ":"
listNilIdent = conIdent "GHC.Internal.Types" "[]"
boolTrueIdent = conIdent "GHC.Internal.Types" "True"
boolFalseIdent = conIdent "GHC.Internal.Types" "False"

boxIdent :: String -> AstIdent
boxIdent = conIdent "GHC.Internal.Types"

-- | Document tags the builtins need, resolved once per document.
data RtTags = RtTags
  { rtCons :: Integer
  , rtNil :: Integer
  , rtTrue :: Integer
  , rtIBox :: Integer
  , rtWBox :: Integer
  , rtChar :: Integer
  }

resolveRtTags :: Ctx -> M RtTags
resolveRtTags ctx = do
  cons <- fst <$> findCon ctx listConsIdent
  nil <- fst <$> findCon ctx listNilIdent
  tru <- fst <$> findCon ctx boolTrueIdent
  ibox <- fst <$> findCon ctx (boxIdent "I#")
  wbox <- fst <$> findCon ctx (boxIdent "W#")
  char <- fst <$> findCon ctx (boxIdent "C#")
  pure (RtTags cons nil tru ibox wbox char)

-- | Constructor table entries the base-runtime helpers need that a
-- module's own constructor table may omit: the frontend only records
-- constructors the module mentions, but every document unconditionally
-- emits the @[Char]@-spine and @Show@ helpers, which need @(:)@,
-- @[]@, 'True', 'False', and the 'I#'/'W#' boxes the @itos@/
-- @showWord@ builtins unbox by tag, plus the 'C#' box the @unpackCString#@/
-- @unpackCStringUtf8#@ builtins allocate per character. Missing entries
-- are synthesized with the tag from the document's own tycon table when
-- present; only 'I#'/'W#'/'C#' (absent from the tycon table unless the
-- module cases on a box, yet needed by the unbox-tag check and the
-- unpack helpers) fall back to their GHC-canonical tag, which is
-- forced: a single-constructor type's first tag is 1. Field counts
-- mirror the fixed GHC data definitions.
runtimeConFallbacks :: [AstConstructor] -> [AstTycon] -> [AstConstructor]
runtimeConFallbacks present tycons =
  [ AstConstructor con tyconId tag arity (FieldReps (map AstRep reps))
  | (conModule, tyconName, conName, reps, arity, canonTag) <- wanted
  , let con = conIdent conModule conName
  , not (Set.member (show con) presentSet)
  , let (tyconId, tag) = resolveRuntimeTag conModule tyconName con canonTag
  ]
  where
    -- Set probe instead of a per-candidate 'notElem' scan (see Note
    -- [B3 LLVM Emit Perf]); 'wanted' is fixed and tiny.
    presentSet = identSet [c | AstConstructor c _ _ _ _ <- present]
    wanted =
      [ ("GHC.Internal.Types", "List", ":", ["lifted", "lifted"], 2, 2)
      , ("GHC.Internal.Types", "List", "[]", [], 0, 1)
      , ("GHC.Internal.Types", "Bool", "True", [], 0, 2)
      , ("GHC.Internal.Types", "Bool", "False", [], 0, 1)
      , ("GHC.Internal.Types", "Int", "I#", ["int"], 1, 1)
      , ("GHC.Internal.Types", "Word", "W#", ["word"], 1, 1)
      , ("GHC.Internal.Types", "Char", "C#", ["word"], 1, 1)
      -- Canonical 'Integer' constructors (see Note [Canonical Integer
      -- Bignum Lowering]): 'IS' carries the 'Int#' magnitude word,
      -- 'IP'/'IN' carry the 'BigNat#' word-array pointer. Tags mirror
      -- the GHC declaration order.
      , ("GHC.Internal.Bignum.Integer", "Integer", "IS", ["int"], 1, 1)
      , ("GHC.Internal.Bignum.Integer", "Integer", "IP", ["unlifted"], 1, 2)
      , ("GHC.Internal.Bignum.Integer", "Integer", "IN", ["unlifted"], 1, 3)
      ]
    resolveRuntimeTag conModule tyconName con canonTag =
      case find (isTyconEntry conModule tyconName) tycons of
        Just (AstTycon tyconId entries) ->
          case lookup con entries of
            Just tag -> (tyconId, tag)
            Nothing -> (tyconId, canonTag)
        Nothing ->
          ( AstIdent TyconEntity (Just "ghc-internal")
              (Just conModule) "t" tyconName Nothing Nothing
          , canonTag
          )
    isTyconEntry conModule tyconName (AstTycon tyconId _) =
      identModule tyconId == Just conModule
        && identName tyconId == tyconName

-- | The shared @True@/@False@ globals (emitted by
-- 'declareNullaries'): 'eqString' boxes its verdict with the same
-- objects every other 'Bool' in the module observes, so
-- pointer-identity checks agree.
trueGlobal, falseGlobal :: Ctx -> M LlvmValue
trueGlobal ctx = case lookup boolTrueIdent (ctxTops ctx) of
  Just (EVVal (ValGlobal g) _) -> pure (ValGlobal g)
  _ -> lowerFail "MstgToLlvmBitcode: internal: missing True global"
falseGlobal ctx = case lookup boolFalseIdent (ctxTops ctx) of
  Just (EVVal (ValGlobal g) _) -> pure (ValGlobal g)
  _ -> lowerFail "MstgToLlvmBitcode: internal: missing False global"

-- | The shared @[]@ global (emitted by 'declareNullaries').
nilGlobal :: Ctx -> M LlvmValue
nilGlobal ctx = case lookup listNilIdent (ctxTops ctx) of
  Just (EVVal (ValGlobal g) _) -> pure (ValGlobal g)
  _ -> lowerFail "MstgToLlvmBitcode: internal: missing [] global"

-- | Allocate one @(:)@ cell: @[consTag, headWord, tailPtr]@.
consCell :: Integer -> (LlvmValue, LlvmType) -> (LlvmValue, LlvmType) -> M LlvmValue
consCell consTag headVal tailVal = do
  (obj, _) <- allocObject (intConst i64 consTag) [headVal, tailVal]
  pure obj

-- | Cons one character ahead of a list: the character rides in a
-- genuine @C#@ box in the pointer lane (See Note [CString
-- Unpacking]), so every consumer observes the same list any other
-- producer builds. Callers pass the character as @i64@.
consCharCell :: LlvmValue -> LlvmValue -> M LlvmValue
consCharCell ch rest =
  emitV
    (ICall TailNone CCFast (TyFun TyPtr [i64, TyPtr] False)
      (ValGlobal "mstg.consChar") [ch, rest] [])

-- | @mstg.consChar(ch, rest)@: one @C#@ box for @ch@ ahead of @rest@
-- (See Note [CString Unpacking]).
emitConsCharHelp :: Integer -> Integer -> M ()
emitConsCharHelp consTag charTag = do
  let name = "mstg.consChar"
  ((), blocks, _) <- withFuncBody (name ++ ".entry") [] $ do
    let ch = ValArg 0
        rest = ValArg 1
    (box, _) <- allocObject (intConst i64 charTag) [(ch, i64)]
    cell <- consCell consTag (box, TyPtr) (rest, TyPtr)
    _ <- emit (IRet (Just (TyPtr, cell)))
    pure ()
  checkBlocks blocks
  addFunc
    (mkFunc name LInternal CCFast TyPtr [(i64, []), (TyPtr, [])] [] [] blocks)

-- | Emit a trap block and terminate the current block with it.
trapHere :: M ()
trapHere = do
  let abortTy = TyFun TyVoid [] False
  _ <- emit (ICall TailNone CCFast abortTy (ValGlobal "mstg.abort") [] [])
  _ <- emit IUnreachable
  pure ()

-- | Branch on a condition, joining both arms with a phi. Each arm must
-- leave the current block inside its own region (the combinator closes
-- both with branches to the join).
branchVal
  :: LlvmType -> LlvmValue -> M (LlvmValue, LlvmType) -> M (LlvmValue, LlvmType)
  -> M LlvmValue
branchVal ty cond thenM elseM = do
  tBlock <- fresh "br.t"
  fBlock <- fresh "br.f"
  jBlock <- fresh "br.j"
  _ <- emit (ICondBr cond tBlock fBlock)
  beginBlock tBlock
  -- Coercions land in the arm blocks, never in the join: the join
  -- block must start with the phi (the writer and LLVM reject any
  -- instruction ahead of it).
  (tv, tt) <- thenM
  tv' <- coerceTo (tv, tt) ty
  tExit <- currentBlock
  _ <- emit (IBr jBlock)
  beginBlock fBlock
  (fv, ft) <- elseM
  fv' <- coerceTo (fv, ft) ty
  fExit <- currentBlock
  _ <- emit (IBr jBlock)
  beginBlock jBlock
  emitV (IPhi ty [(tv', tExit), (fv', fExit)])

-- | 'branchVal' whose result rides as a typed pair, for nesting a
-- join inside another join arm.
branchValP
  :: LlvmType -> LlvmValue -> M (LlvmValue, LlvmType) -> M (LlvmValue, LlvmType)
  -> M (LlvmValue, LlvmType)
branchValP ty cond thenM elseM = do
  v <- branchVal ty cond thenM elseM
  pure (v, ty)

-- | External @calloc@ declaration (zeroed fresh memory).
callocDecl :: LlvmFunc
callocDecl =
  mkDecl "calloc" LExternal CCC TyPtr [(i64, []), (i64, [])] [] []

-- | External @clock_gettime@ declaration (See Note [Monotonic Clock
-- Foreign Calls]): POSIX monotonic\/wall clock read through an
-- out-pointer @struct timespec@.
clockGettimeDecl :: LlvmFunc
clockGettimeDecl =
  mkDecl "clock_gettime" LExternal CCC i32 [(i32, []), (TyPtr, [])] [] []

-- | External @memcmp@\/@memmove@\/@memset@ declarations (See Note
-- [Byte-Array Bulk Operations]): bulk byte-array traffic over pinned
-- 'calloc' buffers. @memmove@ admits overlap; @memcmp@ compares
-- unsigned bytes; @memset@ fills with the low 8 bits of an @int@.
memcmpDecl :: LlvmFunc
memcmpDecl =
  mkDecl "memcmp" LExternal CCC i32 [(TyPtr, []), (TyPtr, []), (i64, [])] [] []

-- | External @memmove@ declaration (see Note [Byte-Array Bulk
-- Operations]).
memmoveDecl :: LlvmFunc
memmoveDecl =
  mkDecl "memmove" LExternal CCC TyPtr [(TyPtr, []), (TyPtr, []), (i64, [])] [] []

-- | External @memset@ declaration (see Note [Byte-Array Bulk
-- Operations]).
memsetDecl :: LlvmFunc
memsetDecl =
  mkDecl "memset" LExternal CCC TyPtr [(TyPtr, []), (i32, []), (i64, [])] [] []

-- | External @sched_yield@ declaration (see Note [Threads and Blocking
-- MVars]): the calling thread yields its timeslice. Used by the
-- slow-path refill spin and the blocking 'MVar#' spins. Always
-- available from libc on every target, so the declaration is
-- unconditional exactly like the other libc declarations.
schedYieldDecl :: LlvmFunc
schedYieldDecl =
  mkDecl "sched_yield" LExternal CCC i32 [] [] []

-- | External @ecvt@ declaration: correctly-rounded decimal digits plus
-- decimal-point position and sign for a non-negative finite 'Double'.
ecvtDecl :: LlvmFunc
ecvtDecl =
  mkDecl "ecvt" LExternal CCC TyPtr [(TyDouble, []), (i32, []), (TyPtr, []), (TyPtr, [])] [] []

-- | External @strtod@ declaration.
strtodDecl :: LlvmFunc
strtodDecl =
  mkDecl "strtod" LExternal CCC TyDouble [(TyPtr, []), (TyPtr, [])] [] []

-- | General C foreign declaration (see Note [General C Foreign
-- Calls]): one @CCC@ declaration per recorded
-- @(label, return, parameters)@ triple, exactly matching the call
-- sites that recorded it (see 'noteForeignDecl'), so
-- 'canonicalizeModule' merges them without conflict and
-- 'auditModuleQualityWith' sees prototype agreement.
foreignDecl :: (String, LlvmType, [LlvmType]) -> LlvmFunc
foreignDecl (label, ret, params) =
  mkDecl label LExternal CCC ret (map (, []) params) [] []

-- | Apply one @ShowS@ heap object to a @[Char]@ tail: function
-- fragments call through; specialized 'sshowSignedFloat' fragments
-- interpret the captured sign/precedence/value exactly per base
-- ('-' plus parentheses when the precedence exceeds 6).
showSApply :: LlvmValue -> LlvmValue -> M (LlvmValue, LlvmType)
showSApply frag rest = do
  kind <- loadWord frag 0
  isFun <- emitV (ICmp ICmpEq i64 kind (intConst i64 showsKindFun))
  v <- branchVal TyPtr isFun
    (do let funTy = TyFun TyPtr [TyPtr] False
        code <- loadPtr frag 1
        v <- emitV (ICall TailNone CCFast funTy code [rest] [])
        pure (v, TyPtr))
    (do isSshow <- emitV (ICmp ICmpEq i64 kind (intConst i64 showsKindSshow))
        tBad <- fresh "shows.bad"
        tSshow <- fresh "shows.sshow"
        _ <- emit (ICondBr isSshow tSshow tBad)
        beginBlock tBad
        trapHere
        beginBlock tSshow
        fkind <- loadWord frag 1
        isDouble <- emitV (ICmp ICmpEq i64 fkind (intConst i64 showsFkDouble2))
        tDouble <- fresh "shows.double"
        _ <- emit (ICondBr isDouble tDouble tBad)
        beginBlock tDouble
        prec <- loadWord frag 2
        xbits <- loadWord frag 3
        expShift <- emitV (IBinop BLShr [] i64 xbits (intConst i64 52))
        expb <- emitV (IBinop BAnd [] i64 expShift (intConst i64 0x7FF))
        mant <- emitV (IBinop BAnd [] i64 xbits (intConst i64 0xFFFFFFFFFFFFF))
        special <- emitV (ICmp ICmpEq i64 expb (intConst i64 0x7FF))
        mantZero <- emitV (ICmp ICmpEq i64 mant (intConst i64 0))
        notMantZero <- emitV (IBinop BXor [] (TyInt 1) mantZero one1)
        isNan <- emitV (IBinop BAnd [] (TyInt 1) special notMantZero)
        signb <- emitV (ICmp ICmpSlt i64 xbits (intConst i64 0))
        notNan <- emitV (IBinop BXor [] (TyInt 1) isNan one1)
        neg <- emitV (IBinop BAnd [] (TyInt 1) signb notNan)
        mag <- emitV (IBinop BAnd [] i64 xbits (intConst i64 0x7FFFFFFFFFFFFFFF))
        xmag <- emitV (ISelect i64 neg mag xbits)
        parens <- emitV (ICmp ICmpSgt i64 prec (intConst i64 6))
        useParens <- emitV (IBinop BAnd [] (TyInt 1) neg parens)
        vParen <- branchVal TyPtr useParens
          (do closeR <- consCharCell (intConst i64 41) rest
              inner <- emitV
                (ICall TailNone CCFast (TyFun TyPtr [i64, TyPtr] False)
                  (ValGlobal "mstg.showDouble") [xmag, closeR] [])
              dash <- consCharCell (intConst i64 45) inner
              d <- consCharCell (intConst i64 40) dash
              pure (d, TyPtr))
          (do inner <- emitV
                 (ICall TailNone CCFast (TyFun TyPtr [i64, TyPtr] False)
                   (ValGlobal "mstg.showDouble") [xmag, rest] [])
              vNeg <- branchVal TyPtr neg
                (do d <- consCharCell (intConst i64 45) inner
                    pure (d, TyPtr))
                (pure (inner, TyPtr))
              pure (vNeg, TyPtr))
        pure (vParen, TyPtr))
  pure (v, TyPtr)
  where
    one1 = ValConst (ConstInt (TyInt 1) 1)

-- | @mstg.tupleGo(frags, rest)@: left-nested 'ShowS' application with
-- @\',\'@ separators over a fragment list:
-- @go [s1..sn] r = s1 (\',\' : s2 (... (\',\' : sn r)))@.
emitTupleGoHelp :: RtTags -> M ()
emitTupleGoHelp tags = do
  let name = "mstg.tupleGo"
      consTag = rtCons tags
      sig = TyFun TyPtr [TyPtr, TyPtr] False
  ((), blocks, _) <- withFuncBody (name ++ ".entry") [] $ do
    let frags = ValArg 0
        rest = ValArg 1
    fobj <- forceObj frags
    tag <- loadTag fobj
    isNil <- emitV (ICmp ICmpEq i64 tag (intConst i64 (rtNil tags)))
    out <- branchVal TyPtr isNil
      (pure (rest, TyPtr))
      (do isCons <- emitV (ICmp ICmpEq i64 tag (intConst i64 consTag))
          tBad <- fresh "tgo.bad"
          tCons <- fresh "tgo.cons"
          tApply <- fresh "tgo.apply"
          _ <- emit (ICondBr isCons tCons tBad)
          beginBlock tBad
          trapHere
          beginBlock tCons
          headObj <- loadPtr fobj 0
          frag <- forceObj headObj
          fragTag <- loadTag frag
          isShows <- emitV (ICmp ICmpEq i64 fragTag (intConst i64 showsTag))
          _ <- emit (ICondBr isShows tApply tBad)
          beginBlock tApply
          tailObj <- loadPtr fobj 1
          nextTail <- forceObj tailObj
          tailTag <- loadTag nextTail
          tailNil <- emitV (ICmp ICmpEq i64 tailTag (intConst i64 (rtNil tags)))
          v <- branchVal TyPtr tailNil
            (showSApply frag rest)
            (do r2 <- emitV
                  (ICall TailNone CCFast sig (ValGlobal name) [nextTail, rest] [])
                comma <- consCharCell (intConst i64 44) r2
                showSApply frag comma)
          pure (v, TyPtr))
    _ <- emit (IRet (Just (TyPtr, out)))
    pure ()
  checkBlocks blocks
  addFunc (mkFunc name LInternal CCFast TyPtr [(TyPtr, []), (TyPtr, [])] [] [] blocks)

-- | Emit the UTF-8 encoding of one codepoint (an @i64@ word) through
-- a byte sink: 1--4 bytes by range, codepoints past @0x10FFFF@
-- trapping loudly. Shared by the three spine sinks below so packed
-- UTF-8 literals round-trip byte-identically (See Note [Foreign
-- Text Encoding]).
utf8Bytes :: LlvmValue -> (LlvmValue -> M ()) -> M ()
utf8Bytes w emitByte = do
  tooBig <- emitV (ICmp ICmpUgt i64 w (intConst i64 0x10FFFF))
  tBad <- fresh "utf8.bigbad"
  tOk <- fresh "utf8.bigok"
  _ <- emit (ICondBr tooBig tBad tOk)
  beginBlock tBad
  trapHere
  beginBlock tOk
  let shlLike k = emitV (IBinop BLShr [] i64 w (intConst i64 k))
      contByte = do
        v <- emitV (IBinop BAnd [] i64 w (intConst i64 0x3F))
        emitV (IBinop BOr [] i64 v (intConst i64 0x80))
      midByte k = do
        v <- shlLike k
        m <- emitV (IBinop BAnd [] i64 v (intConst i64 0x3F))
        emitV (IBinop BOr [] i64 m (intConst i64 0x80))
      leadByte k bits = do
        v <- shlLike k
        emitV (IBinop BOr [] i64 v (intConst i64 bits))
  c1 <- emitV (ICmp ICmpUlt i64 w (intConst i64 0x80))
  c2 <- emitV (ICmp ICmpUlt i64 w (intConst i64 0x800))
  c3 <- emitV (ICmp ICmpUlt i64 w (intConst i64 0x10000))
  _ <- branchVal i32 c1
    (do emitByte w
        pure (intConst i32 0, i32))
    (do x2 <- branchVal i32 c2
          (do b1 <- leadByte 6 0xC0
              emitByte b1
              b2 <- contByte
              emitByte b2
              pure (intConst i32 0, i32))
          (do x3 <- branchVal i32 c3
                (do b1 <- leadByte 12 0xE0
                    emitByte b1
                    b2 <- midByte 6
                    emitByte b2
                    b3 <- contByte
                    emitByte b3
                    pure (intConst i32 0, i32))
                (do b1 <- leadByte 18 0xF0
                    emitByte b1
                    b2 <- midByte 12
                    emitByte b2
                    b3 <- midByte 6
                    emitByte b3
                    b4 <- contByte
                    emitByte b4
                    pure (intConst i32 0, i32))
              pure (x3, i32))
        pure (x2, i32))
  pure ()

-- | @mstg.putStr(s, nl)@: write a @[Char]@ spine to file descriptor 1
-- byte by byte (UTF-8 via 'utf8Bytes'), appending @\'\\n\'@ when
-- @nl@ is set. Returns the state as a one-field struct for the
-- awaiting 'Solo#' case.
emitPutStrHelp :: RtTags -> M ()
emitPutStrHelp tags = do
  let name = "mstg.putStr"
      consTag = rtCons tags
      sig = TyFun (TyStruct False [TyPtr]) [TyPtr, TyInt 1] False
  ((), blocks, _) <- withFuncBody (name ++ ".entry") [] $ do
    let s = ValArg 0
        nl = ValArg 1
    obj <- forceObj s
    tag <- loadTag obj
    isNil <- emitV (ICmp ICmpEq i64 tag (intConst i64 (rtNil tags)))
    out <- branchVal (TyStruct False [TyPtr]) isNil
      (do vNl <- branchVal (TyStruct False [TyPtr]) nl
            (do _ <- emit
                  (ICall TailNone CCC (TyFun i32 [i32] False)
                    (ValGlobal "putchar") [ValConst (ConstInt i32 10)] [])
                buildStruct [TyPtr] [(s, TyPtr)])
            (buildStruct [TyPtr] [(s, TyPtr)])
          pure (vNl, TyStruct False [TyPtr]))
      (do isCons <- emitV (ICmp ICmpEq i64 tag (intConst i64 consTag))
          tBad <- fresh "put.bad"
          tCons <- fresh "put.cons"
          _ <- emit (ICondBr isCons tCons tBad)
          beginBlock tBad
          trapHere
          beginBlock tCons
          headBox <- loadPtr obj 0
          headForced <- forceObj headBox
          headTag <- loadTag headForced
          isChar <- emitV (ICmp ICmpEq i64 headTag (intConst i64 (rtChar tags)))
          tCharBad <- fresh "put.charbad"
          tCharOk <- fresh "put.charok"
          _ <- emit (ICondBr isChar tCharOk tCharBad)
          beginBlock tCharBad
          trapHere
          beginBlock tCharOk
          headW <- loadWord headForced 0
          _ <- utf8Bytes headW $ \b -> do
            ch <- emitV (ICast CTrunc b i32)
            _ <- emit
              (ICall TailNone CCC (TyFun i32 [i32] False)
                (ValGlobal "putchar") [ch] [])
            pure ()
          tailObj <- loadPtr obj 1
          nextTail <- forceObj tailObj
          r <- emitV
            (ICall TailNone CCFast sig (ValGlobal name)
              [nextTail, nl] [])
          pure (r, TyStruct False [TyPtr]))
    _ <- emit (IRet (Just (TyStruct False [TyPtr], out)))
    pure ()
  checkBlocks blocks
  addFunc
    (mkFunc name LInternal CCFast (TyStruct False [TyPtr])
      [(TyPtr, []), (TyInt 1, [])] [] [] blocks)

-- | @mstg.putErr(s, nl)@: like 'mstg.putStr' but to file descriptor 2
-- via POSIX 'write' (See Note [Standard Handles]). Each UTF-8 byte
-- goes through a one-byte caller-owned stack slot; a short write
-- traps.
emitPutErrHelp :: RtTags -> M ()
emitPutErrHelp tags = do
  let name = "mstg.putErr"
      consTag = rtCons tags
      sig = TyFun (TyStruct False [TyPtr]) [TyPtr, TyInt 1] False
  ((), blocks, _) <- withFuncBody (name ++ ".entry") [] $ do
    let s = ValArg 0
        nl = ValArg 1
    obj <- forceObj s
    tag <- loadTag obj
    isNil <- emitV (ICmp ICmpEq i64 tag (intConst i64 (rtNil tags)))
    out <- branchVal (TyStruct False [TyPtr]) isNil
      (do vNl <- branchVal (TyStruct False [TyPtr]) nl
            (do _ <- putByte (intConst i32 10)
                buildStruct [TyPtr] [(s, TyPtr)])
            (buildStruct [TyPtr] [(s, TyPtr)])
          pure (vNl, TyStruct False [TyPtr]))
      (do isCons <- emitV (ICmp ICmpEq i64 tag (intConst i64 consTag))
          tBad <- fresh "puterr.bad"
          tCons <- fresh "puterr.cons"
          _ <- emit (ICondBr isCons tCons tBad)
          beginBlock tBad
          trapHere
          beginBlock tCons
          headBox <- loadPtr obj 0
          headForced <- forceObj headBox
          headTag <- loadTag headForced
          isChar <- emitV (ICmp ICmpEq i64 headTag (intConst i64 (rtChar tags)))
          tCharBad <- fresh "puterr.charbad"
          tCharOk <- fresh "puterr.charok"
          _ <- emit (ICondBr isChar tCharOk tCharBad)
          beginBlock tCharBad
          trapHere
          beginBlock tCharOk
          headW <- loadWord headForced 0
          _ <- utf8Bytes headW putByte
          tailObj <- loadPtr obj 1
          nextTail <- forceObj tailObj
          r <- emitV
            (ICall TailNone CCFast sig (ValGlobal name) [nextTail, nl] [])
          pure (r, TyStruct False [TyPtr]))
    _ <- emit (IRet (Just (TyStruct False [TyPtr], out)))
    pure ()
  checkBlocks blocks
  addFunc
    (mkFunc name LInternal CCFast (TyStruct False [TyPtr])
      [(TyPtr, []), (TyInt 1, [])] [] [] blocks)
  where
    writeTy = TyFun i64 [i32, TyPtr, i64] False
    putByte ch = do
      slot <- emitV (IAlloca (TyInt 8) (intConst i64 1) Nothing)
      byte <- emitV (ICast CTrunc ch (TyInt 8))
      _ <- emit (IStore byte slot Nothing False)
      written <- emitV
        (ICall TailNone CCC writeTy (ValGlobal "write")
          [intConst i32 2, slot, intConst i64 1] [])
      ok <- emitV (ICmp ICmpEq i64 written (intConst i64 1))
      tOk <- fresh "puterr.wok"
      tShort <- fresh "puterr.wshort"
      _ <- emit (ICondBr ok tOk tShort)
      beginBlock tShort
      trapHere
      beginBlock tOk
      pure ()

-- | @mstg.revAppend(xs, acc)@: spine-strict list reversal onto an
-- accumulator. Element words are copied verbatim (never forced, so
-- element thunks stay lazy exactly like base 'reverse').
emitRevAppendHelp :: RtTags -> M ()
emitRevAppendHelp tags = do
  let name = "mstg.revAppend"
      consTag = rtCons tags
      sig = TyFun TyPtr [TyPtr, TyPtr] False
  ((), blocks, _) <- withFuncBody (name ++ ".entry") [] $ do
    let cur = ValArg 0
        acc = ValArg 1
    obj <- forceObj cur
    tag <- loadTag obj
    isNil <- emitV (ICmp ICmpEq i64 tag (intConst i64 (rtNil tags)))
    out <- branchVal TyPtr isNil
      (pure (acc, TyPtr))
      (do isCons <- emitV (ICmp ICmpEq i64 tag (intConst i64 consTag))
          tBad <- fresh "rev.bad"
          tCons <- fresh "rev.cons"
          _ <- emit (ICondBr isCons tCons tBad)
          beginBlock tBad
          trapHere
          beginBlock tCons
          headW <- loadWord obj 0
          headP <- loadPtr obj 0
          tailObj <- loadPtr obj 1
          nextTail <- forceObj tailObj
          (cell, _) <-
            allocLanes (intConst i64 consTag) [(headW, headP), (intConst i64 0, acc)]
          v <- emitV
            (ICall TailNone CCFast sig (ValGlobal name) [nextTail, cell] [])
          pure (v, TyPtr))
    _ <- emit (IRet (Just (TyPtr, out)))
    pure ()
  checkBlocks blocks
  addFunc (mkFunc name LInternal CCFast TyPtr [(TyPtr, []), (TyPtr, [])] [] [] blocks)

-- | Emit a per-module helper once, keyed by its global name. Body
-- lowering runs inside the caller's 'withFuncBody', whose local
-- 'stFuncs' accumulator is kept on return, so lazily emitted
-- helpers join the finished module exactly like eagerly emitted
-- ones (and flow through slab coalescing, cast elimination,
-- canonicalization, and the quality gate the same way). Helpers
-- whose constructor tags come from the document table (rather than
-- unconditional fallbacks) are emitted lazily so tag-less modules
-- keep compiling.
ensureHelper :: String -> M () -> M ()
ensureHelper name emitHelp = do
  funcs <- M $ \st -> Right (stFuncs st, st)
  case any ((== name) . funName) funcs of
    True -> pure ()
    False -> emitHelp

-- | @mstg.eqString(s1, s2) -> i1@: exact @[Char]@ spine equality
-- (See Note [Strict Higher-Order List Combinators]). Iterative phi
-- loop: O(1) native stack at any spine length; length mismatch or
-- any codepoint mismatch yields @0@, two exhausted spines yield
-- @1@. Malformed spines trap loudly.
emitEqStringHelp :: RtTags -> M ()
emitEqStringHelp tags = do
  let name = "mstg.eqString"
      sig = TyFun (TyInt 1) [TyPtr, TyPtr] False
  ((), blocks, _) <- withFuncBody (name ++ ".entry") [] $ do
    let s1 = ValArg 0
        s2 = ValArg 1
    oa <- forceObj s1
    ta <- loadTag oa
    ob <- forceObj s2
    tb <- loadTag ob
    na <- emitV (ICmp ICmpEq i64 ta (intConst i64 (rtNil tags)))
    nb <- emitV (ICmp ICmpEq i64 tb (intConst i64 (rtNil tags)))
    out <- branchVal (TyInt 1) na
      (pure (nb, TyInt 1))
      (do
        outB <- branchVal (TyInt 1) nb
          (pure (ValConst (ConstInt (TyInt 1) 0), TyInt 1))
          (do
            isConsA <- emitV (ICmp ICmpEq i64 ta (intConst i64 (rtCons tags)))
            isConsB <- emitV (ICmp ICmpEq i64 tb (intConst i64 (rtCons tags)))
            bothCons <- emitV (IBinop BAnd [] (TyInt 1) isConsA isConsB)
            tBad <- fresh "eq.bad"
            tCons <- fresh "eq.cons"
            _ <- emit (ICondBr bothCons tCons tBad)
            beginBlock tBad
            trapHere
            beginBlock tCons
            ha <- forceObj =<< loadPtr oa 0
            taH <- loadTag ha
            hb <- forceObj =<< loadPtr ob 0
            tbH <- loadTag hb
            isCharA <- emitV (ICmp ICmpEq i64 taH (intConst i64 (rtChar tags)))
            isCharB <- emitV (ICmp ICmpEq i64 tbH (intConst i64 (rtChar tags)))
            isChar <- emitV (IBinop BAnd [] (TyInt 1) isCharA isCharB)
            tCharBad <- fresh "eq.charbad"
            tCharOk <- fresh "eq.charok"
            _ <- emit (ICondBr isChar tCharOk tCharBad)
            beginBlock tCharBad
            trapHere
            beginBlock tCharOk
            wa <- loadWord ha 0
            wb <- loadWord hb 0
            same <- emitV (ICmp ICmpEq i64 wa wb)
            tDiff <- fresh "eq.diff"
            tSame <- fresh "eq.same"
            tTail <- fresh "eq.tail"
            _ <- emit (ICondBr same tSame tDiff)
            beginBlock tDiff
            _ <- emit (IBr tTail)
            beginBlock tSame
            tla <- forceObj =<< loadPtr oa 1
            tlb <- forceObj =<< loadPtr ob 1
            vTail <- emitV
              (ICall TailNone CCFast sig (ValGlobal name) [tla, tlb] [])
            _ <- emit (IBr tTail)
            beginBlock tTail
            vPhi <- emitV (IPhi (TyInt 1)
              [ (ValConst (ConstInt (TyInt 1) 0), tDiff)
              , (vTail, tSame)
              ])
            pure (vPhi, TyInt 1))
        pure (outB, TyInt 1))
    _ <- emit (IRet (Just (TyInt 1, out)))
    pure ()
  checkBlocks blocks
  addFunc
    (mkFunc name LInternal CCFast (TyInt 1) [(TyPtr, []), (TyPtr, [])] [] [] blocks)

-- | @mstg.zip(xs, ys) -> ptr@: strict pairing over lifted spines
-- with the document's @(,)@ constructor (see Note [Strict
-- Higher-Order List Combinators]). The shorter spine wins; direct
-- self-recursion; malformed spines trap loudly.
emitZipHelp :: Ctx -> Integer -> RtTags -> M ()
emitZipHelp ctx pairTag tags = do
  let name = "mstg.zip"
      sig = TyFun TyPtr [TyPtr, TyPtr] False
  ((), blocks, _) <- withFuncBody (name ++ ".entry") [] $ do
    let xs = ValArg 0
        ys = ValArg 1
    ox <- forceObj xs
    taux <- loadTag ox
    oy <- forceObj ys
    tauy <- loadTag oy
    nx <- emitV (ICmp ICmpEq i64 taux (intConst i64 (rtNil tags)))
    ny <- emitV (ICmp ICmpEq i64 tauy (intConst i64 (rtNil tags)))
    eitherNil <- emitV (IBinop BOr [] (TyInt 1) nx ny)
    out <- branchVal TyPtr eitherNil
      (do nil <- nilGlobal ctx
          pure (nil, TyPtr))
      (do
        isConsX <- emitV (ICmp ICmpEq i64 taux (intConst i64 (rtCons tags)))
        isConsY <- emitV (ICmp ICmpEq i64 tauy (intConst i64 (rtCons tags)))
        bothCons <- emitV (IBinop BAnd [] (TyInt 1) isConsX isConsY)
        tBad <- fresh "zip.bad"
        tCons <- fresh "zip.cons"
        _ <- emit (ICondBr bothCons tCons tBad)
        beginBlock tBad
        trapHere
        beginBlock tCons
        hx <- loadPtr ox 0
        hy <- loadPtr oy 0
        tx <- forceObj =<< loadPtr ox 1
        ty <- forceObj =<< loadPtr oy 1
        rest <- emitV (ICall TailNone CCFast sig (ValGlobal name) [tx, ty] [])
        (pair, _) <- allocObject (intConst i64 pairTag) [(hx, TyPtr), (hy, TyPtr)]
        cell <- consCell (rtCons tags) (pair, TyPtr) (rest, TyPtr)
        pure (cell, TyPtr))
    _ <- emit (IRet (Just (TyPtr, out)))
    pure ()
  checkBlocks blocks
  addFunc (mkFunc name LInternal CCFast TyPtr [(TyPtr, []), (TyPtr, [])] [] [] blocks)

-- | @mstg.fst(p) -> ptr@: project the first component of a lifted
-- pair (See Note [Strict Higher-Order List Combinators]). The tag
-- must be the document's @(,)@ tag; anything else traps loudly
-- instead of misprojecting.
emitFstHelp :: Integer -> M ()
emitFstHelp pairTag = do
  let name = "mstg.fst"
  ((), blocks, _) <- withFuncBody (name ++ ".entry") [] $ do
    let p = ValArg 0
    o <- forceObj p
    tag <- loadTag o
    isPair <- emitV (ICmp ICmpEq i64 tag (intConst i64 pairTag))
    tBad <- fresh "fst.bad"
    tPair <- fresh "fst.pair"
    _ <- emit (ICondBr isPair tPair tBad)
    beginBlock tBad
    trapHere
    beginBlock tPair
    out <- loadPtr o 0
    _ <- emit (IRet (Just (TyPtr, out)))
    pure ()
  checkBlocks blocks
  addFunc (mkFunc name LInternal CCFast TyPtr [(TyPtr, [])] [] [] blocks)

-- | @mstg.getArgs() -> ptr@: materialize the program argument
-- vector as a @[String]@ spine, skipping @argv[0]@ (see Note
-- [Program Arguments]). Direct self-recursion over the index; each
-- entry is unpacked Latin-1 exactly like a string literal.
emitGetArgsHelp :: Ctx -> RtTags -> M ()
emitGetArgsHelp ctx tags = do
  let goName = "mstg.getArgsGo"
      goSig = TyFun TyPtr [i64] False
  ((), goBlocks, _) <- withFuncBody (goName ++ ".entry") [] $ do
    let i = ValArg 0
    argc <- emitV (ILoad i64 (ValGlobal "mstg.argc") Nothing False)
    argv <- emitV (ILoad TyPtr (ValGlobal "mstg.argv") Nothing False)
    done <- emitV (ICmp ICmpSge i64 i argc)
    out <- branchVal TyPtr done
      (do nil <- nilGlobal ctx
          pure (nil, TyPtr))
      (do
        slot <- emitV (IGetElementPtr True TyPtr argv [i])
        argPtr <- emitV (ILoad TyPtr slot Nothing False)
        nil <- nilGlobal ctx
        s <- emitV
          (ICall TailNone CCFast (TyFun TyPtr [TyPtr, TyPtr] False)
            (ValGlobal "mstg.unpackAppendCString") [argPtr, nil] [])
        next <- emitV (IBinop BAdd [] i64 i (intConst i64 1))
        rest <- emitV (ICall TailNone CCFast goSig (ValGlobal goName) [next] [])
        cell <- consCell (rtCons tags) (s, TyPtr) (rest, TyPtr)
        pure (cell, TyPtr))
    _ <- emit (IRet (Just (TyPtr, out)))
    pure ()
  checkBlocks goBlocks
  addFunc (mkFunc goName LInternal CCFast TyPtr [(i64, [])] [] [] goBlocks)
  let name = "mstg.getArgs"
  ((), blocks, _) <- withFuncBody (name ++ ".entry") [] $ do
    first <- emitV
      (ICall TailNone CCFast goSig (ValGlobal goName) [intConst i64 1] [])
    _ <- emit (IRet (Just (TyPtr, first)))
    pure ()
  checkBlocks blocks
  addFunc (mkFunc name LInternal CCFast TyPtr [] [] [] blocks)

-- | @mstg.packCString(spine) -> ptr@: pack a @[Char]@ spine into a
-- NUL-terminated @malloc@'d buffer (See Note [Harness File Writes]).
-- Latin-1 encoding matching 'unpackCString#'; any codepoint above
-- @0xFF@ traps loudly instead of truncating. Two traversals, no
-- libc string calls: 'mstg.packLen' counts the spine, then
-- 'mstg.packFill' stores each byte at its index and the NUL
-- terminator past the end.
emitPackCStringHelp :: RtTags -> M ()
emitPackCStringHelp tags = do
  ensureHelper "mstg.packLen" (emitPackLenHelp tags)
  ensureHelper "mstg.packFill" (emitPackFillHelp tags)
  let name = "mstg.packCString"
  ((), blocks, _) <- withFuncBody (name ++ ".entry") [] $ do
    let s = ValArg 0
    n <- emitV
      (ICall TailNone CCFast (TyFun i64 [TyPtr] False)
        (ValGlobal "mstg.packLen") [s] [])
    size <- emitV (IBinop BAdd [] i64 n (intConst i64 1))
    buf <- emitV
      (ICall TailNone CCC (TyFun TyPtr [i64] False)
        (ValGlobal "malloc") [size] [])
    out <- emitV
      (ICall TailNone CCFast (TyFun TyPtr [TyPtr, TyPtr, i64] False)
        (ValGlobal "mstg.packFill") [s, buf, intConst i64 0] [])
    _ <- emit (IRet (Just (TyPtr, out)))
    pure ()
  checkBlocks blocks
  addFunc
    (mkFunc name LInternal CCFast TyPtr [(TyPtr, [])] [] [] blocks)

-- | @mstg.packCStringUtf8(spine) -> ptr@: pack a @[Char]@ spine
-- into a NUL-terminated @malloc@'d buffer (See Note [Foreign Text
-- Encoding]): standard UTF-8 encoding of each codepoint, matching
-- the foreign encoding on the pinned darwin profile. Codepoints
-- past @0x10FFFF@ trap loudly in the fill helper.
emitPackCStringUtf8Help :: RtTags -> M ()
emitPackCStringUtf8Help tags = do
  ensureHelper "mstg.packUtf8Len" (emitPackUtf8LenHelp tags)
  ensureHelper "mstg.packUtf8Fill" (emitPackUtf8FillHelp tags)
  let name = "mstg.packCStringUtf8"
  ((), blocks, _) <- withFuncBody (name ++ ".entry") [] $ do
    let s = ValArg 0
    n <- emitV
      (ICall TailNone CCFast (TyFun i64 [TyPtr] False)
        (ValGlobal "mstg.packUtf8Len") [s] [])
    size <- emitV (IBinop BAdd [] i64 n (intConst i64 1))
    buf <- emitV
      (ICall TailNone CCC (TyFun TyPtr [i64] False)
        (ValGlobal "malloc") [size] [])
    out <- emitV
      (ICall TailNone CCFast (TyFun TyPtr [TyPtr, TyPtr, i64] False)
        (ValGlobal "mstg.packUtf8Fill") [s, buf, intConst i64 0] [])
    _ <- emit (IRet (Just (TyPtr, out)))
    pure ()
  checkBlocks blocks
  addFunc
    (mkFunc name LInternal CCFast TyPtr [(TyPtr, [])] [] [] blocks)

-- | @mstg.packUtf8Len(spine) -> i64@: UTF-8 byte count.
emitPackUtf8LenHelp :: RtTags -> M ()
emitPackUtf8LenHelp tags = do
  let name = "mstg.packUtf8Len"
      sig = TyFun i64 [TyPtr] False
  ((), blocks, _) <- withFuncBody (name ++ ".entry") [] $ do
    let s = ValArg 0
    obj <- forceObj s
    tag <- loadTag obj
    isNil <- emitV (ICmp ICmpEq i64 tag (intConst i64 (rtNil tags)))
    out <- branchVal i64 isNil
      (pure (intConst i64 0, i64))
      (do
        isCons <- emitV (ICmp ICmpEq i64 tag (intConst i64 (rtCons tags)))
        tBad <- fresh "packulen.bad"
        tCons <- fresh "packulen.cons"
        _ <- emit (ICondBr isCons tCons tBad)
        beginBlock tBad
        trapHere
        beginBlock tCons
        headBox <- forceObj =<< loadPtr obj 0
        w <- loadWord headBox 0
        c1 <- emitV (ICmp ICmpUlt i64 w (intConst i64 0x80))
        c2 <- emitV (ICmp ICmpUlt i64 w (intConst i64 0x800))
        c3 <- emitV (ICmp ICmpUlt i64 w (intConst i64 0x10000))
        blen <- branchVal i64 c1
          (pure (intConst i64 1, i64))
          (do x2 <- branchVal i64 c2
                (pure (intConst i64 2, i64))
                (do x3 <- branchVal i64 c3
                      (pure (intConst i64 3, i64))
                      (pure (intConst i64 4, i64))
                    pure (x3, i64))
              pure (x2, i64))
        tailObj <- forceObj =<< loadPtr obj 1
        n <- emitV (ICall TailNone CCFast sig (ValGlobal name) [tailObj] [])
        v <- emitV (IBinop BAdd [] i64 blen n)
        pure (v, i64))
    _ <- emit (IRet (Just (i64, out)))
    pure ()
  checkBlocks blocks
  addFunc (mkFunc name LInternal CCFast i64 [(TyPtr, [])] [] [] blocks)

-- | @mstg.packUtf8Fill(spine, buf, idx) -> ptr@: store the UTF-8
-- encoding of each codepoint at successive bytes from @idx@, then
-- the NUL terminator; return @buf@.
emitPackUtf8FillHelp :: RtTags -> M ()
emitPackUtf8FillHelp tags = do
  let name = "mstg.packUtf8Fill"
      sig = TyFun TyPtr [TyPtr, TyPtr, i64] False
  ((), blocks, _) <- withFuncBody (name ++ ".entry") [] $ do
    let s = ValArg 0
        buf = ValArg 1
        idx = ValArg 2
        storeAt off byteVal = do
          dst <- emitV (IGetElementPtr True (TyInt 8) buf [off])
          b0 <- emitV (ICast CTrunc byteVal (TyInt 8))
          _ <- emit (IStore b0 dst Nothing False)
          pure ()
    obj <- forceObj s
    tag <- loadTag obj
    isNil <- emitV (ICmp ICmpEq i64 tag (intConst i64 (rtNil tags)))
    out <- branchVal TyPtr isNil
      (do
        z <- emitV (IGetElementPtr True (TyInt 8) buf [idx])
        _ <- emit (IStore (ValConst (ConstInt (TyInt 8) 0)) z Nothing False)
        pure (buf, TyPtr))
      (do
        isCons <- emitV (ICmp ICmpEq i64 tag (intConst i64 (rtCons tags)))
        tBad <- fresh "packufill.bad"
        tCons <- fresh "packufill.cons"
        _ <- emit (ICondBr isCons tCons tBad)
        beginBlock tBad
        trapHere
        beginBlock tCons
        headBox <- forceObj =<< loadPtr obj 0
        w <- loadWord headBox 0
        tooBig <- emitV (ICmp ICmpUgt i64 w (intConst i64 0x10FFFF))
        tBigBad <- fresh "packufill.bigbad"
        tBigOk <- fresh "packufill.bigok"
        _ <- emit (ICondBr tooBig tBigBad tBigOk)
        beginBlock tBigBad
        trapHere
        beginBlock tBigOk
        let at off = do
              o <- emitV (IBinop BAdd [] i64 idx (intConst i64 off))
              pure o
            shl k = emitV (IBinop BLShr [] i64 w (intConst i64 k))
            cont (_k :: Int) = do
              v <- emitV (IBinop BAnd [] i64 w (intConst i64 0x3F))
              emitV (IBinop BOr [] i64 v (intConst i64 0x80))
            lead atShift bits = do
              v <- shl atShift
              emitV (IBinop BOr [] i64 v (intConst i64 bits))
        c1 <- emitV (ICmp ICmpUlt i64 w (intConst i64 0x80))
        c2 <- emitV (ICmp ICmpUlt i64 w (intConst i64 0x800))
        c3 <- emitV (ICmp ICmpUlt i64 w (intConst i64 0x10000))
        nextIdx <- branchVal i64 c1
          (do storeAt idx w
              o1 <- at 1
              pure (o1, i64))
          (do x2 <- branchVal i64 c2
                (do b1 <- lead 6 0xC0
                    storeAt idx b1
                    b2 <- cont 6
                    o2 <- at 1
                    storeAt o2 b2
                    o3 <- at 2
                    pure (o3, i64))
                (do x3 <- branchVal i64 c3
                      (do b1 <- lead 12 0xE0
                          storeAt idx b1
                          v2 <- shl 6
                          m2 <- emitV (IBinop BAnd [] i64 v2 (intConst i64 0x3F))
                          b2 <- emitV (IBinop BOr [] i64 m2 (intConst i64 0x80))
                          o2 <- at 1
                          storeAt o2 b2
                          b3 <- cont 6
                          o3 <- at 2
                          storeAt o3 b3
                          o4 <- at 3
                          pure (o4, i64))
                      (do b1 <- lead 18 0xF0
                          storeAt idx b1
                          v2 <- shl 12
                          m2 <- emitV (IBinop BAnd [] i64 v2 (intConst i64 0x3F))
                          b2 <- emitV (IBinop BOr [] i64 m2 (intConst i64 0x80))
                          o2 <- at 1
                          storeAt o2 b2
                          v3 <- shl 6
                          m3 <- emitV (IBinop BAnd [] i64 v3 (intConst i64 0x3F))
                          b3 <- emitV (IBinop BOr [] i64 m3 (intConst i64 0x80))
                          o3 <- at 2
                          storeAt o3 b3
                          b4 <- cont 6
                          o4 <- at 3
                          storeAt o4 b4
                          o5 <- at 4
                          pure (o5, i64))
                    pure (x3, i64))
              pure (x2, i64))
        tailObj <- forceObj =<< loadPtr obj 1
        v <- emitV (ICall TailNone CCFast sig (ValGlobal name) [tailObj, buf, nextIdx] [])
        pure (v, TyPtr))
    _ <- emit (IRet (Just (TyPtr, out)))
    pure ()
  checkBlocks blocks
  addFunc
    (mkFunc name LInternal CCFast TyPtr
      [(TyPtr, []), (TyPtr, []), (i64, [])] [] [] blocks)

-- | @mstg.packLen(spine) -> i64@: count @[Char]@ cons cells
-- (See Note [Harness File Writes]). Malformed spines trap loudly.
emitPackLenHelp :: RtTags -> M ()
emitPackLenHelp tags = do
  let name = "mstg.packLen"
      sig = TyFun i64 [TyPtr] False
  ((), blocks, _) <- withFuncBody (name ++ ".entry") [] $ do
    let s = ValArg 0
    obj <- forceObj s
    tag <- loadTag obj
    isNil <- emitV (ICmp ICmpEq i64 tag (intConst i64 (rtNil tags)))
    out <- branchVal i64 isNil
      (pure (intConst i64 0, i64))
      (do
        isCons <- emitV (ICmp ICmpEq i64 tag (intConst i64 (rtCons tags)))
        tBad <- fresh "packlen.bad"
        tCons <- fresh "packlen.cons"
        _ <- emit (ICondBr isCons tCons tBad)
        beginBlock tBad
        trapHere
        beginBlock tCons
        tailObj <- forceObj =<< loadPtr obj 1
        n <- emitV (ICall TailNone CCFast sig (ValGlobal name) [tailObj] [])
        v <- emitV (IBinop BAdd [] i64 n (intConst i64 1))
        pure (v, i64))
    _ <- emit (IRet (Just (i64, out)))
    pure ()
  checkBlocks blocks
  addFunc (mkFunc name LInternal CCFast i64 [(TyPtr, [])] [] [] blocks)

-- | @mstg.packFill(spine, buf, idx) -> ptr@: store each @[Char]@
-- codepoint at @buf[idx]@ (Latin-1, refusing above @0xFF@), the NUL
-- terminator past the end, and return @buf@ (see Note [Harness File
-- Writes]). Malformed spines and non-'C#' heads trap loudly.
emitPackFillHelp :: RtTags -> M ()
emitPackFillHelp tags = do
  let name = "mstg.packFill"
      sig = TyFun TyPtr [TyPtr, TyPtr, i64] False
  ((), blocks, _) <- withFuncBody (name ++ ".entry") [] $ do
    let s = ValArg 0
        buf = ValArg 1
        idx = ValArg 2
    obj <- forceObj s
    tag <- loadTag obj
    isNil <- emitV (ICmp ICmpEq i64 tag (intConst i64 (rtNil tags)))
    out <- branchVal TyPtr isNil
      (do
        z <- emitV (IGetElementPtr True (TyInt 8) buf [idx])
        _ <- emit (IStore (ValConst (ConstInt (TyInt 8) 0)) z Nothing False)
        pure (buf, TyPtr))
      (do
        isCons <- emitV (ICmp ICmpEq i64 tag (intConst i64 (rtCons tags)))
        tBad <- fresh "packfill.bad"
        tCons <- fresh "packfill.cons"
        _ <- emit (ICondBr isCons tCons tBad)
        beginBlock tBad
        trapHere
        beginBlock tCons
        headBox <- forceObj =<< loadPtr obj 0
        headTag <- loadTag headBox
        isChar <- emitV (ICmp ICmpEq i64 headTag (intConst i64 (rtChar tags)))
        tCharBad <- fresh "packfill.charbad"
        tCharOk <- fresh "packfill.charok"
        _ <- emit (ICondBr isChar tCharOk tCharBad)
        beginBlock tCharBad
        trapHere
        beginBlock tCharOk
        w <- loadWord headBox 0
        tooBig <- emitV (ICmp ICmpUgt i64 w (intConst i64 0xFF))
        tBigBad <- fresh "packfill.bigbad"
        tBigOk <- fresh "packfill.bigok"
        _ <- emit (ICondBr tooBig tBigBad tBigOk)
        beginBlock tBigBad
        trapHere
        beginBlock tBigOk
        b0 <- emitV (ICast CTrunc w (TyInt 8))
        dst <- emitV (IGetElementPtr True (TyInt 8) buf [idx])
        _ <- emit (IStore b0 dst Nothing False)
        next <- emitV (IBinop BAdd [] i64 idx (intConst i64 1))
        tailObj <- forceObj =<< loadPtr obj 1
        v <- emitV (ICall TailNone CCFast sig (ValGlobal name) [tailObj, buf, next] [])
        pure (v, TyPtr))
    _ <- emit (IRet (Just (TyPtr, out)))
    pure ()
  checkBlocks blocks
  addFunc
    (mkFunc name LInternal CCFast TyPtr
      [(TyPtr, []), (TyPtr, []), (i64, [])] [] [] blocks)

-- | End of the file-write helpers.

-- | @mstg.putFile(file, spine, nl)@: write a @[Char]@ spine to a
-- @FILE*@ with 'fwrite', appending @'\\n'@ via 'fputc' when @nl@ is
-- set (See Note [Harness File Writes]; UTF-8 via 'utf8Bytes').
-- Returns the state as a one-field struct for the awaiting 'Solo#'
-- case, exactly like 'mstg.putStr'. A short write traps loudly.
emitPutFileHelp :: RtTags -> M ()
emitPutFileHelp tags = do
  let name = "mstg.putFile"
      sig = TyFun (TyStruct False [TyPtr]) [TyPtr, TyPtr, (TyInt 1)] False
  ((), blocks, _) <- withFuncBody (name ++ ".entry") [] $ do
    let file = ValArg 0
        s = ValArg 1
        nl = ValArg 2
    obj <- forceObj s
    tag <- loadTag obj
    isNil <- emitV (ICmp ICmpEq i64 tag (intConst i64 (rtNil tags)))
    out <- branchVal (TyStruct False [TyPtr]) isNil
      (do vNl <- branchVal (TyStruct False [TyPtr]) nl
            (do _ <- emitV
                  (ICall TailNone CCC (TyFun i32 [i32, TyPtr] False)
                    (ValGlobal "fputc") [ValConst (ConstInt i32 10), file] [])
                buildStruct [TyPtr] [(s, TyPtr)])
            (buildStruct [TyPtr] [(s, TyPtr)])
          pure (vNl, TyStruct False [TyPtr]))
      (do isCons <- emitV (ICmp ICmpEq i64 tag (intConst i64 (rtCons tags)))
          tBad <- fresh "putfile.bad"
          tCons <- fresh "putfile.cons"
          _ <- emit (ICondBr isCons tCons tBad)
          beginBlock tBad
          trapHere
          beginBlock tCons
          headBox <- forceObj =<< loadPtr obj 0
          headTag <- loadTag headBox
          isChar <- emitV (ICmp ICmpEq i64 headTag (intConst i64 (rtChar tags)))
          tCharBad <- fresh "putfile.charbad"
          tCharOk <- fresh "putfile.charok"
          _ <- emit (ICondBr isChar tCharOk tCharBad)
          beginBlock tCharBad
          trapHere
          beginBlock tCharOk
          w <- loadWord headBox 0
          _ <- utf8Bytes w $ \b -> do
            b0 <- emitV (ICast CTrunc b (TyInt 8))
            slot <- emitV (IAlloca (TyInt 8) (intConst i64 1) Nothing)
            _ <- emit (IStore b0 slot Nothing False)
            written <- emitV
              (ICall TailNone CCC (TyFun i64 [TyPtr, i64, i64, TyPtr] False)
                (ValGlobal "fwrite") [slot, intConst i64 1, intConst i64 1, file] [])
            ok <- emitV (ICmp ICmpEq i64 written (intConst i64 1))
            tWok <- fresh "putfile.wok"
            tWshort <- fresh "putfile.wshort"
            _ <- emit (ICondBr ok tWok tWshort)
            beginBlock tWshort
            trapHere
            beginBlock tWok
            pure ()
          tailObj <- forceObj =<< loadPtr obj 1
          r <- emitV
            (ICall TailNone CCFast sig (ValGlobal name) [file, tailObj, nl] [])
          pure (r, TyStruct False [TyPtr]))
    _ <- emit (IRet (Just (TyStruct False [TyPtr], out)))
    pure ()
  checkBlocks blocks
  addFunc
    (mkFunc name LInternal CCFast (TyStruct False [TyPtr])
      [(TyPtr, []), (TyPtr, []), ((TyInt 1), [])] [] [] blocks)
emitUnpackAppendCStringHelp :: Integer -> Integer -> M ()
emitUnpackAppendCStringHelp consTag charTag = do
  let name = "mstg.unpackAppendCString"
      sig = TyFun TyPtr [TyPtr, TyPtr] False
  ((), blocks, _) <- withFuncBody (name ++ ".entry") [] $ do
    let addr = ValArg 0
        rest = ValArg 1
        call a r =
          emitV
            (ICall TailNone CCFast sig (ValGlobal name) [a, r] [])
    b0 <- emitV (ILoad (TyInt 8) addr Nothing False)
    isNul <- emitV
      (ICmp ICmpEq (TyInt 8) b0 (ValConst (ConstInt (TyInt 8) 0)))
    out <- branchVal TyPtr isNul
      (pure (rest, TyPtr))
      (do ch <- emitV (ICast CZExt b0 i64)
          next <- emitV
            (IGetElementPtr True (TyInt 8) addr [intConst i64 1])
          r <- call next rest
          (box, _) <- allocObject (intConst i64 charTag) [(ch, i64)]
          cell <- consCell consTag (box, TyPtr) (r, TyPtr)
          pure (cell, TyPtr))
    _ <- emit (IRet (Just (TyPtr, out)))
    pure ()
  checkBlocks blocks
  addFunc
    (mkFunc name LInternal CCFast TyPtr
      [(TyPtr, []), (TyPtr, [])] [] [] blocks)

-- | @mstg.unpackAppendCStringUtf8(addr, rest)@: UTF-8 loop over a
-- NUL-terminated C string (See Note [CString Unpacking]): ASCII bytes
-- decode to one @C#@ box each; multi-byte sequences decode
-- arithmetically after validating every continuation byte; any
-- structurally invalid byte traps loudly instead of decoding.
emitUnpackAppendCStringUtf8Help :: Integer -> Integer -> M ()
emitUnpackAppendCStringUtf8Help consTag charTag = do
  let name = "mstg.unpackAppendCStringUtf8"
      sig = TyFun TyPtr [TyPtr, TyPtr] False
  ((), blocks, _) <- withFuncBody (name ++ ".entry") [] $ do
    let addr = ValArg 0
        rest = ValArg 1
        call a r =
          emitV
            (ICall TailNone CCFast sig (ValGlobal name) [a, r] [])
        c8 n = ValConst (ConstInt (TyInt 8) n)
        step a =
          emitV (IGetElementPtr True (TyInt 8) a [intConst i64 1])
        loadByte a = emitV (ILoad (TyInt 8) a Nothing False)
        -- Refuse a malformed continuation byte loudly (never decode it).
        checkCont w = do
          masked <- emitV (IBinop BAnd [] i64 w (intConst i64 0xC0))
          ok <- emitV (ICmp ICmpEq i64 masked (intConst i64 0x80))
          tBad <- fresh "unpack.badcont"
          tOk <- fresh "unpack.contok"
          _ <- emit (ICondBr ok tOk tBad)
          beginBlock tBad
          trapHere
          beginBlock tOk
        -- Allocate one @C#@ box for a decoded codepoint ahead of @r@.
        emitChar ch r = do
          (box, _) <- allocObject (intConst i64 charTag) [(ch, i64)]
          consCell consTag (box, TyPtr) (r, TyPtr)
        -- Two-byte sequence: @110xxxxx 10xxxxxx@.
        decodeLead2 b0 = do
          a1 <- step addr
          raw1 <- loadByte a1
          w0 <- emitV (ICast CZExt b0 i64)
          w1 <- emitV (ICast CZExt raw1 i64)
          checkCont w1
          p0 <- emitV (IBinop BAnd [] i64 w0 (intConst i64 0x1F))
          q0 <- emitV (IBinop BShl [] i64 p0 (intConst i64 6))
          p1 <- emitV (IBinop BAnd [] i64 w1 (intConst i64 0x3F))
          ch <- emitV (IBinop BOr [] i64 q0 p1)
          next <- step a1
          r <- call next rest
          cell <- emitChar ch r
          pure (cell, TyPtr)
        -- Three-byte sequence: @1110xxxx 10xxxxxx 10xxxxxx@.
        decodeLead3 b0 = do
          a1 <- step addr
          raw1 <- loadByte a1
          a2 <- step a1
          raw2 <- loadByte a2
          w0 <- emitV (ICast CZExt b0 i64)
          w1 <- emitV (ICast CZExt raw1 i64)
          w2 <- emitV (ICast CZExt raw2 i64)
          checkCont w1
          checkCont w2
          p0 <- emitV (IBinop BAnd [] i64 w0 (intConst i64 0x0F))
          q0 <- emitV (IBinop BShl [] i64 p0 (intConst i64 12))
          p1 <- emitV (IBinop BAnd [] i64 w1 (intConst i64 0x3F))
          q1 <- emitV (IBinop BShl [] i64 p1 (intConst i64 6))
          p2 <- emitV (IBinop BAnd [] i64 w2 (intConst i64 0x3F))
          ch0 <- emitV (IBinop BOr [] i64 q0 q1)
          ch <- emitV (IBinop BOr [] i64 ch0 p2)
          next <- step a2
          r <- call next rest
          cell <- emitChar ch r
          pure (cell, TyPtr)
        -- Four-byte sequence: @11110xxx 10xxxxxx 10xxxxxx 10xxxxxx@.
        decodeLead4 b0 = do
          a1 <- step addr
          raw1 <- loadByte a1
          a2 <- step a1
          raw2 <- loadByte a2
          a3 <- step a2
          raw3 <- loadByte a3
          w0 <- emitV (ICast CZExt b0 i64)
          w1 <- emitV (ICast CZExt raw1 i64)
          w2 <- emitV (ICast CZExt raw2 i64)
          w3 <- emitV (ICast CZExt raw3 i64)
          checkCont w1
          checkCont w2
          checkCont w3
          p0 <- emitV (IBinop BAnd [] i64 w0 (intConst i64 0x07))
          q0 <- emitV (IBinop BShl [] i64 p0 (intConst i64 18))
          p1 <- emitV (IBinop BAnd [] i64 w1 (intConst i64 0x3F))
          q1 <- emitV (IBinop BShl [] i64 p1 (intConst i64 12))
          p2 <- emitV (IBinop BAnd [] i64 w2 (intConst i64 0x3F))
          q2 <- emitV (IBinop BShl [] i64 p2 (intConst i64 6))
          p3 <- emitV (IBinop BAnd [] i64 w3 (intConst i64 0x3F))
          ch0 <- emitV (IBinop BOr [] i64 q0 q1)
          ch1 <- emitV (IBinop BOr [] i64 ch0 q2)
          ch <- emitV (IBinop BOr [] i64 ch1 p3)
          next <- step a3
          r <- call next rest
          cell <- emitChar ch r
          pure (cell, TyPtr)
        -- Leading-byte classification: ASCII, 2/3/4-byte, else invalid.
        leadRange lo hi b = do
          ge <- emitV (ICmp ICmpUge (TyInt 8) b (c8 lo))
          lt <- emitV (ICmp ICmpUlt (TyInt 8) b (c8 hi))
          emitV (IBinop BAnd [] (TyInt 1) ge lt)
    b0 <- loadByte addr
    isNul <- emitV (ICmp ICmpEq (TyInt 8) b0 (c8 0))
    out <- branchVal TyPtr isNul
      (pure (rest, TyPtr))
      (do isAscii <- emitV (ICmp ICmpUlt (TyInt 8) b0 (c8 0x80))
          vAscii <- branchVal TyPtr isAscii
            (do ch <- emitV (ICast CZExt b0 i64)
                next <- step addr
                r <- call next rest
                cell <- emitChar ch r
                pure (cell, TyPtr))
            (do isLead2 <- leadRange 0xC0 0xE0 b0
                v2 <- branchVal TyPtr isLead2
                  (decodeLead2 b0)
                  (do isLead3 <- leadRange 0xE0 0xF0 b0
                      v3 <- branchVal TyPtr isLead3
                        (decodeLead3 b0)
                        (do isLead4 <- leadRange 0xF0 0xF8 b0
                            v4 <- branchVal TyPtr isLead4
                              (decodeLead4 b0)
                              (do trapHere
                                  cont <- fresh "unpack.badlead"
                                  beginBlock cont
                                  pure (ValConstTy TyPtr ConstUndef, TyPtr))
                            pure (v4, TyPtr))
                      pure (v3, TyPtr))
                pure (v2, TyPtr))
          pure (vAscii, TyPtr))
    _ <- emit (IRet (Just (TyPtr, out)))
    pure ()
  checkBlocks blocks
  addFunc
    (mkFunc name LInternal CCFast TyPtr
      [(TyPtr, []), (TyPtr, [])] [] [] blocks)

-- Note [Address Escape Lowering]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'minusAddr#', 'addr2Int#' and 'int2Addr#' deliberately escape the
-- pointer lane into integers (an address difference and
-- address-sized integers), so unlike the other address primops they
-- cannot lower through 'ICmp' on 'TyPtr' or 'IGetElementPtr' the way
-- 'addrCmp' and 'addrPlus' do. Each primop lowers to a direct call
-- of a tiny outlined helper ('mstg.minusAddr', 'mstg.addr2Int',
-- 'mstg.int2Addr'); the @ptrtoint@/@inttoptr@ casts live ONLY in
-- those three helpers ('emitMinusAddrHelp', 'emitAddr2IntHelp',
-- 'emitInt2AddrHelp'), never inline at primop sites, and the
-- helpers are emitted lazily ('ensureHelper') so a document without
-- address escapes contains no cast at all. The whole-module gate
-- exempts exactly the three helper names (see the
-- 'auditModuleQualityWith' call in 'lowerDocWithLayoutTarget') and
-- every other function stays cast-free; 'eliminateCastSoup'
-- preserves the helpers (a lone @ptrtoint@/@inttoptr@ is not a
-- round-trip, and an @inttoptr@ of a plain argument is not an
-- @add@ tree, so neither folds nor trips the provenance rule), and
-- 'llvm-bcanalyzer' plus @opt -passes=verify@ accept them. Every
-- other address-cast spelling still refuses loudly at
-- 'lowerPrimop'.
--
-- An 'Addr#' also rides 'TyPtr', so the solo-case binder rule must
-- not mistake it for a heap object: 'bindSoloPayload' binds a lone
-- @addr@-rep binder to the scrutinee directly (no 'forceObj',
-- which would fault on the address itself), exactly like the
-- non-pointer lane. The pinned frontend spells unboxed 'Addr#'
-- binds as 'PrimAlt' case binders, which already bind directly.
-- See Note [Address Escape Lowering] at 'addrMinus', 'addr2Int',
-- 'int2Addr', 'emitMinusAddrHelp', 'emitAddr2IntHelp',
-- 'emitInt2AddrHelp' and 'bindSoloPayload'.
--
-- | @mstg.addr2Int(ptr) -> i64@: the 'addr2Int#' escape (See Note
-- [Address Escape Lowering]).
emitAddr2IntHelp :: M ()
emitAddr2IntHelp = do
  let name = "mstg.addr2Int"
  ((), blocks, _) <- withFuncBody (name ++ ".entry") [] $ do
    val <- emitV (ICast CPtrToInt (ValArg 0) i64)
    _ <- emit (IRet (Just (i64, val)))
    pure ()
  checkBlocks blocks
  addFunc (mkFunc name LInternal CCFast i64 [(TyPtr, [])] [] [] blocks)

-- | @mstg.int2Addr(i64) -> ptr@: the 'int2Addr#' escape (See Note
-- [Address Escape Lowering]).
emitInt2AddrHelp :: M ()
emitInt2AddrHelp = do
  let name = "mstg.int2Addr"
  ((), blocks, _) <- withFuncBody (name ++ ".entry") [] $ do
    val <- emitV (ICast CIntToPtr (ValArg 0) TyPtr)
    _ <- emit (IRet (Just (TyPtr, val)))
    pure ()
  checkBlocks blocks
  addFunc (mkFunc name LInternal CCFast TyPtr [(i64, [])] [] [] blocks)

-- | @mstg.minusAddr(ptr, ptr) -> i64@: the 'minusAddr#' escape (See
-- Note [Address Escape Lowering]).
emitMinusAddrHelp :: M ()
emitMinusAddrHelp = do
  let name = "mstg.minusAddr"
  ((), blocks, _) <- withFuncBody (name ++ ".entry") [] $ do
    bi <- emitV (ICast CPtrToInt (ValArg 0) i64)
    oi <- emitV (ICast CPtrToInt (ValArg 1) i64)
    val <- emitV (IBinop BSub [] i64 bi oi)
    _ <- emit (IRet (Just (i64, val)))
    pure ()
  checkBlocks blocks
  addFunc (mkFunc name LInternal CCFast i64 [(TyPtr, []), (TyPtr, [])] [] [] blocks)

-- | Emit every base-runtime helper once per document.
emitRtHelpers :: Ctx -> M ()
emitRtHelpers ctx = do
  tags <- resolveRtTags ctx
  emitItosHelp
  emitShowWordHelp
  emitConsCharsHelp
  emitIntPartPadHelp
  emitZerosFillHelp
  emitConsCharHelp (rtCons tags) (rtChar tags)
  emitUnpackAppendCStringHelp (rtCons tags) (rtChar tags)
  emitUnpackAppendCStringUtf8Help (rtCons tags) (rtChar tags)
  emitShowDoubleHelp ctx tags
  emitTupleGoHelp tags
  emitPutStrHelp tags
  emitPutErrHelp tags
  emitRevAppendHelp tags

-- Note [CString Unpacking]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~
-- GHC desugars every string literal @\"..\"@ to 'unpackCString#' (or
-- 'unpackCStringUtf8#') applied to the literal 'Addr#', and
-- 'unpackAppendCString#' (or the 'Utf8' variant) is the appending
-- counterpart (@addr -> [Char] -> [Char]@). Both arrive with the
-- address as a plain 'TyPtr' (an interned string global via 'useString'
-- or any other 'Addr#' value): the address is never inspected at the
-- call site.
--
-- The produced @[Char]@ spine uses genuine @C#@ boxes in the pointer
-- lane of each @:@ cell (exactly what 'lowerCon' builds for source
-- @(:)@ applications), so general case analysis (@case xs of [] ->
-- ...; (C# c : rest) -> ...@) observes the same list any other
-- producer builds. 'unpackCString#' decodes Latin-1 (one byte per
-- 'Char', matching GHC); the 'Utf8' variants decode well-formed UTF-8
-- arithmetically and trap loudly ('trapHere', never a fabricated
-- character) on structurally invalid bytes: a bad leading byte or a
-- missing/malformed continuation byte. Surrogate halves and
-- out-of-range codepoints decode arithmetically (GHC accepts them from
-- well-formed literal bytes); only malformed structure traps. Looping
-- lives in two per-module runtime helpers
-- ('mstg.unpackAppendCString', 'mstg.unpackAppendCStringUtf8',
-- pinned in 'rtsInterface'); the two non-appending primops call the
-- matching helper with the shared @[]@ global ('nilGlobal'). No call
-- site ever casts: addresses, boxes and cells are all opaque 'TyPtr'.
-- The boxed-head contract is enforced, never assumed. Every
-- base-subsystem @:@ producer ('mstg.itos', 'mstg.showWord',
-- 'mstg.consChars', 'mstg.intPartPad', 'mstg.zerosFill',
-- 'mstg.showDouble' digits, 'mstg.tupleGo' separators, 'showSApply'
-- punctuation) builds its cells through 'mstg.consChar' (pinned in
-- 'rtsInterface'), which allocates the @C#@ box itself, so digit
-- cells and unpacked literal cells share one layout. Every @:@ head
-- consumer ('mstg.putStr', 'copyChars') forces the head box, checks
-- its tag against the @C#@ box tag, and traps loudly ('trapHere')
-- on any other shape instead of printing a fabricated byte.
-- See Note [CString Unpacking] at 'lowerBuiltinApp',
-- 'unpackCStringBuiltin', 'unpackAppendCStringBuiltin',
-- 'emitConsCharHelp' and 'emitPutStrHelp'.
-- 'emitUnpackAppendCStringHelp' and 'emitUnpackAppendCStringUtf8Help'.

-- Note [Monotonic Clock Foreign Calls]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Canonical benchmark drivers (and any Haskell program measuring
-- elapsed time) read the monotonic clock through GHC's RTS helper
-- @getMonotonicNSec :: IO Word64@: the pinned frontend spells it as
-- @ForeignStatic "ccall" "unsafe" "getMonotonicNSec" True@ with
-- erased state\/void arguments and a single @word64@ result (see the
-- @GHC.Internal.Clock@ boot-archive document). The old lowering
-- refused every foreign static call as @foreign static calls
-- unsupported: ...@, so no canonical program using the clock ever
-- lowered.
--
-- The admitted family is exactly the zero-payload monotonic-clock
-- entry points whose C ABI is @(void) -> Word64@: @getMonotonicNSec@
-- (GHC RTS, observed), @clock_gettime@ (POSIX simplified binding),
-- and @ghcjvm_monotonic_ns@ (JVM-hosted RTS twin). Admission is
-- exact-shape (see 'isMonotonicClockCall'): @ccall@, @unsafe@,
-- function, erased state\/void arguments only, single @i64@ result.
-- Any other conv, safety, payload shape (notably the real
-- two-argument @(clockid, timespec*)@ @clock_gettime@ out-pointer
-- ABI), or result rep stays a loud refusal naming the real label.
--
-- Lowering (see 'clockMonotonicBuiltin') calls libc @clock_gettime@
-- with a target-selected @CLOCK_MONOTONIC@ id (see
-- 'monotonicClockId': Linux 1, macOS\/Darwin 6; unknown triples fail
-- closed, since another platform's id would read the wrong clock)
-- into a stack @struct timespec@ and computes @sec * 10^9 + nsec@
-- with exact integer arithmetic: monotonic by construction, exact
-- for fewer than ~292 years of counter uptime, and linkable with
-- plain @clang@\/libc on every registered triple. A nonzero return
-- traps loudly ('trapHere', never a fabricated timestamp). The
-- declaration is pinned in 'rtsInterface' (prototype agreement) and
-- emitted beside @calloc@\/@ecvt@\/@strtod@ (see
-- 'clockGettimeDecl'). The single @i64@ result rides the bare lane,
-- exactly like single-rep primops (see 'oneRet').
-- See Note [Monotonic Clock Foreign Calls] at the 'ForeignStatic'
-- case of 'lowerVal', 'isMonotonicClockCall', 'clockMonotonicBuiltin',
-- 'monotonicClockId' and 'clockGettimeDecl'.

-- | Monotonic-clock RTS entry points admitted for direct
-- @clock_gettime@ lowering (See Note [Monotonic Clock Foreign
-- Calls]): the exact zero-payload @(void) -> Word64@ C ABI members of
-- the family, nothing else.
monotonicClockLabels :: [String]
monotonicClockLabels =
  ["getMonotonicNSec", "clock_gettime", "ghcjvm_monotonic_ns"]

-- | Whether a foreign argument carries no runtime content for the
-- clock family: the erased state token and the zero-width void
-- actual (both spellings the pinned frontend emits).
isClockStateArg :: AstArg -> Bool
isClockStateArg (AstVar ident) = isVoidPrim ident || isRealWorldPrim ident
isClockStateArg _ = False

-- | Target-selected @CLOCK_MONOTONIC@ clock id (See Note [Monotonic
-- Clock Foreign Calls]).
monotonicClockId :: String -> Either String Integer
monotonicClockId triple
  | "linux" `isInfixOf` triple = Right 1
  | "macosx" `isInfixOf` triple = Right 6
  | "darwin" `isInfixOf` triple = Right 6
  | otherwise =
      Left
        ("MstgToLlvmBitcode: monotonic clock unsupported on triple: "
          ++ triple
        )

-- | Exact-shape admission for the foreign monotonic-clock family
-- (See Note [Monotonic Clock Foreign Calls]).
isMonotonicClockCall :: String -> String -> String -> Bool -> [AstArg]
  -> [LlvmType] -> Bool
isMonotonicClockCall conv safety label isFunc args retTys =
  conv == "ccall"
    && safety == "unsafe"
    && isFunc
    && label `elem` monotonicClockLabels
    && all isClockStateArg args
    && retTys == [i64]

-- | Lower an admitted monotonic-clock foreign call to a libc
-- @clock_gettime@-based nanosecond readout (See Note [Monotonic
-- Clock Foreign Calls]).
clockMonotonicBuiltin :: [LlvmType] -> M (LlvmValue, LlvmType)
clockMonotonicBuiltin retTys = do
  ret <- oneRet retTys "getMonotonicNSec"
  triple <- getTriple
  clkId <- eitherFail (monotonicClockId triple)
  let tsTy = TyStruct False [i64, i64]
  slot <- emitV (IAlloca tsTy (intConst i64 1) (Just 8))
  let clockTy = TyFun i32 [i32, TyPtr] False
  rc <-
    emitV
      (ICall TailNone CCC clockTy (ValGlobal "clock_gettime")
        [intConst i32 clkId, slot] [])
  ok <- emitV (ICmp ICmpEq i32 rc (intConst i32 0))
  tBad <- fresh "clock.bad"
  tOk <- fresh "clock.ok"
  _ <- emit (ICondBr ok tOk tBad)
  beginBlock tBad
  trapHere
  beginBlock tOk
  secPtr <-
    emitV
      (IGetElementPtr True tsTy slot [intConst i64 0, intConst i32 0])
  sec <- emitV (ILoad i64 secPtr Nothing False)
  nsecPtr <-
    emitV
      (IGetElementPtr True tsTy slot [intConst i64 0, intConst i32 1])
  nsec <- emitV (ILoad i64 nsecPtr Nothing False)
  hi <- emitV (IBinop BMul [] i64 sec (intConst i64 1000000000))
  ns <- emitV (IBinop BAdd [] i64 hi nsec)
  out <- coerceTo (ns, i64) ret
  pure (out, ret)

-- Note [General C Foreign Calls]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Beyond the clock family, pinned GHC 9.14 STG spells C downcalls
-- as @ForeignStatic "ccall" safe|unsafe <label> True@ with
-- first-order unboxed arguments (machine integers, 32-bit words,
-- addresses riding the pointer lane, floats, doubles) plus an
-- erased state token, and a single first-order result (or no result
-- for @IO ()@ downcalls such as 'free'; the
-- tier-3 FFI suite's @bench_transform@\/@bench_call_cb@ helpers:
-- @(i32) -> i32@ and @(ptr, i32) -> i32@ through the allowlisted
-- C companion, which the runner links into the target executable
-- exactly like the native leg). They lower to direct @CCC@ calls
-- against one recorded declaration per label (the "noteForeignDecl"
-- recorder with the "foreignDecl" emitter): the prototype is read
-- off the lowered argument and result lanes, so declaration and call agree
-- by construction and 'canonicalizeModule' merges them without
-- conflict. A call carrying an 'Addr#'\/pointer-lane argument (a
-- byte-array payload from 'byteArrayContents#' or
-- 'mutableByteArrayContents#', never the buffer header) routes
-- through the policy helper 'foreignPtrCall' (See Note [ByteArray
-- and Addr Foreign Pointer Lanes] in @MstgToLlvm@). Admission is
-- exact-shape: @ccall@ only, @safe@ or
-- @unsafe@ (no thread runtime exists, so both lower to a direct
-- call), a function symbol (never a global address), a valid C
-- identifier label, erased state\/void arguments only, and a
-- single first-order result lane. Anything else -- @capi@ (the
-- pinned frontend has no @interruptible@ spelling at all: it is a
-- parse error there, so @capi@ is the exercised
-- unsupported-convention refusal at 'emit-target'; the backend
-- guard stays for other frontends), lifted\/struct results,
-- unknown argument lanes -- refuses loudly at 'emit-target', never
-- guessed. @safe@ and @unsafe@ share one lowering deliberately:
-- without threads or asynchronous delivery they are
-- observationally identical.
--
-- Two pinned-base C helpers bypass the external declaration:
-- @rintDouble@\/@rintFloat@ (base's @round@ for 'Double'\/'Float')
-- lower to the matching @llvm.rint@ intrinsic ('rintCall'), never
-- to a link-time symbol (base's cbits do not ship with the target
-- link). The intrinsic is round-half-even, exactly GHC's 'round'
-- for finite in-range inputs; NaN, infinities, and magnitudes past
-- the 'Int' range are a documented boundary (native wraps or
-- raises, the target truncates the rint value). Any other shape
-- under the same label refuses loudly, never rerouted.
--
-- Unit-result downcalls (@IO ()@ foreign imports such as 'free')
-- lower to a @void@ call with no value lanes (the state token is
-- erased, like the other state-only primops); a pure unit downcall
-- refuses loudly instead of silently dropping the call.
--
-- @wrapper@ imports need an RTS trampoline ('createAdjustor'
-- machine code the collector-free backend cannot synthesize), so
-- the exact 'createAdjustor' label traps loudly at the call site
-- (the 'divZeroError' precedent: the abort is the whole observable
-- behavior on the taken path, and no link-time symbol is needed).
-- 'ForeignDynamic' (a computed address with no static declaration
-- to record) still refuses loudly. See Note [General C Foreign Calls]
-- at 'foreignStaticCall' and "noteForeignDecl".
--
-- | Admit one general C downcall or refuse loudly (see Note
-- [General C Foreign Calls]): the monotonic-clock family is
-- claimed before this runs (see the 'ForeignStatic' case of
-- 'lowerVal').
foreignStaticCall
  :: String -> String -> String -> Bool -> [AstArg] -> [LlvmType]
  -> M (LlvmValue, LlvmType)
foreignStaticCall conv safety label isFunc args retTys
  | label == "createAdjustor" = do
      _ <- emit
        (ICall TailNone CCC (TyFun TyVoid [] False)
          (ValGlobal "mstg.abort") [] [])
      _ <- emit IUnreachable
      cont <- fresh "adjustor.cont"
      beginBlock cont
      pure (ValConstTy TyPtr ConstUndef, TyPtr)
  | (label == "rintDouble" || label == "rintFloat")
  , conv == "ccall"
  , isFunc
  , validForeignLabel label = rintCall label args retTys
  | conv == "ccall"
  , safety == "safe" || safety == "unsafe"
  , isFunc
  , validForeignLabel label = do
      lowered <- mapM lowerArg args
      let live = [(v, t) | (arg, (v, t)) <- zip args lowered, not (isErasedArg arg)]
          hasState = length live < length lowered
      actuals <- mapM checkLane live
      let params = map snd actuals
      case retTys of
        []
          -- A unit-result downcall ('free', and any other @IO ()@
          -- foreign import): the state token is erased, the call
          -- returns @void@, and the state struct has no value lanes
          -- (like the other state-only primops, see Note [General C
          -- Foreign Calls]). A pure unit downcall (no state token)
          -- has no observable effect, so it refuses loudly instead
          -- of silently dropping the call.
          | hasState -> do
              noteForeignDecl label TyVoid params
              inst <- eitherFail (callInst TyVoid params actuals)
              _ <- emit inst
              buildStruct retTys []
          | otherwise -> foreignRefuse
        [ret]
          | isFirstOrder ret -> do
              noteForeignDecl label ret params
              inst <- eitherFail (callInst ret params actuals)
              v <- emitV inst
              -- A stateful downcall returns its value through the
              -- 'MkSolo#' single-field struct (like the other
              -- state-pair primops); a pure downcall returns it bare.
              if hasState
                then buildStruct retTys [(v, ret)]
                else pure (v, ret)
          | otherwise -> foreignRefuse
        _ -> foreignRefuse
  | otherwise = foreignRefuse
  where
    foreignRefuse =
      lowerFail
        ("MstgToLlvmBitcode: foreign static calls unsupported: "
           ++ label
           ++ " ("
           ++ conv
           ++ "/"
           ++ safety
           ++ ")"
        )
    isErasedArg (AstVar ident) = isVoidPrim ident || isRealWorldPrim ident
    isErasedArg _ = False
    -- | One admitted downcall instruction: a pointer-lane call (an
    -- @Addr#@\/byte-array payload argument) routes through the
    -- policy helper 'foreignPtrCall' (See Note [ByteArray and Addr
    -- Foreign Pointer Lanes] in @MstgToLlvm@), a scalar-only call
    -- keeps the plain direct @CCC@ shape. Both agree with the
    -- recorded declaration by construction (same label\/types).
    callInst frt fparams factuals
      | TyPtr `elem` fparams =
          foreignPtrCall
            (ForeignCall label
              (if safety == "safe" then FfiSafe else FfiUnsafe)
              frt fparams)
            (map fst factuals)
      | otherwise =
          Right (ICall TailNone CCC (TyFun frt fparams False)
            (ValGlobal label) (map fst factuals) [])
    -- | Base's C rounding helpers (see Note [General C Foreign
    -- Calls]): @rintDouble :: Double -> Double@ ('round' for
    -- 'Double') and @rintFloat@ funnel through the matching
    -- @llvm.rint@ intrinsic (round-half-even, exactly GHC's 'round'
    -- for finite in-range inputs). The shape must match exactly --
    -- a same-named symbol with any other prototype is a loud
    -- refusal, never a rerouted call -- and no declaration is
    -- recorded (intrinsics need no C symbol, so the link stays
    -- hermetic).
    rintCall lbl fargs frets = do
      let (wantTy, intrin) =
            if lbl == "rintDouble"
              then (TyDouble, "llvm.rint.f64")
              else (TyFloat, "llvm.rint.f32")
      lowered <- mapM lowerArg fargs
      let live =
            [ (v, t)
            | (arg, (v, t)) <- zip fargs lowered
            , not (isErasedArg arg)
            ]
          hasState = length live < length lowered
      actuals <- mapM checkLane live
      case (actuals, frets) of
        ([(x, t)], [ret])
          | t == wantTy && ret == wantTy -> do
              noteBitIntrin intrin
              v <-
                emitV
                  (ICall TailNone CCC (TyFun wantTy [wantTy] False)
                    (ValGlobal intrin)
                    [x]
                    []
                  )
              if hasState
                then buildStruct frets [(v, ret)]
                else pure (v, ret)
        _ -> foreignRefuse
    checkLane (v, t) = case t of
      TyInt 64 -> pure (v, t)
      TyInt 32 -> pure (v, t)
      TyInt 16 -> pure (v, t)
      TyInt 8 -> pure (v, t)
      TyFloat -> pure (v, t)
      TyDouble -> pure (v, t)
      TyPtr -> pure (v, t)
      _ ->
        lowerFail
          ("MstgToLlvmBitcode: foreign argument needs a first-order lane, got: "
             ++ show t
          )
    isFirstOrder t = case t of
      TyInt 64 -> True
      TyInt 32 -> True
      TyInt 16 -> True
      TyInt 8 -> True
      TyFloat -> True
      TyDouble -> True
      TyPtr -> True
      _ -> False
    validForeignLabel (c : cs) =
      (c == '_' || isAlpha c) && all (\x -> x == '_' || isAlphaNum x) cs
    validForeignLabel [] = False

-- Note [Canonical Integer Bignum Lowering]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The canonical tier-2 suite threads exact 'Integer' arithmetic
-- through the 'GHC.Internal.Bignum.Integer' entry points that survive
-- @-O2@ ('bernoulli' needs 'integerAbs', 'integerAdd', 'integerSub',
-- 'integerMul', 'integerDiv', 'integerNegate' and 'integerToInt#';
-- 'integer-divmod' additionally needs 'integerMod',
-- 'integerDivMod', 'integerQuotRem', 'integerNe', 'integerGe' and the
-- '(^)' worker '$w$spowImpl1'; the 'Integer'-bitwise family needs
-- 'integerAnd', 'integerOr' and 'integerXor' (two's-complement
-- infinite-sign-extension semantics, exactly like GHC). The
-- simplifier keeps every 'BigNat' manipulation inside those
-- un-inlined calls: home-module STG only constructs small 'IS'
-- values, discriminates 'IS'\/'IP'\/'IN' (whose big payloads are
-- dead), and passes whole values back into the entry points, so
-- lowering exactly this value-level set closes the suite. Anything
-- else from that module ('integerGcd', shifts, 'integerLog2',
-- 'integerComplement', ...) still refuses loudly at the
-- 'unknown callee' gate: supported means differentially proven
-- ('mstg.integerGcd' below is an internal helper, not that entry
-- point).
--
-- 'bernoulli' additionally threads exact 'Rational's through the
-- pinned-9.14 SPECIALIZE workers '$w$s%' (@(%)@), '$w$sreduce'
-- (@reduce@) and '$w$s$c+' (@(+)@ on 'Ratio Integer'), each
-- returning the reduced @(numerator, denominator)@ pair. They lower
-- through one shared 'mstg.ratioReduce' core: Euclid's loop on the
-- truncating remainder ('mstg.integerGcd'; @gcd 0 0 = 0@ exactly like
-- the pinned oracle, no trap), exact truncating quotients, and the
-- pinned sign rules ('reduce' preserves signs, e.g. @reduce 6 (-9) =
-- 2/:-3@; @3 % (-2) = -3/:2@ and @0 % (-5) = 0/:1@ via the sign
-- fold in 'mstg.ratioPercent'; '(+)' reduces the cross sum in
-- 'mstg.ratioPlus'). A zero denominator traps ('mstg.abort'):
-- native raises 'divZeroError', and taken paths never supply one.
-- Anything else from 'GHC.Internal.Real' ('gcd', 'lcm',
-- 'fromRational', ...) still refuses loudly.
--
-- Values cross the boundary as genuine backend heap objects, so
-- GHC-compiled discrimination keeps working:
--
-- * 'IS' @x@: data object with the document's 'IS' tag, payload word
--   lane @x@ ('i64', two's complement).
-- * 'IP'\/'IN' @buf@: data object with the document's 'IP'\/'IN' tag,
--   payload pointer lane a zeroed @calloc@ buffer of @n + 1@ 'i64'
--   words: word 0 is the limb count @n@ (@n >= 1@, no leading zero
--   limbs), words @1..n@ the little-endian magnitude limbs. Zero is
--   always 'IS' @0@, never a big zero: the encoder normalizes.
--
-- Tags always resolve from the linked document's own constructor
-- table ('findCon'), with GHC-canonical fallbacks ('IS' 1, 'IP' 2,
-- 'IN' 3) when the table omits them (see 'runtimeConFallbacks').
-- Nothing about the encoding is observable except through the tag
-- (GHC code discriminates) and these helpers (which decode): no
-- GHC-compiled code in the supported fragment applies a 'BigNat'
-- primop to a payload directly, and any future program that does
-- refuses loudly on that unsupported primop instead of misreading.
--
-- Arithmetic is schoolbook over the decoded @(sign, limbs)@ form
-- with exact (wrapping-free-by-construction) 'i128' accumulators for
-- multiply and binary restoring division; every buffer is 'calloc'
-- zeroed so no uninitialized memory is observable. Signs follow GHC
-- exactly: 'Div'\/'Mod' round toward negative infinity, 'Quot'\/'Rem'
-- toward zero (one shared 'DivModQR' core with a floor flag), 'ToInt'
-- wraps modulo 2^64 (the low limb, negated for negatives), division
-- by zero traps ('mstg.abort': callers guard with an explicit zero
-- check that lowers to 'divZeroError', so the trap is unreachable on
-- taken paths). The restoring loop is top-aligned over the dividend:
-- it visits bits from @64*nA - 1@ down and writes quotient bits only
-- while the limb index is below the @qn1 = nA - nB + 1@-limb quotient
-- (a quotient-width-aligned start silently drops the dividend's top
-- bits against multi-limb divisors). Negative exponents to the power
-- worker trap the same way (native raises @"Negative exponent"@;
-- both fail, and taken paths never supply one).
-- See Note [Read-Int Token Lowering] for the @(^)@--adjacent
-- 'read @Int' chain the same benchmarks need.
--
-- Note [Read-Int Token Lowering]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Canonical benchmarks parse @--key=value@ parameters with @read ::
-- String -> Int@, which GHC lowers through the higher-order 'ReadP'
-- machine: '$w$sreadNumber<N>' (parameterized by the 'Int'
-- dictionary, precision and return continuation) scrutinized by
-- 'MkSolo#', wrapped in the 'Look' parser constructor, interpreted by
-- 'ReadP.run' and filtered by 'readEither<N>'. The parser
-- continuations are genuine higher-order values the backend cannot
-- apply, so the chain is lowered link by link with one private token
-- standing in for the unrepresentable parser function:
--
-- * '$w$sreadNumber<N>' matches the read-'Int' shape
--   @($fReadInt<N>, minPrec, cont)@ where @cont@ is either the
--   @readEither<N>@ full-consumption filter (the @read :: String ->
--   Int@ chain) or the 'ReadP' 'Applicative' @pure@ method
--   @$fApplicativeP[_$cpure]@ (the @reads :: String -> [(Int,
--   String)]@ chain GHC builds for @reads@-based integer parsers:
--   @case $w$sreadNumber2 dict prec pure of { MkSolo# w -> Look [w]
--   }@, then @ReadP.run@). Any other instance or continuation falls
--   through to the honest refusal; the worker, dictionary and
--   continuation numbers vary per module with GHC's specialization
--   census, see 'isVersionedBaseFn' and 'isReadPureCont'. Either
--   shape mints the same fresh two-object token (both objects carry
--   a tag, @-5@, disjoint from every tag the backend produces --
--   notably the black-hole tag @-4@, on which 'mstg.forceThunk'
--   aborts; @-5@ falls through to the pass-through arm. See
--   'readTokTag' and See Note [Thunk Blackholing and Update Frames]):
--   each continuation is a pure value the minting never evaluates,
--   and 'ReadP.run' interprets the token with the same read-'Int'
--   lexical rules either way (maximal munch yields exactly one pair
--   or none, so the @pure@-built parse list and the
--   @readEither@-filtered parse list coincide). The precision
--   argument arrives in either pipeline-legitimate form: the foreign
--   @ReadPrec.minPrec@ external, or its manifest-constant home-unit
--   alias (@Prec 0@ re-homed under the linking module by StgToMstg,
--   same occurrence name; see 'isReadMinPrec'). The dictionary,
--   precision and continuation arguments are never evaluated: all
--   three are pure values, so skipping them is observationally
--   silent. The token is meaningless outside this chain by
--   construction.
-- * 'Look' is ordinary constructor lowering (generic machinery): the
--   token rides its single field.
-- * 'ReadP.run' forces the parser, checks the 'Look' tag (from the
--   document table) and the token tag (anything else traps: an
--   ill-typed parser cannot arise from GHC code), then parses the
--   forced @[Char]@ spine with the exact native 'read @Int'
--   lexical rules (leading\/interior\/trailing ASCII whitespace
--   @[\\t\\n\\r ]@, optional single @-@ (never @+@), @0x\/0X@,
--   @0o\/0O@, @0b\/0B@ prefixes with at least one valid digit, maximal
--   decimal munch otherwise, value modulo 2^64 with negation
--   wrapping) and returns a genuine @[(Int, String)]@ list: one pair
--   with a real 'I#' box and the real input suffix as remainder, or
--   @[]@ when no digits parse.
-- * 'readEither<N>' is a general full-consumption filter over any
--   @[(a, String)]@ list (keeps pairs with an empty remainder):
--   faithful to the base worker, with malformed spines or non-pair
--   heads trapping loudly.
--
-- The observable contract is @read s :: Int@ (and @reads s ::
-- [(Int, String)]@ for the @pure@-continuation chain) for the whole
-- chain: valid inputs parse byte-identically to native GHC (proven
-- by the differential param-spelling legs), invalid inputs fail on
-- both sides (native raises, the target aborts; both nonzero, never
-- a fabricated value). Error-message strings ('readEither2\/5' CAFs)
-- are never forced: 'errorWithoutStackTrace' ignores its message and
-- aborts (See Note [Diagnostic Bottoms]), since the message may name
-- an unmaterializable external CAF.
-- See Note [Canonical Integer Bignum Lowering] for the bignum core
-- the same benchmarks need.
--
-- | 128-bit accumulator type for exact schoolbook multiply.
i128 :: LlvmType
i128 = TyInt 128

-- | Parser-token tag (See Note [Read-Int Token Lowering]): disjoint
-- from thunk (0), indirection (-1), file-handle (-2), function (-3),
-- the black-hole tag (-4, see Note [Thunk Blackholing and Update
-- Frames]) and every positive data tag. @-4@ is deliberately NOT
-- reused here: 'mstg.forceThunk' aborts on it, so a token carrying
-- it would misfire as @<<loop>>@ the first time the parser is run.
readTokTag :: Integer
readTokTag = -5

-- | Constructor tags the integer core resolves per document.
data IntTags = IntTags
  { itIS :: Integer
  , itIP :: Integer
  , itIN :: Integer
  }

-- | Constructor tags plus shared globals the read chain resolves per
-- document. Resolved separately from 'IntTags': pure-bignum modules
-- carry no 'ReadP' constructors, and tag-less modules must keep
-- compiling (see 'ensureHelper').
data ReadTags = ReadTags
  { rdLook :: Integer
  , rdPair :: Integer
  , rdIBox :: Integer
  , rdChar :: Integer
  , rdRt :: RtTags
  , rdNil :: LlvmValue
  }

intConIdent :: String -> AstIdent
intConIdent = conIdent "GHC.Internal.Bignum.Integer"

-- | Resolve the integer constructor tags from the linked document's
-- own table (See Note [Canonical Integer Bignum Lowering]). A
-- missing entry is a loud lowering failure, never a guessed tag.
resolveIntTags :: Ctx -> M IntTags
resolveIntTags ctx = do
  (tIS, _) <- findCon ctx (intConIdent "IS")
  (tIP, _) <- findCon ctx (intConIdent "IP")
  (tIN, _) <- findCon ctx (intConIdent "IN")
  pure (IntTags tIS tIP tIN)

-- | Resolve the read-chain tags and the shared @[]@ global (see Note
-- [Read-Int Token Lowering]).
resolveReadTags :: Ctx -> M ReadTags
resolveReadTags ctx = do
  (tLook, _) <-
    findCon ctx (conIdent "GHC.Internal.Text.ParserCombinators.ReadP" "Look")
  (tPair, _) <- findCon ctx (conIdent "GHC.Internal.Tuple" "(,)")
  (tIBox, _) <- findCon ctx (conIdent "GHC.Internal.Types" "I#")
  (tChar, _) <- findCon ctx (conIdent "GHC.Internal.Types" "C#")
  rt <- resolveRtTags ctx
  nil <- nilGlobal ctx
  pure (ReadTags tLook tPair tIBox tChar rt nil)

-- | Address of raw word @idx@ in a 'calloc' limb buffer. Word 0
-- holds the limb count; use 'limbAddr' for magnitude limbs.
wordAddr :: LlvmValue -> LlvmValue -> M LlvmValue
wordAddr base idx = emitV (IGetElementPtr True i64 base [idx])

-- | Load raw word @idx@.
wordLoad :: LlvmValue -> LlvmValue -> M LlvmValue
wordLoad base idx = do
  addr <- wordAddr base idx
  emitV (ILoad i64 addr Nothing False)

-- | Store raw word @idx@.
wordStore :: LlvmValue -> LlvmValue -> LlvmValue -> M ()
wordStore base idx val = do
  addr <- wordAddr base idx
  _ <- emit (IStore val addr Nothing False)
  pure ()

-- | Address of magnitude limb @k@ (buffer word @k + 1@).
limbAddr :: LlvmValue -> LlvmValue -> M LlvmValue
limbAddr base k = do
  k1 <- emitV (IBinop BAdd [] i64 k (intConst i64 1))
  wordAddr base k1

-- | Load magnitude limb @k@.
limbLoad :: LlvmValue -> LlvmValue -> M LlvmValue
limbLoad base k = do
  addr <- limbAddr base k
  emitV (ILoad i64 addr Nothing False)

-- | Store magnitude limb @k@.
limbStore :: LlvmValue -> LlvmValue -> LlvmValue -> M ()
limbStore base k val = do
  addr <- limbAddr base k
  _ <- emit (IStore val addr Nothing False)
  pure ()

-- | @calloc@ a zeroed @n@-word buffer (@n@ 'i64' words).
callocLimbs :: LlvmValue -> M LlvmValue
callocLimbs nwords = do
  let callocTy = TyFun TyPtr [i64, i64] False
  emitV
    (ICall TailNone CCC callocTy (ValGlobal "calloc")
      [nwords, intConst i64 8] [])

-- | @calloc@ a zeroed limb buffer for @n@ magnitude limbs (word 0
-- holds the count @n@, words @1..n@ the limbs).
callocMagBuf :: LlvmValue -> M LlvmValue
callocMagBuf n = do
  n1 <- emitV (IBinop BAdd [] i64 n (intConst i64 1))
  buf <- callocLimbs n1
  _ <- wordStore buf (intConst i64 0) n
  pure buf

-- | Emit the integer core once per document (see 'ensureHelper'): the
-- key is a function the group always defines.
ensureIntegerCore :: IntTags -> M ()
ensureIntegerCore tags =
  ensureHelper "mstg.integerNormN" (emitIntegerHelpers tags)

-- | Emit the read chain once per document (see 'ensureHelper').
ensureReadIntCore :: ReadTags -> M ()
ensureReadIntCore tags =
  ensureHelper "mstg.readSkipWs" (emitReadHelpers tags)

-- | Binary integer builtin: force both heap arguments and call the
-- named helper.
integerBinBuiltin :: Ctx -> [AstArg] -> String -> M (LlvmValue, LlvmType)
integerBinBuiltin ctx args name = case args of
  [xArg, yArg] -> do
    tags <- resolveIntTags ctx
    ensureIntegerCore tags
    x <- forceHeapArg xArg
    y <- forceHeapArg yArg
    v <- emitV
      (ICall TailNone CCFast (TyFun TyPtr [TyPtr, TyPtr] False)
        (ValGlobal name) [x, y] [])
    pure (v, TyPtr)
  _ -> lowerFail
    ("MstgToLlvmBitcode: " ++ name ++ " needs 2 heap arguments")

-- | Unary integer builtin.
integerUnBuiltin :: Ctx -> [AstArg] -> String -> M (LlvmValue, LlvmType)
integerUnBuiltin ctx args name = case args of
  [xArg] -> do
    tags <- resolveIntTags ctx
    ensureIntegerCore tags
    x <- forceHeapArg xArg
    v <- emitV
      (ICall TailNone CCFast (TyFun TyPtr [TyPtr] False)
        (ValGlobal name) [x] [])
    pure (v, TyPtr)
  _ -> lowerFail
    ("MstgToLlvmBitcode: " ++ name ++ " needs 1 heap argument")

integerAbsBuiltin, integerNegateBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
integerAbsBuiltin ctx args = integerUnBuiltin ctx args "mstg.integerAbs"
integerNegateBuiltin ctx args = integerUnBuiltin ctx args "mstg.integerNegate"

integerAddBuiltin, integerSubBuiltin, integerMulBuiltin
  :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
integerAddBuiltin ctx args = integerBinBuiltin ctx args "mstg.integerAdd"
integerSubBuiltin ctx args = integerBinBuiltin ctx args "mstg.integerSub"
integerMulBuiltin ctx args = integerBinBuiltin ctx args "mstg.integerMul"

-- | Division pair builtin: call 'mstg.integerDivModQR' and project or
-- reify both lanes.
integerDivQRBuiltin :: Ctx -> [AstArg] -> Bool -> Maybe Int -> M (LlvmValue, LlvmType)
integerDivQRBuiltin ctx args wantFloor project = case args of
  [xArg, yArg] -> do
    tags <- resolveIntTags ctx
    ensureIntegerCore tags
    x <- forceHeapArg xArg
    y <- forceHeapArg yArg
    let flag = if wantFloor
               then ValConst (ConstInt (TyInt 1) 1)
               else ValConst (ConstInt (TyInt 1) 0)
        qrTy = TyStruct False [TyPtr, TyPtr]
    both <- emitV
      (ICall TailNone CCFast (TyFun qrTy [TyPtr, TyPtr, TyInt 1] False)
        (ValGlobal "mstg.integerDivModQR") [x, y, flag] [])
    (q, _) <- extractComponent both qrTy 0
    (r, _) <- extractComponent both qrTy 1
    case project of
      Just 0 -> pure (q, TyPtr)
      Just _ -> pure (r, TyPtr)
      Nothing -> buildStruct [TyPtr, TyPtr] [(q, TyPtr), (r, TyPtr)]
  _ -> lowerFail
    "MstgToLlvmBitcode: integer division needs 2 heap arguments"

integerDivBuiltin, integerModBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
integerDivBuiltin ctx args = integerDivQRBuiltin ctx args True (Just 0)
integerModBuiltin ctx args = integerDivQRBuiltin ctx args True (Just 1)

integerDivModBuiltin, integerQuotRemBuiltin
  :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
integerDivModBuiltin ctx args = integerDivQRBuiltin ctx args True Nothing
integerQuotRemBuiltin ctx args = integerDivQRBuiltin ctx args False Nothing

-- | Comparison builtin: 'integerCmp' then select the shared
-- 'True'\/'False' globals (a real 'Bool' object, exactly what an
-- 'AlgAlt' on 'Bool' scrutinizes).
integerCmpBuiltin :: Ctx -> [AstArg] -> ICmpPred -> M (LlvmValue, LlvmType)
integerCmpBuiltin ctx args pred' = case args of
  [xArg, yArg] -> do
    tags <- resolveIntTags ctx
    ensureIntegerCore tags
    x <- forceHeapArg xArg
    y <- forceHeapArg yArg
    c <- emitV
      (ICall TailNone CCFast (TyFun i64 [TyPtr, TyPtr] False)
        (ValGlobal "mstg.integerCmp") [x, y] [])
    cond <- emitV (ICmp pred' i64 c (intConst i64 0))
    t <- trueGlobal ctx
    f <- falseGlobal ctx
    out <- emitV (ISelect TyPtr cond t f)
    pure (out, TyPtr)
  _ -> lowerFail
    "MstgToLlvmBitcode: integer comparison needs 2 heap arguments"

integerNeBuiltin, integerGeBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
integerNeBuiltin ctx args = integerCmpBuiltin ctx args ICmpNe
integerGeBuiltin ctx args = integerCmpBuiltin ctx args ICmpSge

-- | Unboxed 'Integer' comparison (see Note [Canonical Integer Bignum
-- Lowering]): the '#' family takes two heap 'Integer's through the
-- shared 'mstg.integerCmp' core and returns the bare 'Int#' 0\/1
-- the 'PrimAlt' use site matches (not the lifted 'Bool' objects the
-- boxed family selects). The predicate comes from the dispatch
-- site, never from program data.
integerNeHashBuiltin :: Ctx -> [AstArg] -> ICmpPred -> M (LlvmValue, LlvmType)
integerNeHashBuiltin ctx args pred' = case args of
  [xArg, yArg] -> do
    tags <- resolveIntTags ctx
    ensureIntegerCore tags
    x <- forceHeapArg xArg
    y <- forceHeapArg yArg
    c <- emitV
      (ICall TailNone CCFast (TyFun i64 [TyPtr, TyPtr] False)
        (ValGlobal "mstg.integerCmp") [x, y] [])
    cond <- emitV (ICmp pred' i64 c (intConst i64 0))
    out <- emitV (ICast CZExt cond i64)
    pure (out, i64)
  _ -> lowerFail
    "MstgToLlvmBitcode: unboxed integer comparison needs 2 heap arguments"

-- Note [Num Int Methods]
-- ~~~~~~~~~~~~~~~~~~~~~~
-- Pinned GHC 9.14 sometimes leaves the 'Num Int' dictionary methods
-- ('GHC.Internal.Num.$fNumInt_$c+', '$c-', '$c*', '$cnegate',
-- '$cabs', '$csignum', '$cfromInteger') as out-of-line calls instead
-- of inlining them to 'Int#' primops (notably the seed-carrying
-- accumulator of list-building loops, where the accumulator stays
-- boxed). Each takes boxed 'Int's (forced and unboxed like the
-- 'itos' argument: an 'I#' or a 'W#' box, never a guessed tag) and
-- returns a boxed 'Int' ('I#', the canonical 'Int' box, exactly
-- what a downstream 'case' on 'I#' scrutinizes). Arithmetic is the
-- exact two's-complement 'i64' lane ('fromInteger' truncates through
-- the shared 'mstg.integerToInt' core, exactly like
-- 'integerToInt#'); 'abs' of 'minBound' wraps (GHC semantics) and
-- 'signum' is 0 for 0, 1 for positives, -1 for negatives. Any other
-- arity or a non-'Int' argument refuses loudly. See Note [Num Int
-- Methods] at 'numIntBinBuiltin', 'numIntNegBuiltin',
-- 'numIntAbsBuiltin', 'numIntSignumBuiltin' and
-- 'numIntFromIntegerBuiltin'.
--
-- | One 'Num Int' binary method ('+', '-', '*') on boxed 'Int's.
numIntBinBuiltin :: Binop -> [AstArg] -> M (LlvmValue, LlvmType)
numIntBinBuiltin op args = case args of
  [xArg, yArg] -> do
    x <- unboxIntArg xArg
    y <- unboxIntArg yArg
    v <- emitV (IBinop op [] i64 x y)
    (boxed, _) <- boxInt (v, i64)
    pure (boxed, TyPtr)
  _ -> lowerFail
    "MstgToLlvmBitcode: Num Int binary method needs 2 Int arguments"

-- | The 'Num Int' negation method on a boxed 'Int'.
numIntNegBuiltin :: [AstArg] -> M (LlvmValue, LlvmType)
numIntNegBuiltin args = case args of
  [xArg] -> do
    x <- unboxIntArg xArg
    v <- emitV (IBinop BSub [] i64 (intConst i64 0) x)
    (boxed, _) <- boxInt (v, i64)
    pure (boxed, TyPtr)
  _ -> lowerFail
    "MstgToLlvmBitcode: Num Int negate needs 1 Int argument"

-- | The 'Num Int' absolute-value method on a boxed 'Int' ('minBound'
-- wraps, exactly like GHC's 'absInt').
numIntAbsBuiltin :: [AstArg] -> M (LlvmValue, LlvmType)
numIntAbsBuiltin args = case args of
  [xArg] -> do
    x <- unboxIntArg xArg
    neg <- emitV (ICmp ICmpSlt i64 x (intConst i64 0))
    nx <- emitV (IBinop BSub [] i64 (intConst i64 0) x)
    v <- emitV (ISelect i64 neg nx x)
    (boxed, _) <- boxInt (v, i64)
    pure (boxed, TyPtr)
  _ -> lowerFail
    "MstgToLlvmBitcode: Num Int abs needs 1 Int argument"

-- | The 'Num Int' sign method on a boxed 'Int'.
numIntSignumBuiltin :: [AstArg] -> M (LlvmValue, LlvmType)
numIntSignumBuiltin args = case args of
  [xArg] -> do
    x <- unboxIntArg xArg
    neg <- emitV (ICmp ICmpSlt i64 x (intConst i64 0))
    pos <- emitV (ICmp ICmpSgt i64 x (intConst i64 0))
    v <- emitV (ISelect i64 neg (intConst i64 (-1)) (intConst i64 0))
    w <- emitV (ISelect i64 pos (intConst i64 1) v)
    (boxed, _) <- boxInt (w, i64)
    pure (boxed, TyPtr)
  _ -> lowerFail
    "MstgToLlvmBitcode: Num Int signum needs 1 Int argument"

-- | The 'Num Int' conversion method: one heap 'Integer' in, one
-- boxed 'Int' out (truncation through the shared core, exactly like
-- 'integerToInt#').
numIntFromIntegerBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
numIntFromIntegerBuiltin ctx args = case args of
  [xArg] -> do
    tags <- resolveIntTags ctx
    ensureIntegerCore tags
    x <- forceHeapArg xArg
    v <- emitV
      (ICall TailNone CCFast (TyFun i64 [TyPtr] False)
        (ValGlobal "mstg.integerToInt") [x] [])
    (boxed, _) <- boxInt (v, i64)
    pure (boxed, TyPtr)
  _ -> lowerFail
    "MstgToLlvmBitcode: Num Int fromInteger needs 1 Integer argument"

-- | Unbox one 'Int' method argument: a bare word passes through,
-- a heap object is entered and unboxed through the 'I#'\/'W#' box
-- family (See Note [Box Family Unboxing]).
unboxIntArg :: AstArg -> M LlvmValue
unboxIntArg arg = do
  (val, ty) <- lowerArg arg
  case ty of
    TyInt 64 -> pure val
    TyPtr -> unboxTo i64 val
    _ -> lowerFail
      "MstgToLlvmBitcode: Num Int method needs an Int (or box)"

-- Note [Num Int Class-Op Dictionary Application]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- At @-O0@ a pinned-GHC @Int@ arithmetic site is the class selector
-- applied to the dictionary: @op $fNumInt x y@, with @op@ the
-- @GHC.Internal.Num@ class op ('+', '-', '*', 'negate', 'abs',
-- 'signum') recorded as an arity-1 external. The dictionary
-- argument is never lowered (it names an external CAF with no
-- definition in the link unit); only its canonical
-- @$fNumInt@ identity selects the path, and the remaining
-- explicit arguments dispatch to the exact boxed-@Int@ cores
-- above ('numIntBinBuiltin' and its unary family, whose result
-- is the boxed @I#@ heap value). Any other dictionary, any other
-- class op (notably @fromInteger@, whose argument is an
-- @Integer@), and any dropped explicit argument keep the honest
-- refusal: no other dictionary is ever replaced by @Int@.
-- See Note [Num Int Class-Op Dictionary Application] and
-- Note [Num Int Methods].

-- | Canonical-@$fNumInt@ class-op application (see Note
-- [Num Int Class-Op Dictionary Application]): 'Nothing' unless
-- the callee is a total-@Int@ class op and the first argument is
-- syntactically the canonical @$fNumInt@ dictionary identity.
numIntClassOpBuiltin :: AstIdent -> [AstArg] -> Maybe (M (LlvmValue, LlvmType))
numIntClassOpBuiltin callee args = case args of
  (AstVar dict : rest)
    | isBaseFn dict "GHC.Internal.Num" "$fNumInt" ->
        if isBaseFn callee "GHC.Internal.Num" "+" then Just (numIntBinBuiltin BAdd rest)
        else if isBaseFn callee "GHC.Internal.Num" "-" then Just (numIntBinBuiltin BSub rest)
        else if isBaseFn callee "GHC.Internal.Num" "*" then Just (numIntBinBuiltin BMul rest)
        else if isBaseFn callee "GHC.Internal.Num" "negate" then Just (numIntNegBuiltin rest)
        else if isBaseFn callee "GHC.Internal.Num" "abs" then Just (numIntAbsBuiltin rest)
        else if isBaseFn callee "GHC.Internal.Num" "signum" then Just (numIntSignumBuiltin rest)
        else Nothing
  _ -> Nothing

-- Note [Boxed Double Float Methods]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Pinned GHC 9.14 sometimes leaves the boxed 'Double'/'Float'
-- wrappers ('GHC.Internal.Float.plusDouble', 'minusDouble',
-- 'timesDouble', 'divideDouble', 'negateDouble', the 'Float'
-- spellings, the 'powerDouble'/'powerFloat' workers, the boxed
-- transcendental wrappers and the 'gt/ge/lt/le' comparisons, plus
-- 'GHC.Internal.Classes.eqDouble'/'eqFloat') as out-of-line calls
-- instead of inlining them to unboxed primops (notably
-- seed-carrying accumulators of list-building loops, where the
-- accumulator stays boxed). Each takes boxed values (forced and
-- unboxed like the 'Num Int' argument: a 'D#' or an 'F#' box, or
-- the bare lane, never a guessed tag) and returns the boxed result
-- ('D#', 'F#', or the shared 'True'/'False' 'Bool' objects a
-- downstream 'case' scrutinizes). Arithmetic is the exact IEEE-754
-- lane ('BFAdd'/'BFSub'/'BFMul'/'BFDiv', 'IFNeg'), comparisons are
-- ordered 'FCmp' predicates (false on NaN, matching GHC), and the
-- boxed transcendental wrappers share the exact unboxed cores
-- ('floatIntrinsicCore', 'floatPowCore', 'libmCore'; see Note
-- [Canonical Float Symbolic Primops]). Any other arity or a
-- non-'Double'/'Float' argument refuses loudly. See Note [Boxed
-- Double Float Methods] at 'lowerBuiltinApp', 'unboxFloatArg',
-- 'doubleBinBuiltin', 'doubleNegBuiltin', 'floatBoxedBinBuiltin',
-- 'floatBoxedNegBuiltin', 'floatBoxedCmpBuiltin',
-- 'floatBoxedUnaryBuiltin', 'floatBoxedLibmBuiltin' and
-- 'floatBoxedPowBuiltin'.
--
-- | Unbox one 'Double'/'Float' method argument: the bare lane passes
-- through, a heap object is entered and unboxed through the
-- 'D#'/'F#' box family (See Note [Box Family Unboxing]).
unboxFloatArg :: LlvmType -> AstArg -> M LlvmValue
unboxFloatArg wantTy arg = do
  (val, ty) <- lowerArg arg
  if ty == wantTy
    then pure val
    else case ty of
      TyPtr -> unboxTo wantTy val
      _ -> lowerFail
        "MstgToLlvmBitcode: Double/Float method needs a Double/Float (or box)"

-- | Exact unary float core shared by the unboxed primops at
-- 'lowerPrimop' and the boxed wrappers below (see Note [Canonical
-- Float Symbolic Primops]): one float-lane argument in, the
-- intrinsic call out. A non-float result rep refuses loudly.
floatIntrinsicCore
  :: String -> String -> LlvmType -> [(LlvmValue, LlvmType)] -> [LlvmType]
  -> M (LlvmValue, LlvmType)
floatIntrinsicCore src intrin wantTy lowered rets = case lowered of
  [a] -> do
    ret <- oneRet rets src
    if ret /= wantTy
      then lowerFail
        ("MstgToLlvmBitcode: " ++ src ++ " needs " ++ show wantTy
          ++ " result, got " ++ show ret)
      else do
        x <- coerceTo a wantTy
        noteBitIntrin intrin
        val <- emitV
          (ICall TailNone CCC (TyFun wantTy [wantTy] False)
            (ValGlobal intrin) [x] [])
        pure (val, ret)
  _ -> lowerFail ("MstgToLlvmBitcode: " ++ src ++ " needs 1 arg")

-- | Exact binary float core shared by the unboxed power primops at
-- 'lowerPrimop' and the boxed power wrappers below (see Note
-- [Canonical Float Symbolic Primops]).
floatPowCore
  :: String -> String -> LlvmType -> [(LlvmValue, LlvmType)] -> [LlvmType]
  -> M (LlvmValue, LlvmType)
floatPowCore src intrin wantTy lowered rets = case lowered of
  [a, b] -> do
    ret <- oneRet rets src
    if ret /= wantTy
      then lowerFail
        ("MstgToLlvmBitcode: " ++ src ++ " needs " ++ show wantTy
          ++ " result, got " ++ show ret)
      else do
        x <- coerceTo a wantTy
        y <- coerceTo b wantTy
        noteBitIntrin intrin
        val <- emitV
          (ICall TailNone CCC (TyFun wantTy [wantTy, wantTy] False)
            (ValGlobal intrin) [x, y] [])
        pure (val, ret)
  _ -> lowerFail ("MstgToLlvmBitcode: " ++ src ++ " needs 2 args")

-- Note [Fused Multiply-Add Lowering]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- GHC 9.14 spells the fused family @fmaddDouble# x y z = x*y + z@,
-- @fmsubDouble# = x*y - z@, @fnmaddDouble# = negate (x*y) + z@ and
-- @fnmsubDouble# = negate (x*y) - z@ (and the same four on 'Float#').
-- Each is one @llvm.fma.f64@\/@llvm.fma.f32@ call -- a single
-- rounding, as the primops promise -- with the sign variants formed
-- by exact 'IFNeg' of the product factor @x@ (the negated product
-- is exactly @(-x)*y@) and of the addend @z@. Negation is an exact
-- sign flip, so no extra rounding is introduced. The intrinsic is
-- declared once per module via 'noteBitIntrin'/'bitIntrinDecl'. A
-- result rep that is not the lane type, or an arity other than
-- three, refuses loudly.
-- See Note [Fused Multiply-Add Lowering] at 'floatFmaCore'.
floatFmaCore
  :: String -> Bool -> Bool -> String -> LlvmType
  -> [(LlvmValue, LlvmType)] -> [LlvmType] -> M (LlvmValue, LlvmType)
floatFmaCore src negProd negAddend intrin wantTy lowered rets =
  case lowered of
    [a, b, c] -> do
      ret <- oneRet rets src
      if ret /= wantTy
        then lowerFail
          ("MstgToLlvmBitcode: " ++ src ++ " needs " ++ show wantTy
            ++ " result, got " ++ show ret)
        else do
          x0 <- coerceTo a wantTy
          y <- coerceTo b wantTy
          z0 <- coerceTo c wantTy
          x <- if negProd then emitV (IFNeg wantTy x0) else pure x0
          z <- if negAddend then emitV (IFNeg wantTy z0) else pure z0
          noteBitIntrin intrin
          val <- emitV
            (ICall TailNone CCC (TyFun wantTy [wantTy, wantTy, wantTy] False)
              (ValGlobal intrin) [x, y, z] [])
          pure (val, ret)
    _ -> lowerFail ("MstgToLlvmBitcode: " ++ src ++ " needs 3 args")

-- | Exact libm core shared by the unboxed primops at 'lowerPrimop'
-- and the boxed wrappers below (see Note [Canonical Float Symbolic
-- Primops]): one float-lane argument in, the like-named C library
-- call out.
libmCore
  :: String -> String -> LlvmType -> [(LlvmValue, LlvmType)] -> [LlvmType]
  -> M (LlvmValue, LlvmType)
libmCore src label wantTy lowered rets = case lowered of
  [a] -> do
    ret <- oneRet rets src
    if ret /= wantTy
      then lowerFail
        ("MstgToLlvmBitcode: " ++ src ++ " needs " ++ show wantTy
          ++ " result, got " ++ show ret)
      else do
        x <- coerceTo a wantTy
        noteForeignDecl label wantTy [wantTy]
        val <- emitV
          (ICall TailNone CCC (TyFun wantTy [wantTy] False)
            (ValGlobal label) [x] [])
        pure (val, ret)
  _ -> lowerFail ("MstgToLlvmBitcode: " ++ src ++ " needs 1 arg")

-- | One boxed binary method ('+', '-', '*', '/') on boxed
-- 'Double's: unbox, run the exact IEEE-754 lane, rebox as 'D#'.
doubleBinBuiltin :: Binop -> [AstArg] -> M (LlvmValue, LlvmType)
doubleBinBuiltin op args = case args of
  [xArg, yArg] -> do
    x <- unboxFloatArg TyDouble xArg
    y <- unboxFloatArg TyDouble yArg
    v <- emitV (IBinop op [] TyDouble x y)
    (boxed, _) <- boxScalar "D#" (v, TyDouble)
    pure (boxed, TyPtr)
  _ -> lowerFail
    "MstgToLlvmBitcode: Double binary method needs 2 Double arguments"

-- | The boxed 'Double' negation method: unbox, negate, rebox.
doubleNegBuiltin :: [AstArg] -> M (LlvmValue, LlvmType)
doubleNegBuiltin args = case args of
  [xArg] -> do
    x <- unboxFloatArg TyDouble xArg
    v <- emitV (IFNeg TyDouble x)
    (boxed, _) <- boxScalar "D#" (v, TyDouble)
    pure (boxed, TyPtr)
  _ -> lowerFail
    "MstgToLlvmBitcode: Double negate needs 1 Double argument"

-- | One boxed binary method on boxed 'Float's: unbox, run the exact
-- IEEE-754 lane, rebox as 'F#'.
floatBoxedBinBuiltin :: Binop -> [AstArg] -> M (LlvmValue, LlvmType)
floatBoxedBinBuiltin op args = case args of
  [xArg, yArg] -> do
    x <- unboxFloatArg TyFloat xArg
    y <- unboxFloatArg TyFloat yArg
    v <- emitV (IBinop op [] TyFloat x y)
    (boxed, _) <- boxScalar "F#" (v, TyFloat)
    pure (boxed, TyPtr)
  _ -> lowerFail
    "MstgToLlvmBitcode: Float binary method needs 2 Float arguments"

-- | The boxed 'Float' negation method: unbox, negate, rebox.
floatBoxedNegBuiltin :: [AstArg] -> M (LlvmValue, LlvmType)
floatBoxedNegBuiltin args = case args of
  [xArg] -> do
    x <- unboxFloatArg TyFloat xArg
    v <- emitV (IFNeg TyFloat x)
    (boxed, _) <- boxScalar "F#" (v, TyFloat)
    pure (boxed, TyPtr)
  _ -> lowerFail
    "MstgToLlvmBitcode: Float negate needs 1 Float argument"

-- | One boxed 'Double'/'Float' comparison: unbox, run the ordered
-- 'FCmp' predicate (false on NaN, matching GHC), select the shared
-- 'True'/'False' objects.
floatBoxedCmpBuiltin
  :: Ctx -> LlvmType -> String -> FCmpPred -> [AstArg]
  -> M (LlvmValue, LlvmType)
floatBoxedCmpBuiltin ctx wantTy box pred' args = case args of
  [xArg, yArg] -> do
    x <- unboxFloatArg wantTy xArg
    y <- unboxFloatArg wantTy yArg
    cond <- emitV (FCmp pred' wantTy x y)
    t <- trueGlobal ctx
    f <- falseGlobal ctx
    out <- emitV (ISelect TyPtr cond t f)
    pure (out, TyPtr)
  _ -> lowerFail
    ("MstgToLlvmBitcode: " ++ box ++ " comparison needs 2 "
      ++ box ++ " arguments")

-- | One boxed unary wrapper over the exact intrinsic core: unbox,
-- run 'floatIntrinsicCore', rebox ('D#' for 'Double', 'F#' for
-- 'Float').
floatBoxedUnaryBuiltin
  :: String -> String -> LlvmType -> String -> [AstArg]
  -> M (LlvmValue, LlvmType)
floatBoxedUnaryBuiltin src intrin wantTy box args = case args of
  [xArg] -> do
    x <- unboxFloatArg wantTy xArg
    (v, _) <- floatIntrinsicCore src intrin wantTy [(x, wantTy)] [wantTy]
    (boxed, _) <- boxScalar box (v, wantTy)
    pure (boxed, TyPtr)
  _ -> lowerFail
    ("MstgToLlvmBitcode: " ++ src ++ " needs 1 argument")

-- | One boxed unary wrapper over the exact libm core: unbox, run
-- 'libmCore', rebox.
floatBoxedLibmBuiltin
  :: String -> String -> LlvmType -> String -> [AstArg]
  -> M (LlvmValue, LlvmType)
floatBoxedLibmBuiltin src label wantTy box args = case args of
  [xArg] -> do
    x <- unboxFloatArg wantTy xArg
    (v, _) <- libmCore src label wantTy [(x, wantTy)] [wantTy]
    (boxed, _) <- boxScalar box (v, wantTy)
    pure (boxed, TyPtr)
  _ -> lowerFail
    ("MstgToLlvmBitcode: " ++ src ++ " needs 1 argument")

-- | One boxed power wrapper over the exact power core: unbox both,
-- run 'floatPowCore', rebox.
floatBoxedPowBuiltin
  :: String -> String -> LlvmType -> String -> [AstArg]
  -> M (LlvmValue, LlvmType)
floatBoxedPowBuiltin src intrin wantTy box args = case args of
  [xArg, yArg] -> do
    x <- unboxFloatArg wantTy xArg
    y <- unboxFloatArg wantTy yArg
    (v, _) <- floatPowCore src intrin wantTy [(x, wantTy), (y, wantTy)] [wantTy]
    (boxed, _) <- boxScalar box (v, wantTy)
    pure (boxed, TyPtr)
  _ -> lowerFail
    ("MstgToLlvmBitcode: " ++ src ++ " needs 2 arguments")

-- | Canonical 'Integer' bitwise builtin: two heap arguments plus a
-- static op code (@0@ and, @1@ or, @2@ xor) into the shared
-- 'mstg.integerBitwise' core (see Note [Canonical Integer Bignum
-- Lowering]). The op comes from the dispatch site, never from
-- program data, so only the three differentially proven ops exist.
integerBitwiseBuiltin :: Ctx -> [AstArg] -> Integer -> M (LlvmValue, LlvmType)
integerBitwiseBuiltin ctx args op = case args of
  [xArg, yArg] -> do
    tags <- resolveIntTags ctx
    ensureIntegerCore tags
    x <- forceHeapArg xArg
    y <- forceHeapArg yArg
    v <- emitV
      (ICall TailNone CCFast (TyFun TyPtr [TyPtr, TyPtr, i64] False)
        (ValGlobal "mstg.integerBitwise") [x, y, intConst i64 op] [])
    pure (v, TyPtr)
  _ -> lowerFail
    "MstgToLlvmBitcode: integerBitwise needs 2 heap arguments"

-- | 'integerToInt#': the low 64 bits, wrapping (see Note [Canonical
-- Integer Bignum Lowering]). The unboxed 'Int#' result rides the
-- bare lane, exactly like a single-rep primop result.
integerToIntBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
integerToIntBuiltin ctx args = case args of
  [xArg] -> do
    tags <- resolveIntTags ctx
    ensureIntegerCore tags
    x <- forceHeapArg xArg
    v <- emitV
      (ICall TailNone CCFast (TyFun i64 [TyPtr] False)
        (ValGlobal "mstg.integerToInt") [x] [])
    pure (v, i64)
  _ -> lowerFail
    "MstgToLlvmBitcode: integerToInt# needs 1 heap argument"

-- Note [Integer From Word]
-- ~~~~~~~~~~~~~~~~~~~~~~~
-- 'GHC.Internal.Bignum.Integer.integerFromWord#' is the unboxed
-- @Word# -> Integer@ conversion: one bare word in, one heap
-- 'Integer' out. The lowering stores the word as the single
-- magnitude limb of a one-limb buffer and normalizes through the
-- shared 'intEncode' (see Note [Canonical Integer Bignum
-- Lowering]), which boxes zero and small magnitudes as 'IS' and
-- high-bit-set words as a one-limb 'IP' via its unsigned fit check,
-- exactly the pinned oracle's representation in every case. Any
-- other arity or a non-word argument is a loud refusal, never a
-- guessed box.
integerFromWordBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
integerFromWordBuiltin ctx args = case args of
  [wArg] -> do
    tags <- resolveIntTags ctx
    (wv, wt) <- lowerArg wArg
    case wt of
      TyInt 64 -> do
        ensureIntegerCore tags
        buf <- callocMagBuf (intConst i64 1)
        _ <- limbStore buf (intConst i64 0) wv
        v <- intEncode tags (intConst i64 1) (intConst i64 1) buf
        pure (v, TyPtr)
      _ -> lowerFail
        "MstgToLlvmBitcode: integerFromWord# needs a bare Word#"
  _ -> lowerFail
    "MstgToLlvmBitcode: integerFromWord# needs 1 word argument"

-- Note [Integer To Word]
-- ~~~~~~~~~~~~~~~~~~~~~
-- 'GHC.Internal.Bignum.Integer.integerToWord#' is the unboxed
-- @Integer -> Word#@ conversion: one heap 'Integer' in, the low 64
-- bits out (wrapping, exactly like the pinned oracle: the magnitude
-- limbs are base-2^64 digits, so limb 0 is the value mod 2^64
-- regardless of sign, and an empty limb vector is zero). The
-- lowering forces the heap object and dispatches on its tag through
-- the shared 'intDecode' (see Note [Canonical Integer Bignum
-- Lowering]). Any other arity or a non-heap argument is a loud
-- refusal, never a guessed word.
integerToWordBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
integerToWordBuiltin ctx args = case args of
  [xArg] -> do
    tags <- resolveIntTags ctx
    ensureIntegerCore tags
    x <- forceHeapArg xArg
    (_s, n, p) <- intDecode tags x
    isZero <- emitV (ICmp ICmpEq i64 n (intConst i64 0))
    out <- branchVal i64 isZero
      (pure (intConst i64 0, i64))
      (do lo <- limbLoad p (intConst i64 0)
          pure (lo, i64))
    pure (out, i64)
  _ -> lowerFail
    "MstgToLlvmBitcode: integerToWord# needs 1 heap argument"

-- | '$w$spowImpl1': @Integer -> Int# -> Integer@. The exponent arrives
-- as a bare 'i64' (or a box that coerces to one); anything else is a
-- loud refusal, never a guessed exponent.
integerPowBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
integerPowBuiltin ctx args = case args of
  [bArg, eArg] -> do
    tags <- resolveIntTags ctx
    ensureIntegerCore tags
    b <- forceHeapArg bArg
    (ev, et) <- lowerArg eArg
    e <- coerceTo (ev, et) i64
    v <- emitV
      (ICall TailNone CCFast (TyFun TyPtr [TyPtr, i64] False)
        (ValGlobal "mstg.integerPow") [b, e] [])
    pure (v, TyPtr)
  _ -> lowerFail
    "MstgToLlvmBitcode: $w$spowImpl1 needs a heap base and an Int# exponent"

-- Note [Integer Big-Exponent Power]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'GHC.Internal.Real.powImpl_$spowImpl2' is the pinned @(^)@
-- specialization at @Integer -> Integer -> Integer@ (the @USPEC
-- powImpl @Integer @Integer@ rule, verified in the pinned interface
-- files): unlike the @Int@-exponent sibling it carries no unfolding,
-- so calls survive simplification and reach the backend. Its
-- semantics, read off the generic 'powImpl' and verified on the
-- pinned oracle (@2^0 = 1@, @0^5 = 0@, a negative exponent raises
-- @ErrorCall "Negative exponent"@ and exits nonzero):
--
-- * a zero exponent yields @1@ (including @0^0@, like the oracle);
-- * a negative exponent traps, exactly like 'mstg.integerPow' (and
--   the oracle's raise: nonzero exit, no stdout to pair);
-- * an exponent that fits in a signed 64-bit word lowers through
--   the shared 'mstg.integerPow' squaring core (same result as the
--   'Int#'-exponent worker on every feasible input);
-- * an exponent past the signed range is unrepresentable whenever
--   @|b| >= 2@ (no machine could hold the result; the oracle itself
--   can only exhaust resources, never print a value), so it traps
--   instead of fabricating digits -- while @0@, @1@ and @-1@ bases
--   stay exact (@0^e = 0@, @1^e = 1@, @(-1)^e@ by the lowest limb's
--   parity bit, since the low limb is the value mod 2^64).
--
-- The fit check reads the exponent's decoded sign and limb count
-- through the shared 'intDecode' (see Note [Canonical Integer
-- Bignum Lowering]) with the same bounds 'intEncode' uses
-- ('maxIntMag' for positive, 'minNegMag' for negative exponents),
-- so the two can never disagree on what fits. Any other arity or a
-- non-heap argument refuses loudly.
-- See Note [Integer Big-Exponent Power] at 'powImpl2Builtin'.
--
-- | @powImpl_$spowImpl2 base exp@: exact @Integer@ power with a heap
-- 'Integer' exponent (See Note [Integer Big-Exponent Power]). The
-- base and the exponent are forced like every other bignum entry
-- point; a non-heap argument refuses at compile time, and only an
-- unrepresentable result traps at runtime (fail-closed, never a
-- fabricated power).
-- See Note [Integer Big-Exponent Power].
powImpl2Builtin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
powImpl2Builtin ctx args = case args of
  [bArg, eArg] -> do
    tags <- resolveIntTags ctx
    ensureIntegerCore tags
    b <- forceHeapArg bArg
    e <- forceHeapArg eArg
    (sE, nE, pE) <- intDecode tags e
    isZeroE <- emitV (ICmp ICmpEq i64 nE (intConst i64 0))
    vE <- branchVal TyPtr isZeroE
      (do one <- intBoxIS tags (intConst i64 1)
          pure (one, TyPtr))
      (do singleE <- emitV (ICmp ICmpEq i64 nE (intConst i64 1))
          vS <- branchVal TyPtr singleE
            (singleLimbExp tags b sE pE)
            (bigExp tags b sE pE)
          pure (vS, TyPtr))
    pure (vE, TyPtr)
  _ -> lowerFail
    "MstgToLlvmBitcode: powImpl_$spowImpl2 needs a heap base and a heap exponent"
  where
    powCall base expo = emitV
      (ICall TailNone CCFast (TyFun TyPtr [TyPtr, i64] False)
        (ValGlobal "mstg.integerPow") [base, expo] [])
    -- A trap arm's block is terminated by the trap, so the value
    -- below is dead: it only satisfies the pure result shape (the
    -- same contract as the bottom builtins, e.g. 'errorBuiltin').
    -- The combinator closes the fresh dead block with its join
    -- branch, never the trapped block.
    deadArm = do
      trapHere
      dead <- fresh "powimpl2.dead"
      beginBlock dead
      pure (ValConstTy TyPtr ConstUndef, TyPtr)
    -- One exponent limb: convert exactly when it fits in a signed
    -- word, else share the unrepresentable-exponent tail.
    singleLimbExp tags base sExp pExp = do
      lo <- limbLoad pExp (intConst i64 0)
      posExp <- emitV (ICmp ICmpSgt i64 sExp (intConst i64 0))
      fitsPos <- emitV (ICmp ICmpUle i64 lo (intConst i64 maxIntMag))
      fitsNeg <- emitV (ICmp ICmpUle i64 lo (intConst i64 minNegMag))
      fits <- emitV (ISelect (TyInt 1) posExp fitsPos fitsNeg)
      isFit <- emitV
        (ICmp ICmpNe (TyInt 1) fits (ValConst (ConstInt (TyInt 1) 0)))
      vF <- branchVal TyPtr isFit
        (do negLo <- emitV (IBinop BSub [] i64 (intConst i64 0) lo)
            expo <- emitV (ISelect i64 posExp lo negLo)
            v <- powCall base expo
            pure (v, TyPtr))
        (bigExp tags base sExp pExp)
      pure (vF, TyPtr)
    -- The exponent does not fit in a signed word. A negative one
    -- traps (like 'mstg.integerPow' and the oracle's raise); a huge
    -- positive one is exact for @0@/@1@/@-1@ bases and traps
    -- otherwise (unrepresentable: the oracle can only exhaust
    -- resources there, never print a value).
    bigExp tags base sExp pExp = do
      negExp <- emitV (ICmp ICmpSlt i64 sExp (intConst i64 0))
      vN <- branchVal TyPtr negExp
        deadArm
        (do (sB, nB, pB) <- intDecode tags base
            bZero <- emitV (ICmp ICmpEq i64 nB (intConst i64 0))
            vB <- branchVal TyPtr bZero
              (do z <- intBoxIS tags (intConst i64 0)
                  pure (z, TyPtr))
              (smallBase tags sB nB pB pExp)
            pure (vB, TyPtr))
      pure (vN, TyPtr)
    -- Huge positive exponent, nonzero base: @1^e = 1@, @(-1)^e@ by
    -- the exponent's parity bit, anything else traps.
    smallBase tags sBase nBase pBase pExp = do
      singleB <- emitV (ICmp ICmpEq i64 nBase (intConst i64 1))
      vS <- branchVal TyPtr singleB
        (do loB <- limbLoad pBase (intConst i64 0)
            isOneMag <- emitV (ICmp ICmpEq i64 loB (intConst i64 1))
            vO <- branchVal TyPtr isOneMag
              (do posB <- emitV (ICmp ICmpSgt i64 sBase (intConst i64 0))
                  vP <- branchVal TyPtr posB
                    (do one <- intBoxIS tags (intConst i64 1)
                        pure (one, TyPtr))
                    (do loE <- limbLoad pExp (intConst i64 0)
                        bit <- emitV (IBinop BAnd [] i64 loE (intConst i64 1))
                        oddE <- emitV
                          (ICmp ICmpNe i64 bit (intConst i64 0))
                        negOne <- intBoxIS tags (intConst i64 (-1))
                        vE <- branchVal TyPtr oddE
                          (pure (negOne, TyPtr))
                          (do one <- intBoxIS tags (intConst i64 1)
                              pure (one, TyPtr))
                        pure (vE, TyPtr))
                  pure (vP, TyPtr))
              deadArm
            pure (vO, TyPtr))
        deadArm
      pure (vS, TyPtr)

-- Note [Word Power Worker]
-- ~~~~~~~~~~~~~~~~~~~~~~~~
-- 'GHC.Internal.Real.$w$spowImpl' is the strict worker for '(^)' at
-- machine word ('Word#' -> 'Int#' -> 'Word#'): the exact shape GHC's
-- worker/wrapper split leaves behind for monomorphic '(^)' at
-- 'Word' (and, by two's-complement identity, at 'Int'). It shares
-- its base name with the 'Integer' worker '$w$spowImpl1' under a
-- different GHC unique, but the shapes are unrelated: the 'Integer'
-- worker takes a heap base through 'mstg.integerPow', while this
-- worker takes two bare words through 'mstg.wordPow'. The builtin
-- enforces the unboxed shape on both arguments (workers take
-- unboxed values by construction): anything arriving boxed or
-- heaped -- notably an 'Integer'-shaped name collision -- is a loud
-- refusal, never a miscompile. Wrapping 'mul' is exact for both
-- 'timesWord#' and 'timesInt#', and the negative-exponent trap
-- matches the pinned oracle (which raises, exiting nonzero) without
-- fabricating a value.
wordPowBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
wordPowBuiltin _ctx args = case args of
  [bArg, eArg] -> do
    (bv, bt) <- lowerArg bArg
    (ev, et) <- lowerArg eArg
    case (bt, et) of
      (TyInt 64, TyInt 64) -> do
        ensureHelper "mstg.wordPow" emitWordPowHelpers
        v <- emitV
          (ICall TailNone CCFast (TyFun i64 [i64, i64] False)
            (ValGlobal "mstg.wordPow") [bv, ev] [])
        pure (v, i64)
      _ -> lowerFail
        "MstgToLlvmBitcode: $w$spowImpl needs two bare words (Word# -> Int# -> Word#)"
  _ -> lowerFail
    "MstgToLlvmBitcode: $w$spowImpl needs a word base and an Int# exponent"

-- | Specialized 'Ratio Integer' pair builtin: call the named helper
-- with two forced heap arguments and reify the @(num, den)@ struct
-- (See Note [Canonical Integer Bignum Lowering]).
ratioPairBuiltin :: Ctx -> [AstArg] -> String -> M (LlvmValue, LlvmType)
ratioPairBuiltin ctx args name = case args of
  [xArg, yArg] -> do
    tags <- resolveIntTags ctx
    ensureIntegerCore tags
    x <- forceHeapArg xArg
    y <- forceHeapArg yArg
    let qrTy = TyStruct False [TyPtr, TyPtr]
    v <- emitV
      (ICall TailNone CCFast (TyFun qrTy [TyPtr, TyPtr] False)
        (ValGlobal name) [x, y] [])
    pure (v, qrTy)
  _ -> lowerFail
    ("MstgToLlvmBitcode: " ++ name ++ " needs 2 heap arguments")

ratioReduceBuiltin, ratioPercentBuiltin
  :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
ratioReduceBuiltin ctx args = ratioPairBuiltin ctx args "mstg.ratioReduce"
ratioPercentBuiltin ctx args = ratioPairBuiltin ctx args "mstg.ratioPercent"

-- | '$w$s$c+': @(x, y, x', y')@ are the four stored lanes of the two
-- 'Ratio Integer' operands (see Note [Canonical Integer Bignum
-- Lowering]).
ratioPlusBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
ratioPlusBuiltin ctx args = case args of
  [xArg, yArg, xpArg, ypArg] -> do
    tags <- resolveIntTags ctx
    ensureIntegerCore tags
    x <- forceHeapArg xArg
    y <- forceHeapArg yArg
    xp <- forceHeapArg xpArg
    yp <- forceHeapArg ypArg
    let qrTy = TyStruct False [TyPtr, TyPtr]
    v <- emitV
      (ICall TailNone CCFast (TyFun qrTy [TyPtr, TyPtr, TyPtr, TyPtr] False)
        (ValGlobal "mstg.ratioPlus") [x, y, xp, yp] [])
    pure (v, qrTy)
  _ -> lowerFail
    "MstgToLlvmBitcode: mstg.ratioPlus needs 4 heap arguments"

-- | The @read @Int@ precision argument in either pipeline-legitimate
-- form (See Note [Read-Int Token Lowering]): the foreign
-- @ReadPrec.minPrec@ external, or its manifest-constant home-unit
-- alias (@Prec 0@ re-homed under the linking module, same occurrence
-- name and namespace, unit and module present, no parent
-- or ordinal). Lambda-bound precision variables stay local-shaped
-- (no unit\/module) and refuse; a renamed alias (disambiguation
-- collision) no longer carries the occurrence name and refuses.
isReadMinPrec :: AstIdent -> Bool
isReadMinPrec ident =
  identEntity ident == BindingEntity
    && identNamespace ident == "v"
    && identName ident == "minPrec"
    && identParent ident == Nothing
    && identOrdinal ident == Nothing
    && identUnit ident /= Nothing
    && identModule ident /= Nothing

-- | 'ReadP' @pure@ continuation (See Note [Read-Int Token Lowering]):
-- the @reads :: String -> [(Int, String)]@ chain passes the 'ReadP'
-- 'Applicative' @pure@ method where the @read@ chain passes
-- @readEither<N>@. The instance dictionary stem takes the same
-- optional all-digit version suffix as 'isVersionedBaseFn' (GHC's
-- specialization census renumbers @$fApplicativeP@ per module); the
-- @_$cpure@ method suffix is fixed, and user code (unit @main@)
-- never carries a @$f...@ dictionary name, so no user function can
-- collide. Anything else from that module (notably 'ReadP' @fmap@-
-- style combinators, which thread a different parser body) falls
-- through to the honest refusal.
isReadPureCont :: AstIdent -> Bool
isReadPureCont ident =
  identEntity ident == BindingEntity
    && identUnit ident == Just "ghc-internal"
    && identModule ident == Just "GHC.Internal.Text.ParserCombinators.ReadP"
    && identNamespace ident == "v"
    && identParent ident == Nothing
    && identOrdinal ident == Nothing
    && isPureMethod (identName ident)
  where
    stem = "$fApplicativeP"
    suffix = "_$cpure"
    isPureMethod name =
      stem `isPrefixOf` name
        && suffix `isSuffixOf` name
        && all isDigit (take (length name - length stem - length suffix)
                             (drop (length stem) name))

-- | '$w$sreadNumber<N>' at the pinned read-'Int' shape (see Note
-- [Read-Int Token Lowering]). The dictionary and continuation are
-- matched by version-tolerant stems ('$fReadInt<N>' in
-- 'GHC.Internal.Read'; 'readEither<N>' in 'GHC.Internal.Text.Read'
-- for the @read@ chain, '$fApplicativeP[N]_$cpure' in
-- 'GHC.Internal.Text.ParserCombinators.ReadP' for the @reads@ chain,
-- see 'isReadPureCont'): GHC numbers these workers per module, so the
-- pinned '@...2@'\/'@...7@' spellings only match some modules; the
-- precision accepts both pipeline-legitimate forms ('isReadMinPrec':
-- the foreign external or its manifest home alias). All three are
-- never evaluated; anything else (notably an 'Integer'\/'Double'
-- worker, which carries a different dictionary stem) falls through
-- to the honest refusal.
readNumberBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
readNumberBuiltin ctx args = case args of
  [AstVar dict, AstVar prec, AstVar cont]
    | isVersionedBaseFn "GHC.Internal.Read" "$fReadInt" dict
    , isReadMinPrec prec
    , ( isVersionedBaseFn "GHC.Internal.Text.Read" "readEither" cont
          || isReadPureCont cont
        ) -> do
        tags <- resolveReadTags ctx
        ensureReadIntCore tags
        inner <- callocLimbs (intConst i64 1)
        innerTag <- fieldAddr inner (objType 0) 0
        _ <- emit (IStore (intConst i64 readTokTag) innerTag Nothing False)
        outer <- callocLimbs (intConst i64 3)
        outerTag <- fieldAddr outer (objType 1) 0
        _ <- emit (IStore (intConst i64 readTokTag) outerTag Nothing False)
        outerWord <- fieldAddr outer (objType 1) 1
        _ <- emit (IStore (intConst i64 0) outerWord Nothing False)
        outerLink <- fieldAddr outer (objType 1) (ptrField 0)
        _ <- emit (IStore inner outerLink Nothing False)
        pure (outer, TyPtr)
  got -> lowerFail
    ("MstgToLlvmBitcode: $w$sreadNumber2 needs the pinned read-Int shape; got args="
      ++ take 2000 (show got))

-- | 'ReadP.run': interpret a token parser over a 'String' (see Note
-- [Read-Int Token Lowering]).
readRunBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
readRunBuiltin ctx args = case args of
  [parserArg, strArg] -> do
    tags <- resolveReadTags ctx
    ensureReadIntCore tags
    parser <- forceHeapArg parserArg
    str <- forceHeapArg strArg
    v <- emitV
      (ICall TailNone CCFast (TyFun TyPtr [TyPtr, TyPtr] False)
        (ValGlobal "mstg.readIntRun") [parser, str] [])
    pure (v, TyPtr)
  _ -> lowerFail
    "MstgToLlvmBitcode: ReadP.run needs a parser and a String"

-- | 'readEither<N>': the general full-consumption filter (see Note
-- [Read-Int Token Lowering]).
readEitherFullBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
readEitherFullBuiltin ctx args = case args of
  [xsArg] -> do
    tags <- resolveReadTags ctx
    ensureReadIntCore tags
    xs <- forceHeapArg xsArg
    v <- emitV
      (ICall TailNone CCFast (TyFun TyPtr [TyPtr] False)
        (ValGlobal "mstg.readEitherFull") [xs] [])
    pure (v, TyPtr)
  _ -> lowerFail
    "MstgToLlvmBitcode: readEither8 needs 1 heap argument"

-- | 'errorWithoutStackTrace': ignore the message (it may name an
-- unmaterializable external CAF) and abort (see Note [Read-Int Token
-- Lowering] and See Note [Diagnostic Bottoms]).
errorNoStackBuiltin :: [AstArg] -> M (LlvmValue, LlvmType)
errorNoStackBuiltin _ = do
  _ <- emit
    (ICall TailNone CCFast (TyFun TyVoid [] False)
      (ValGlobal "mstg.abort") [] [])
  _ <- emit IUnreachable
  cont <- fresh "errns.cont"
  beginBlock cont
  pure (ValConstTy TyPtr ConstUndef, TyPtr)

-- | Force a heap object and dispatch on its 'Integer' tag with
-- explicit blocks (never a trap inside a 'branchVal' arm): 'IS'
-- materializes a 1-limb buffer so every arm yields a uniform
-- @(sign, n, limbs)@ triple. Anything else traps loudly.
-- See Note [Canonical Integer Bignum Lowering].
intDecode :: IntTags -> LlvmValue -> M (LlvmValue, LlvmValue, LlvmValue)
intDecode tags obj = do
  forced <- forceObj obj
  tag <- loadTag forced
  isIS <- emitV (ICmp ICmpEq i64 tag (intConst i64 (itIS tags)))
  isIP <- emitV (ICmp ICmpEq i64 tag (intConst i64 (itIP tags)))
  isIN <- emitV (ICmp ICmpEq i64 tag (intConst i64 (itIN tags)))
  tIS <- fresh "intdec.is"
  tChkIP <- fresh "intdec.chkIP"
  tIP <- fresh "intdec.ip"
  tChkIN <- fresh "intdec.chkIN"
  tIN <- fresh "intdec.in"
  tBad <- fresh "intdec.bad"
  tJoin <- fresh "intdec.join"
  _ <- emit (ICondBr isIS tIS tChkIP)
  beginBlock tChkIP
  _ <- emit (ICondBr isIP tIP tChkIN)
  beginBlock tChkIN
  _ <- emit (ICondBr isIN tIN tBad)
  beginBlock tBad
  trapHere
  -- 'IS': sign from the word, magnitude materialized.
  beginBlock tIS
  w <- loadWord forced 0
  isZero <- emitV (ICmp ICmpEq i64 w (intConst i64 0))
  isPos <- emitV (ICmp ICmpSgt i64 w (intConst i64 0))
  negW <- emitV (IBinop BSub [] i64 (intConst i64 0) w)
  sNonZero <- emitV (ISelect i64 isPos (intConst i64 1) (intConst i64 (-1)))
  sIS <- emitV (ISelect i64 isZero (intConst i64 0) sNonZero)
  magIS <- emitV (ISelect i64 isPos w negW)
  nIS <- emitV (ISelect i64 isZero (intConst i64 0) (intConst i64 1))
  bufIS <- callocMagBuf (intConst i64 1)
  _ <- limbStore bufIS (intConst i64 0) magIS
  eIS <- currentBlock
  _ <- emit (IBr tJoin)
  -- 'IP'/'IN': sign from the tag, limbs from the buffer.
  beginBlock tIP
  bufIP <- loadPtr forced 0
  nIP <- wordLoad bufIP (intConst i64 0)
  eIP <- currentBlock
  _ <- emit (IBr tJoin)
  beginBlock tIN
  bufIN <- loadPtr forced 0
  nIN <- wordLoad bufIN (intConst i64 0)
  eIN <- currentBlock
  _ <- emit (IBr tJoin)
  beginBlock tJoin
  s <- emitV (IPhi i64
    [ (sIS, eIS), (intConst i64 1, eIP), (intConst i64 (-1), eIN) ])
  n <- emitV (IPhi i64 [(nIS, eIS), (nIP, eIP), (nIN, eIN)])
  p <- emitV (IPhi TyPtr [(bufIS, eIS), (bufIP, eIP), (bufIN, eIN)])
  pure (s, n, p)

-- | Allocate an 'IS' object for the 'i64' word (see Note [Canonical
-- Integer Bignum Lowering]).
intBoxIS :: IntTags -> LlvmValue -> M LlvmValue
intBoxIS tags w = do
  (obj, _) <- allocObject (intConst i64 (itIS tags)) [(w, i64)]
  pure obj

-- | Largest 'Int64' magnitude (2^63 - 1) and the largest negative
-- magnitude (2^63): an 'IS' holds @[-2^63, 2^63 - 1]@.
maxIntMag, minNegMag :: Integer
maxIntMag = 9223372036854775807
minNegMag = 9223372036854775808

-- | Normalize and box @(sign, n, limbs)@: strip leading zero limbs,
-- then 'IS' when the value fits and 'IP'\/'IN' otherwise. Zero is
-- always 'IS' @0@. See Note [Canonical Integer Bignum Lowering].
intEncode :: IntTags -> LlvmValue -> LlvmValue -> LlvmValue -> M LlvmValue
intEncode tags s n p = do
  k0 <- emitV (IBinop BSub [] i64 n (intConst i64 1))
  n' <- emitV
    (ICall TailNone CCFast (TyFun i64 [TyPtr, i64] False)
      (ValGlobal "mstg.integerNormN") [p, k0] [])
  isZeroN <- emitV (ICmp ICmpEq i64 n' (intConst i64 0))
  out <- branchVal TyPtr isZeroN
    (do z <- intBoxIS tags (intConst i64 0)
        pure (z, TyPtr))
    (do isSingle <- emitV (ICmp ICmpEq i64 n' (intConst i64 1))
        vSingle <- branchVal TyPtr isSingle
          (do lo <- limbLoad p (intConst i64 0)
              sPos <- emitV (ICmp ICmpSgt i64 s (intConst i64 0))
              fitsPos <- emitV
                (ICmp ICmpUle i64 lo (intConst i64 maxIntMag))
              fitsNeg <- emitV
                (ICmp ICmpUle i64 lo (intConst i64 minNegMag))
              fits <- emitV (ISelect (TyInt 1) sPos fitsPos fitsNeg)
              isFit <- emitV
                (ICmp ICmpNe (TyInt 1) fits
                  (ValConst (ConstInt (TyInt 1) 0)))
              negLo <- emitV (IBinop BSub [] i64 (intConst i64 0) lo)
              val <- emitV (ISelect i64 sPos lo negLo)
              vFit <- branchVal TyPtr isFit
                (do b <- intBoxIS tags val
                    pure (b, TyPtr))
                (do big1 <- encodeBig tags s n' p
                    pure (big1, TyPtr))
              pure (vFit, TyPtr))
          (do big <- encodeBig tags s n' p
              pure (big, TyPtr))
        pure (vSingle, TyPtr))
  pure out

-- | Allocate an 'IP'\/'IN' object for @(sign, n', limbs)@ with
-- @n' >= 1@ normalized limbs (see Note [Canonical Integer Bignum
-- Lowering]).
encodeBig :: IntTags -> LlvmValue -> LlvmValue -> LlvmValue -> M LlvmValue
encodeBig tags s n' p = do
  buf <- callocMagBuf n'
  _ <- emit
    (ICall TailNone CCFast (TyFun TyVoid [TyPtr, TyPtr, i64] False)
      (ValGlobal "mstg.integerCopyDown") [buf, p, n'] [])
  sPos <- emitV (ICmp ICmpSgt i64 s (intConst i64 0))
  tag <- emitV
    (ISelect i64 sPos (intConst i64 (itIP tags)) (intConst i64 (itIN tags)))
  (obj, _) <- allocObject tag [(buf, TyPtr)]
  pure obj

-- | Emit one integer runtime helper with the given signature.
emitIntHelper :: String -> LlvmType -> [(LlvmType, [LlvmAttr])] -> M () -> M ()
emitIntHelper name ret params body = do
  ((), blocks, _) <- withFuncBody (name ++ ".entry") [] body
  checkBlocks blocks
  addFunc (mkFunc name LInternal CCFast ret params [] [] blocks)

-- | @mstg.integerNormN(p, k) -> i64@: number of significant limbs
-- scanning down from @k@ (see Note [Canonical Integer Bignum
-- Lowering]). @k < 0@ yields 0 without touching memory.
emitIntegerNormN :: M ()
emitIntegerNormN = emitIntHelper "mstg.integerNormN" i64 [(TyPtr, []), (i64, [])] $ do
  let p = ValArg 0
      k = ValArg 1
      sig = TyFun i64 [TyPtr, i64] False
      call k' = emitV (ICall TailNone CCFast sig (ValGlobal "mstg.integerNormN") [p, k'] [])
  neg <- emitV (ICmp ICmpSlt i64 k (intConst i64 0))
  out <- branchVal i64 neg
    (pure (intConst i64 0, i64))
    (do v <- limbLoad p k
        nz <- emitV (ICmp ICmpNe i64 v (intConst i64 0))
        branchValP i64 nz
          (do k1 <- emitV (IBinop BAdd [] i64 k (intConst i64 1))
              pure (k1, i64))
          (do k1 <- emitV (IBinop BSub [] i64 k (intConst i64 1))
              r <- call k1
              pure (r, i64)))
  _ <- emit (IRet (Just (i64, out)))
  pure ()

-- | @mstg.integerCopyDown(dst, src, k)@: copy limbs @0..k-1@
-- (See Note [Canonical Integer Bignum Lowering]).
emitIntegerCopyDown :: M ()
emitIntegerCopyDown =
  emitIntHelper "mstg.integerCopyDown" TyVoid [(TyPtr, []), (TyPtr, []), (i64, [])] $ do
    let dst = ValArg 0
        src = ValArg 1
        k = ValArg 2
        sig = TyFun TyVoid [TyPtr, TyPtr, i64] False
    tDone <- fresh "copy.done"
    tStep <- fresh "copy.step"
    done <- emitV (ICmp ICmpEq i64 k (intConst i64 0))
    _ <- emit (ICondBr done tDone tStep)
    beginBlock tStep
    k1 <- emitV (IBinop BSub [] i64 k (intConst i64 1))
    v <- limbLoad src k1
    _ <- limbStore dst k1 v
    _ <- emit (ICall TailNone CCFast sig (ValGlobal "mstg.integerCopyDown") [dst, src, k1] [])
    _ <- emit (IBr tDone)
    beginBlock tDone
    _ <- emit (IRet Nothing)
    pure ()

-- | @mstg.integerCmpMag(nA, pA, nB, pB) -> i64@: signed comparison of
-- magnitudes, leading-zero tolerant (see Note [Canonical Integer
-- Bignum Lowering]).
emitIntegerCmpMag :: M ()
emitIntegerCmpMag =
  emitIntHelper "mstg.integerCmpMag" i64 [(i64, []), (TyPtr, []), (i64, []), (TyPtr, [])] $ do
    let nA = ValArg 0
        pA = ValArg 1
        nB = ValArg 2
        pB = ValArg 3
        normSig = TyFun i64 [TyPtr, i64] False
        norm p n = do
          k0 <- emitV (IBinop BSub [] i64 n (intConst i64 1))
          emitV (ICall TailNone CCFast normSig (ValGlobal "mstg.integerNormN") [p, k0] [])
        scanSig = TyFun i64 [TyPtr, TyPtr, i64] False
        scan a b kk = emitV
          (ICall TailNone CCFast scanSig (ValGlobal "mstg.integerCmpScan") [a, b, kk] [])
    nA' <- norm pA nA
    nB' <- norm pB nB
    lenGt <- emitV (ICmp ICmpSgt i64 nA' nB')
    lenLt <- emitV (ICmp ICmpSlt i64 nA' nB')
    out <- branchVal i64 lenGt
      (pure (intConst i64 1, i64))
      (branchValP i64 lenLt
        (pure (intConst i64 (-1), i64))
        (do k0 <- emitV (IBinop BSub [] i64 nA' (intConst i64 1))
            r <- scan pA pB k0
            pure (r, i64)))
    _ <- emit (IRet (Just (i64, out)))
    pure ()

-- | @mstg.integerCmpScan(pA, pB, k) -> i64@: top-down limb scan of
-- equal-length magnitudes (see Note [Canonical Integer Bignum
-- Lowering]).
emitIntegerCmpScan :: M ()
emitIntegerCmpScan =
  emitIntHelper "mstg.integerCmpScan" i64 [(TyPtr, []), (TyPtr, []), (i64, [])] $ do
    let pA = ValArg 0
        pB = ValArg 1
        k = ValArg 2
        sig = TyFun i64 [TyPtr, TyPtr, i64] False
        call k' = emitV (ICall TailNone CCFast sig (ValGlobal "mstg.integerCmpScan") [pA, pB, k'] [])
    neg <- emitV (ICmp ICmpSlt i64 k (intConst i64 0))
    out <- branchVal i64 neg
      (pure (intConst i64 0, i64))
      (do av <- limbLoad pA k
          bv <- limbLoad pB k
          ne <- emitV (ICmp ICmpNe i64 av bv)
          gt <- emitV (ICmp ICmpUgt i64 av bv)
          neVal <- emitV (ISelect i64 gt (intConst i64 1) (intConst i64 (-1)))
          branchValP i64 ne
            (pure (neVal, i64))
            (do k1 <- emitV (IBinop BSub [] i64 k (intConst i64 1))
                r <- call k1
                pure (r, i64)))
    _ <- emit (IRet (Just (i64, out)))
    pure ()

-- | @mstg.integerDivMag(q, qn, r, rn, a, bPad, shift)@: one binary
-- restoring-division bit step, recursing down to @-1@ (see Note
-- [Canonical Integer Bignum Lowering]). @bPad@ holds the divisor in
-- @rn@ limbs; @shift@ starts at @64*nA - 1@ (top-aligned over the
-- dividend) so every examined dividend bit is visited, while the
-- quotient write is guarded by @qn@: early steps only feed the
-- remainder, keeping every quotient index in range by construction.
emitIntegerDivMag :: M ()
emitIntegerDivMag =
  emitIntHelper "mstg.integerDivMag" TyVoid
    [(TyPtr, []), (i64, []), (TyPtr, []), (i64, []), (TyPtr, []), (TyPtr, []), (i64, [])] $ do
    let q = ValArg 0
        qn = ValArg 1
        r = ValArg 2
        rn = ValArg 3
        a = ValArg 4
        bPad = ValArg 5
        shift = ValArg 6
        shlSig = TyFun i64 [TyPtr, TyPtr, i64, i64, i64] False
        cmpSig = TyFun i64 [i64, TyPtr, i64, TyPtr] False
        subSig = TyFun i64 [TyPtr, TyPtr, TyPtr, i64, i64, i64] False
        selfSig = TyFun TyVoid [TyPtr, i64, TyPtr, i64, TyPtr, TyPtr, i64] False
    neg <- emitV (ICmp ICmpSlt i64 shift (intConst i64 0))
    tNeg <- fresh "divmag.neg"
    tStep <- fresh "divmag.step"
    _ <- emit (ICondBr neg tNeg tStep)
    beginBlock tStep
    li <- emitV (IBinop BLShr [] i64 shift (intConst i64 6))
    bi <- emitV (IBinop BAnd [] i64 shift (intConst i64 63))
    abit0 <- limbLoad a li
    abit1 <- emitV (IBinop BLShr [] i64 abit0 bi)
    abit <- emitV (IBinop BAnd [] i64 abit1 (intConst i64 1))
    _ <- emitV
      (ICall TailNone CCFast shlSig (ValGlobal "mstg.integerShl1")
        [r, r, rn, intConst i64 0, intConst i64 0] [])
    r0 <- limbLoad r (intConst i64 0)
    r0' <- emitV (IBinop BOr [] i64 r0 abit)
    _ <- limbStore r (intConst i64 0) r0'
    c <- emitV
      (ICall TailNone CCFast cmpSig (ValGlobal "mstg.integerCmpMag") [rn, r, rn, bPad] [])
    ge <- emitV (ICmp ICmpSge i64 c (intConst i64 0))
    tSub <- fresh "divmag.sub"
    tNext <- fresh "divmag.next"
    tRec <- fresh "divmag.rec"
    _ <- emit (ICondBr ge tSub tNext)
    beginBlock tSub
    _ <- emitV
      (ICall TailNone CCFast subSig (ValGlobal "mstg.integerSubMag")
        [r, r, bPad, rn, intConst i64 0, intConst i64 0] [])
    -- The restoring loop is top-aligned over the dividend's 'nA'
    -- limbs, so early steps (limb index at or above the 'qn1'-limb
    -- quotient) only feed the remainder: guard the quotient write
    -- with the threaded 'qn' bound instead of writing out of range.
    inQ <- emitV (ICmp ICmpUlt i64 li qn)
    tQ <- fresh "divmag.q"
    tNoQ <- fresh "divmag.noq"
    _ <- emit (ICondBr inQ tQ tNoQ)
    beginBlock tQ
    one <- emitV (IBinop BShl [] i64 (intConst i64 1) bi)
    ql <- limbLoad q li
    ql' <- emitV (IBinop BOr [] i64 ql one)
    _ <- limbStore q li ql'
    _ <- emit (IBr tNoQ)
    beginBlock tNoQ
    _ <- emit (IBr tRec)
    beginBlock tNext
    _ <- emit (IBr tRec)
    beginBlock tRec
    shift1 <- emitV (IBinop BSub [] i64 shift (intConst i64 1))
    _ <- emit
      (ICall TailNone CCFast selfSig (ValGlobal "mstg.integerDivMag")
        [q, qn, r, rn, a, bPad, shift1] [])
    _ <- emit (IBr tNeg)
    beginBlock tNeg
    _ <- emit (IRet Nothing)
    pure ()

-- | Shared @Div@\/@Mod@\/@DivMod@\/@QuotRem@ core with a floor flag
-- (See Note [Canonical Integer Bignum Lowering]).
emitIntegerDivModQR :: IntTags -> M ()
emitIntegerDivModQR tags =
  emitIntHelper "mstg.integerDivModQR" (TyStruct False [TyPtr, TyPtr])
    [(TyPtr, []), (TyPtr, []), (TyInt 1, [])] $ do
    let aObj = ValArg 0
        bObj = ValArg 1
        floorF = ValArg 2
        qrTy = TyStruct False [TyPtr, TyPtr]
    (sA, nA, pA) <- intDecode tags aObj
    (sB, nB, _pB) <- intDecode tags bObj
    bZero <- emitV (ICmp ICmpEq i64 nB (intConst i64 0))
    tBad <- fresh "divqr.bad"
    tOk <- fresh "divqr.ok"
    _ <- emit (ICondBr bZero tBad tOk)
    beginBlock tBad
    trapHere
    beginBlock tOk
    aZero <- emitV (ICmp ICmpEq i64 nA (intConst i64 0))
    out <- branchVal qrTy aZero
      (do z <- intBoxIS tags (intConst i64 0)
          buildStruct [TyPtr, TyPtr] [(z, TyPtr), (z, TyPtr)])
      (do c <- emitV
            (ICall TailNone CCFast (TyFun i64 [i64, TyPtr, i64, TyPtr] False)
              (ValGlobal "mstg.integerCmpMag") [nA, pA, nB, _pB] [])
          aLtB <- emitV (ICmp ICmpSlt i64 c (intConst i64 0))
          branchValP qrTy aLtB
            (do z <- intBoxIS tags (intConst i64 0)
                ra <- intEncode tags sA nA pA
                -- @|a| < |b|@: truncation is @(0, a)@, but a floored
                -- division with differing signs rounds the nonzero
                -- quotient down to @-1@ with remainder @a + b@ (the
                -- zero dividend takes the 'aZero' arm above, so both
                -- operands are nonzero here and @|a + b| < |b|@
                -- keeps the divisor's sign).
                sNeL <- emitV (ICmp ICmpNe i64 sA sB)
                wantFloorL <- emitV
                  (ICmp ICmpNe i1 floorF
                    (ValConst (ConstInt (TyInt 1) 0)))
                adjustL <- emitV (IBinop BAnd [] i1 sNeL wantFloorL)
                branchValP qrTy adjustL
                  (do oneBuf <- callocMagBuf (intConst i64 1)
                      _ <- limbStore oneBuf (intConst i64 0)
                        (intConst i64 1)
                      qm1 <- intEncode tags (intConst i64 (-1))
                        (intConst i64 1) oneBuf
                      r2 <- emitV
                        (ICall TailNone CCFast
                          (TyFun TyPtr [TyPtr, TyPtr] False)
                          (ValGlobal "mstg.integerAdd")
                          [aObj, bObj] [])
                      buildStruct [TyPtr, TyPtr] [(qm1, TyPtr), (r2, TyPtr)])
                  (buildStruct [TyPtr, TyPtr] [(z, TyPtr), (ra, TyPtr)]))
            (computeQR tags sA nA pA sB nB _pB floorF))
    _ <- emit (IRet (Just (qrTy, out)))
    pure ()

-- | Quotient\/remainder magnitudes plus sign logic (see Note
-- [Canonical Integer Bignum Lowering]).
computeQR :: IntTags -> LlvmValue -> LlvmValue -> LlvmValue -> LlvmValue
  -> LlvmValue -> LlvmValue -> LlvmValue -> M (LlvmValue, LlvmType)
computeQR tags sA nA pA sB nB pB floorF = do
  let qrTy = TyStruct False [TyPtr, TyPtr]
  qn0 <- emitV (IBinop BSub [] i64 nA nB)
  qn1 <- emitV (IBinop BAdd [] i64 qn0 (intConst i64 1))
  rn <- emitV (IBinop BAdd [] i64 nB (intConst i64 1))
  q <- callocMagBuf qn1
  r <- callocMagBuf rn
  bPad <- callocMagBuf rn
  _ <- emit
    (ICall TailNone CCFast (TyFun TyVoid [TyPtr, TyPtr, i64] False)
      (ValGlobal "mstg.integerCopyDown") [bPad, pB, nB] [])
  t64 <- emitV (IBinop BMul [] i64 nA (intConst i64 64))
  shift0 <- emitV (IBinop BSub [] i64 t64 (intConst i64 1))
  _ <- emit
    (ICall TailNone CCFast
      (TyFun TyVoid [TyPtr, i64, TyPtr, i64, TyPtr, TyPtr, i64] False)
      (ValGlobal "mstg.integerDivMag") [q, qn1, r, rn, pA, bPad, shift0] [])
  sEq <- emitV (ICmp ICmpEq i64 sA sB)
  sq <- emitV (ISelect i64 sEq (intConst i64 1) (intConst i64 (-1)))
  qq <- intEncode tags sq qn1 q
  rr <- intEncode tags sA rn r
  rrK0 <- emitV (IBinop BSub [] i64 rn (intConst i64 1))
  rrN <- emitV
    (ICall TailNone CCFast (TyFun i64 [TyPtr, i64] False)
      (ValGlobal "mstg.integerNormN") [r, rrK0] [])
  rrNonZero <- emitV (ICmp ICmpNe i64 rrN (intConst i64 0))
  sNe <- emitV (ICmp ICmpNe i64 sA sB)
  needAdj0 <- emitV (IBinop BAnd [] i1 rrNonZero sNe)
  wantFloor <- emitV (ICmp ICmpNe i1 floorF (ValConst (ConstInt (TyInt 1) 0)))
  adjust <- emitV (IBinop BAnd [] i1 needAdj0 wantFloor)
  vAdj <- branchVal qrTy adjust
    (do one <- callocMagBuf (intConst i64 1)
        _ <- limbStore one (intConst i64 0) (intConst i64 1)
        onePad <- callocMagBuf qn1
        _ <- emit
          (ICall TailNone CCFast (TyFun TyVoid [TyPtr, TyPtr, i64] False)
            (ValGlobal "mstg.integerCopyDown") [onePad, one, intConst i64 1] [])
        qn2 <- emitV (IBinop BAdd [] i64 qn1 (intConst i64 1))
        need <- callocMagBuf qn2
        qCarry <- emitV
          (ICall TailNone CCFast
            (TyFun i64 [TyPtr, TyPtr, TyPtr, i64, i64, i64] False)
            (ValGlobal "mstg.integerAddMag") [need, q, onePad, qn1, intConst i64 0, intConst i64 0] [])
        -- The floor-adjust increment can carry out of the 'qn1'-limb
        -- quotient (the spare limb is allocated for exactly that).
        _ <- limbStore need qn1 qCarry
        -- The floor quotient keeps the truncated quotient's sign:
        -- the adjust path only fires when the operand signs differ
        -- (so 'sq' is -1) with a nonzero truncated remainder, and
        -- @need@ is one past the truncated magnitude, hence the
        -- floored quotient is @sq * need@, never its negation
        -- (the old negation gave @divMod (-253) 56 = (5, 27)@
        -- instead of @(-5, 27)@).
        q2 <- intEncode tags sq qn2 need
        sub <- callocMagBuf nB
        _ <- emitV
          (ICall TailNone CCFast
            (TyFun i64 [TyPtr, TyPtr, TyPtr, i64, i64, i64] False)
            (ValGlobal "mstg.integerSubMag") [sub, pB, r, nB, intConst i64 0, intConst i64 0] [])
        r2 <- intEncode tags sB nB sub
        buildStruct [TyPtr, TyPtr] [(q2, TyPtr), (r2, TyPtr)])
    (buildStruct [TyPtr, TyPtr] [(qq, TyPtr), (rr, TyPtr)])
  pure (vAdj, qrTy)

-- | Shared addition body over decoded triples (see Note [Canonical
-- Integer Bignum Lowering]).
emitIntegerAddBody :: IntTags -> LlvmValue -> LlvmValue -> LlvmValue
  -> LlvmValue -> LlvmValue -> LlvmValue -> M LlvmValue
emitIntegerAddBody tags sA nA pA sB nB pB = do
  aZero <- emitV (ICmp ICmpEq i64 sA (intConst i64 0))
  bZero <- emitV (ICmp ICmpEq i64 sB (intConst i64 0))
  out <- branchVal TyPtr aZero
    (do v <- intEncode tags sB nB pB
        pure (v, TyPtr))
    (branchValP TyPtr bZero
      (do v <- intEncode tags sA nA pA
          pure (v, TyPtr))
      (do sEq <- emitV (ICmp ICmpEq i64 sA sB)
          branchValP TyPtr sEq
            (do nGt <- emitV (ICmp ICmpUgt i64 nA nB)
                mx <- emitV (ISelect i64 nGt nA nB)
                mx1 <- emitV (IBinop BAdd [] i64 mx (intConst i64 1))
                padA <- callocMagBuf mx
                _ <- emit
                  (ICall TailNone CCFast (TyFun TyVoid [TyPtr, TyPtr, i64] False)
                    (ValGlobal "mstg.integerCopyDown") [padA, pA, nA] [])
                padB <- callocMagBuf mx
                _ <- emit
                  (ICall TailNone CCFast (TyFun TyVoid [TyPtr, TyPtr, i64] False)
                    (ValGlobal "mstg.integerCopyDown") [padB, pB, nB] [])
                dst <- callocMagBuf mx1
                carryOut <- emitV
                  (ICall TailNone CCFast
                    (TyFun i64 [TyPtr, TyPtr, TyPtr, i64, i64, i64] False)
                    (ValGlobal "mstg.integerAddMag")
                    [dst, padA, padB, mx, intConst i64 0, intConst i64 0] [])
                -- The top limb holds the final carry out: without it
                -- a carry out of the widest limb is silently dropped
                -- (e.g. @2^64 - 1 + 1@ normalizes to @0@).
                _ <- limbStore dst mx carryOut
                v <- intEncode tags sA mx1 dst
                pure (v, TyPtr))
            (do c <- emitV
                  (ICall TailNone CCFast (TyFun i64 [i64, TyPtr, i64, TyPtr] False)
                    (ValGlobal "mstg.integerCmpMag") [nA, pA, nB, pB] [])
                cZero <- emitV (ICmp ICmpEq i64 c (intConst i64 0))
                branchValP TyPtr cZero
                  (do z <- intBoxIS tags (intConst i64 0)
                      pure (z, TyPtr))
                  (do cPos <- emitV (ICmp ICmpSgt i64 c (intConst i64 0))
                      branchValP TyPtr cPos
                        (do v <- emitIntegerSubPadded tags sA nA pA sB nB pB
                            pure (v, TyPtr))
                        (do v <- emitIntegerSubPadded tags sB nB pB sA nA pA
                            pure (v, TyPtr))))))
  pure out

-- | Subtract magnitudes of possibly different lengths by padding the
-- shorter operand (a plain copy when already equal; see Note [Canonical
-- Integer Bignum Lowering]). Requires @|big| >= |small|@.
emitIntegerSubPadded :: IntTags -> LlvmValue -> LlvmValue -> LlvmValue
  -> LlvmValue -> LlvmValue -> LlvmValue -> M LlvmValue
emitIntegerSubPadded tags sBig nBig pBig _sSmall nSmall pSmall = do
  padS <- callocMagBuf nBig
  _ <- emit
    (ICall TailNone CCFast (TyFun TyVoid [TyPtr, TyPtr, i64] False)
      (ValGlobal "mstg.integerCopyDown") [padS, pSmall, nSmall] [])
  dst <- callocMagBuf nBig
  _ <- emitV
    (ICall TailNone CCFast
      (TyFun i64 [TyPtr, TyPtr, TyPtr, i64, i64, i64] False)
      (ValGlobal "mstg.integerSubMag")
      [dst, pBig, padS, nBig, intConst i64 0, intConst i64 0] [])
  intEncode tags sBig nBig dst

-- | Public op wrapper: decode both operands, run the body, box.
emitIntegerBinOp :: IntTags -> String
  -> (LlvmValue -> LlvmValue -> LlvmValue -> LlvmValue -> LlvmValue
      -> LlvmValue -> M LlvmValue)
  -> M ()
emitIntegerBinOp tags name body =
  emitIntHelper name TyPtr [(TyPtr, []), (TyPtr, [])] $ do
    (sA, nA, pA) <- intDecode tags (ValArg 0)
    (sB, nB, pB) <- intDecode tags (ValArg 1)
    out <- body sA nA pA sB nB pB
    _ <- emit (IRet (Just (TyPtr, out)))
    pure ()

-- | @mstg.integerAdd@\/@Sub@ (see Note [Canonical Integer Bignum
-- Lowering]).
emitIntegerAdd, emitIntegerSub :: IntTags -> M ()
emitIntegerAdd tags = emitIntegerBinOp tags "mstg.integerAdd"
  (emitIntegerAddBody tags)
emitIntegerSub tags = emitIntegerBinOp tags "mstg.integerSub"
  (\ sA nA pA sB nB pB -> do
    sBNeg <- emitV (IBinop BSub [] i64 (intConst i64 0) sB)
    emitIntegerAddBody tags sA nA pA sBNeg nB pB)

-- | @mstg.integerMul@ (See Note [Canonical Integer Bignum Lowering]).
emitIntegerMul :: IntTags -> M ()
emitIntegerMul tags = emitIntegerBinOp tags "mstg.integerMul"
  (\ sA nA pA sB nB pB -> do
    aZero <- emitV (ICmp ICmpEq i64 sA (intConst i64 0))
    bZero <- emitV (ICmp ICmpEq i64 sB (intConst i64 0))
    eitherZero <- emitV (IBinop BOr [] i1 aZero bZero)
    out <- branchVal TyPtr eitherZero
      (do z <- intBoxIS tags (intConst i64 0)
          pure (z, TyPtr))
      (do magN <- emitV (IBinop BAdd [] i64 nA nB)
          dst <- callocMagBuf magN
          _ <- emit
            (ICall TailNone CCFast
              (TyFun TyVoid [TyPtr, TyPtr, i64, TyPtr, i64] False)
              (ValGlobal "mstg.integerMulMag") [dst, pA, nA, pB, nB] [])
          sEq <- emitV (ICmp ICmpEq i64 sA sB)
          sq <- emitV (ISelect i64 sEq (intConst i64 1) (intConst i64 (-1)))
          v <- intEncode tags sq magN dst
          pure (v, TyPtr))
    pure out)

-- | @mstg.integerAbs@\/@mstg.integerNegate@ (see Note [Canonical
-- Integer Bignum Lowering]).
emitIntegerAbs, emitIntegerNegate :: IntTags -> M ()
emitIntegerAbs tags =
  emitIntHelper "mstg.integerAbs" TyPtr [(TyPtr, [])] $ do
    (s, n, p) <- intDecode tags (ValArg 0)
    neg <- emitV (ICmp ICmpSlt i64 s (intConst i64 0))
    sAbs <- emitV (IBinop BSub [] i64 (intConst i64 0) s)
    s' <- emitV (ISelect i64 neg sAbs s)
    out <- intEncode tags s' n p
    _ <- emit (IRet (Just (TyPtr, out)))
    pure ()
emitIntegerNegate tags =
  emitIntHelper "mstg.integerNegate" TyPtr [(TyPtr, [])] $ do
    (s, n, p) <- intDecode tags (ValArg 0)
    sNeg <- emitV (IBinop BSub [] i64 (intConst i64 0) s)
    out <- intEncode tags sNeg n p
    _ <- emit (IRet (Just (TyPtr, out)))
    pure ()

-- | @mstg.integerCmp -> i64@: signed comparison (see Note [Canonical
-- Integer Bignum Lowering]).
emitIntegerCmpOp :: IntTags -> M ()
emitIntegerCmpOp tags =
  emitIntHelper "mstg.integerCmp" i64 [(TyPtr, []), (TyPtr, [])] $ do
    (sA, nA, pA) <- intDecode tags (ValArg 0)
    (sB, nB, pB) <- intDecode tags (ValArg 1)
    sNe <- emitV (ICmp ICmpNe i64 sA sB)
    out <- branchVal i64 sNe
      (do gt <- emitV (ICmp ICmpSgt i64 sA sB)
          v <- emitV (ISelect i64 gt (intConst i64 1) (intConst i64 (-1)))
          pure (v, i64))
      (do aZero <- emitV (ICmp ICmpEq i64 sA (intConst i64 0))
          branchValP i64 aZero
            (pure (intConst i64 0, i64))
            (do c <- emitV
                  (ICall TailNone CCFast (TyFun i64 [i64, TyPtr, i64, TyPtr] False)
                    (ValGlobal "mstg.integerCmpMag") [nA, pA, nB, pB] [])
                sPos <- emitV (ICmp ICmpSgt i64 sA (intConst i64 0))
                negC <- emitV (IBinop BSub [] i64 (intConst i64 0) c)
                v <- emitV (ISelect i64 sPos c negC)
                pure (v, i64)))
    _ <- emit (IRet (Just (i64, out)))
    pure ()

-- | @mstg.integerToInt -> i64@: low 64 bits, wrapping (see Note
-- [Canonical Integer Bignum Lowering]).
emitIntegerToIntOp :: IntTags -> M ()
emitIntegerToIntOp tags =
  emitIntHelper "mstg.integerToInt" i64 [(TyPtr, [])] $ do
    (s, n, p) <- intDecode tags (ValArg 0)
    isZero <- emitV (ICmp ICmpEq i64 n (intConst i64 0))
    out <- branchVal i64 isZero
      (pure (intConst i64 0, i64))
      (do lo <- limbLoad p (intConst i64 0)
          sPos <- emitV (ICmp ICmpSgt i64 s (intConst i64 0))
          negLo <- emitV (IBinop BSub [] i64 (intConst i64 0) lo)
          v <- emitV (ISelect i64 sPos lo negLo)
          pure (v, i64))
    _ <- emit (IRet (Just (i64, out)))
    pure ()

-- | @mstg.integerPow(base, exp)@: exponentiation by squaring; negative
-- exponents trap (See Note [Canonical Integer Bignum Lowering]).
emitIntegerPowOp :: IntTags -> M ()
emitIntegerPowOp tags =
  emitIntHelper "mstg.integerPow" TyPtr [(TyPtr, []), (i64, [])] $ do
    let base = ValArg 0
        e = ValArg 1
    neg <- emitV (ICmp ICmpSlt i64 e (intConst i64 0))
    tBad <- fresh "pow.bad"
    tOk <- fresh "pow.ok"
    _ <- emit (ICondBr neg tBad tOk)
    beginBlock tBad
    trapHere
    beginBlock tOk
    one <- intBoxIS tags (intConst i64 1)
    out <- emitV
      (ICall TailNone CCFast (TyFun TyPtr [TyPtr, TyPtr, i64] False)
        (ValGlobal "mstg.integerPowLoop") [one, base, e] [])
    _ <- emit (IRet (Just (TyPtr, out)))
    pure ()

-- | Power loop: @loop(r, b, e) = e == 0 ? r : loop(e`&`1 ? r*b : r,
-- b*b, e>>1)@ (See Note [Canonical Integer Bignum Lowering]).
emitIntegerPowLoop :: M ()
emitIntegerPowLoop =
  emitIntHelper "mstg.integerPowLoop" TyPtr [(TyPtr, []), (TyPtr, []), (i64, [])] $ do
    let r = ValArg 0
        b = ValArg 1
        e = ValArg 2
        mulSig = TyFun TyPtr [TyPtr, TyPtr] False
        loopSig = TyFun TyPtr [TyPtr, TyPtr, i64] False
        mul x y = emitV (ICall TailNone CCFast mulSig (ValGlobal "mstg.integerMul") [x, y] [])
    done <- emitV (ICmp ICmpEq i64 e (intConst i64 0))
    out <- branchVal TyPtr done
      (pure (r, TyPtr))
      (do bit <- emitV (IBinop BAnd [] i64 e (intConst i64 1))
          isOdd <- emitV (ICmp ICmpNe i64 bit (intConst i64 0))
          b2 <- mul b b
          r2 <- branchVal TyPtr isOdd
            (do m <- mul r b
                pure (m, TyPtr))
            (pure (r, TyPtr))
          e2 <- emitV (IBinop BLShr [] i64 e (intConst i64 1))
          v <- emitV (ICall TailNone CCFast loopSig (ValGlobal "mstg.integerPowLoop") [r2, b2, e2] [])
          pure (v, TyPtr))
    _ <- emit (IRet (Just (TyPtr, out)))
    pure ()

-- | @mstg.wordPow(base, exp)@: exponentiation by squaring over
-- wrapping machine words; negative exponents trap (see Note [Word
-- Power Worker]).
emitWordPowOp :: M ()
emitWordPowOp =
  emitIntHelper "mstg.wordPow" i64 [(i64, []), (i64, [])] $ do
    let base = ValArg 0
        e = ValArg 1
    neg <- emitV (ICmp ICmpSlt i64 e (intConst i64 0))
    tBad <- fresh "wpow.bad"
    tOk <- fresh "wpow.ok"
    _ <- emit (ICondBr neg tBad tOk)
    beginBlock tBad
    trapHere
    beginBlock tOk
    out <- emitV
      (ICall TailNone CCFast (TyFun i64 [i64, i64, i64] False)
        (ValGlobal "mstg.wordPowLoop")
        [intConst i64 1, base, e] [])
    _ <- emit (IRet (Just (i64, out)))
    pure ()

-- | Word power loop: @loop(r, b, e) = e == 0 ? r : loop(e`&`1 ? r*b
-- : r, b*b, e>>1)@ with wrapping 'mul' (see Note [Word Power
-- Worker]).
emitWordPowLoop :: M ()
emitWordPowLoop =
  emitIntHelper "mstg.wordPowLoop" i64 [(i64, []), (i64, []), (i64, [])] $ do
    let r = ValArg 0
        b = ValArg 1
        e = ValArg 2
    done <- emitV (ICmp ICmpEq i64 e (intConst i64 0))
    baseB <- fresh "wpow.base"
    recB <- fresh "wpow.rec"
    _ <- emit (ICondBr done baseB recB)
    beginBlock baseB
    _ <- emit (IRet (Just (i64, r)))
    pure ()
    beginBlock recB
    bit <- emitV (IBinop BAnd [] i64 e (intConst i64 1))
    isOdd <- emitV (ICmp ICmpNe i64 bit (intConst i64 0))
    b2 <- emitV (IBinop BMul [] i64 b b)
    r2 <- branchVal i64 isOdd
      (do m <- emitV (IBinop BMul [] i64 r b)
          pure (m, i64))
      (pure (r, i64))
    e2 <- emitV (IBinop BLShr [] i64 e (intConst i64 1))
    -- See Note [W278 Direct Fastcc Workers] in 'MstgToLlvm': the
    -- recursive arithmetic loop is an unboxed direct static worker,
    -- so its tail jump is a @musttail@ @fastcc@ call to its own
    -- static label with no closure allocation.
    baseTmp <- M $ \st -> Right (stNext st, st)
    case wordPowLoopTailSeq r2 b2 e2 baseTmp of
      Left err -> lowerFail err
      Right insts -> mapM_ emit insts

-- Note [W289 WordPowLoop Fastcc Tail Sequence]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The SSA tail jump of @mstg.wordPowLoop@, named as a pure
-- function so its shape is testable without driving the whole
-- JSTG lowering: 'lowerDirectWorkerSeq' over the loop's own
-- static label with the uniform @fastcc@ pair (caller and callee
-- both @fastcc@, exact prototype, no variadic lane, tail
-- position, no caller-stack spill) and the caller return lane
-- @i64@. The emitted pair is the @musttail@ @fastcc@ call to
-- @mstg.wordPowLoop@ followed by its carrying @ret@ (See Note
-- [W289 Musttail Void and Ret-Type Discipline] in 'MstgToLlvm'
-- for the terminator lane rule, and 'BitcodeLinter' for the
-- lint-side mirror). Extracting the site\/spec construction from
-- 'emitWordPowLoop' changes no emitted instruction.
wordPowLoopTailSeq :: LlvmValue -> LlvmValue -> LlvmValue -> Int -> Either String [LlvmInst]
wordPowLoopTailSeq r2 b2 e2 resultTmp =
  lowerDirectWorkerSeq wordPowLoopTailSite wordPowLoopSpec
    (ValGlobal "mstg.wordPowLoop") [r2, b2, e2] resultTmp
  where
    wordPowLoopTailSite :: TailSite
    wordPowLoopTailSite = TailSite True False CCFast CCFast True False i64
    wordPowLoopSpec :: DirectWorkerSpec
    wordPowLoopSpec = DirectWorkerSpec "mstg.wordPowLoop" i64 [i64, i64, i64]

-- | Emit the word power core once per document (see 'ensureHelper'):
-- the key is a function the group always defines.
emitWordPowHelpers :: M ()
emitWordPowHelpers = do
  emitWordPowOp
  emitWordPowLoop

-- | Emit the whole integer core (see 'ensureIntegerCore').
emitIntegerHelpers :: IntTags -> M ()
emitIntegerHelpers tags = do
  emitIntegerNormN
  emitIntegerCopyDown
  emitIntegerCmpMag
  emitIntegerCmpScan
  emitIntegerAddMag
  emitIntegerSubMag
  emitIntegerMulMag
  emitIntegerMulOuter
  emitIntegerMulInner
  emitIntegerMulProp
  emitIntegerShl1
  emitIntegerDivMag
  emitIntegerAdd tags
  emitIntegerSub tags
  emitIntegerMul tags
  emitIntegerDivModQR tags
  emitIntegerAbs tags
  emitIntegerNegate tags
  emitIntegerCmpOp tags
  emitIntegerToIntOp tags
  emitIntegerPowOp tags
  emitIntegerPowLoop
  emitIntegerGcd tags
  emitIntegerBitwiseLoop
  emitIntegerNegateBuf
  emitIntegerBitwise tags
  emitRatioReduce tags
  emitRatioPercent tags
  emitRatioPlus

-- | @mstg.integerGcd(a, b) -> Integer@: the non-negative greatest
-- common divisor via Euclid's loop on the truncating remainder (See Note [Canonical Integer Bignum Lowering]). Magnitudes shrink every
-- step, so the self-recursion terminates; @gcd 0 0 = 0@ exactly like
-- the pinned oracle (no trap). The result is always non-negative
-- (zero encodes as 'IS' @0@ through 'intEncode').
emitIntegerGcd :: IntTags -> M ()
emitIntegerGcd tags =
  emitIntHelper "mstg.integerGcd" TyPtr [(TyPtr, []), (TyPtr, [])] $ do
    let qrTy = TyStruct False [TyPtr, TyPtr]
        qrSig = TyFun qrTy [TyPtr, TyPtr, TyInt 1] False
        selfSig = TyFun TyPtr [TyPtr, TyPtr] False
        truncFlag = ValConst (ConstInt (TyInt 1) 0)
        a = ValArg 0
        b = ValArg 1
    (sA, nA, pA) <- intDecode tags a
    (_sB, nB, _pB) <- intDecode tags b
    bZero <- emitV (ICmp ICmpEq i64 nB (intConst i64 0))
    out <- branchVal TyPtr bZero
      (do neg <- emitV (ICmp ICmpSlt i64 sA (intConst i64 0))
          sAbs <- emitV (ISelect i64 neg (intConst i64 1) sA)
          v <- intEncode tags sAbs nA pA
          pure (v, TyPtr))
      (do both <- emitV
            (ICall TailNone CCFast qrSig
              (ValGlobal "mstg.integerDivModQR") [a, b, truncFlag] [])
          (r, _) <- extractComponent both qrTy 1
          v <- emitV
            (ICall TailNone CCFast selfSig (ValGlobal "mstg.integerGcd") [b, r] [])
          pure (v, TyPtr))
    _ <- emit (IRet (Just (TyPtr, out)))
    pure ()

-- | @mstg.integerBitwiseLoop(dst, tA, tB, k, op)@: one word step of
-- the shared bitwise core (see Note [Canonical Integer Bignum
-- Lowering]). @tA@\/@tB@ hold the two's-complement forms (exactly
-- @W@ words each, sign-extended by the entry wrapper); limb @k - 1@
-- combines with @op@ (@0@ and, @1@ or, @2@ xor) and the loop
-- recurses to @0@. Word steps are independent (no carry), so
-- top-down order is exact, and @W >= 1@ by construction.
emitIntegerBitwiseLoop :: M ()
emitIntegerBitwiseLoop =
  emitIntHelper "mstg.integerBitwiseLoop" TyVoid
    [(TyPtr, []), (TyPtr, []), (TyPtr, []), (i64, []), (i64, [])] $ do
    let dst = ValArg 0
        tA = ValArg 1
        tB = ValArg 2
        k = ValArg 3
        op = ValArg 4
        selfSig = TyFun TyVoid [TyPtr, TyPtr, TyPtr, i64, i64] False
    done <- emitV (ICmp ICmpEq i64 k (intConst i64 0))
    tDone <- fresh "bitloop.done"
    tStep <- fresh "bitloop.step"
    _ <- emit (ICondBr done tDone tStep)
    beginBlock tStep
    k1 <- emitV (IBinop BSub [] i64 k (intConst i64 1))
    a <- limbLoad tA k1
    b <- limbLoad tB k1
    vand <- emitV (IBinop BAnd [] i64 a b)
    vor <- emitV (IBinop BOr [] i64 a b)
    vxor <- emitV (IBinop BXor [] i64 a b)
    isAnd <- emitV (ICmp ICmpEq i64 op (intConst i64 0))
    isOr <- emitV (ICmp ICmpEq i64 op (intConst i64 1))
    t <- emitV (ISelect i64 isAnd vand vxor)
    r <- emitV (ISelect i64 isOr vor t)
    _ <- limbStore dst k1 r
    _ <- emit
      (ICall TailNone CCFast selfSig (ValGlobal "mstg.integerBitwiseLoop")
        [dst, tA, tB, k1, op] [])
    _ <- emit (IBr tDone)
    beginBlock tDone
    _ <- emit (IRet Nothing)
    pure ()

-- | @mstg.integerNegateBuf(buf, k, carry) -> i64@: in-place two's
-- complement (@~x + 1@) of the @k@-limb buffer, threading the
-- incoming @carry@ (@0@\/@1@) from limb @0@ upward and returning the
-- outgoing carry. The recursion descends to limb @0@ first so the
-- carry ripples upward exactly like the infinite-precision
-- operation; @~w + c@ overflows (carry out @1@) exactly when @c = 1@
-- and @w = 0@. See Note [Canonical Integer Bignum Lowering].
emitIntegerNegateBuf :: M ()
emitIntegerNegateBuf =
  emitIntHelper "mstg.integerNegateBuf" i64
    [(TyPtr, []), (i64, []), (i64, [])] $ do
    let buf = ValArg 0
        k = ValArg 1
        carry = ValArg 2
        selfSig = TyFun i64 [TyPtr, i64, i64] False
    done <- emitV (ICmp ICmpEq i64 k (intConst i64 0))
    out <- branchVal i64 done
      (pure (carry, i64))
      (do k1 <- emitV (IBinop BSub [] i64 k (intConst i64 1))
          cIn <- emitV
            (ICall TailNone CCFast selfSig
              (ValGlobal "mstg.integerNegateBuf") [buf, k1, carry] [])
          w <- limbLoad buf k1
          nw <- emitV (IBinop BXor [] i64 w (intConst i64 (-1)))
          r <- emitV (IBinop BAdd [] i64 nw cIn)
          _ <- limbStore buf k1 r
          wZero <- emitV (ICmp ICmpEq i64 w (intConst i64 0))
          nc <- emitV (ISelect i64 wZero cIn (intConst i64 0))
          pure (nc, i64))
    _ <- emit (IRet (Just (i64, out)))
    pure ()

-- | @mstg.integerBitwise(a, b, op) -> Integer@: the shared
-- two's-complement bitwise core (see Note [Canonical Integer Bignum
-- Lowering]). Both heap values decode to @(sign, limbs)@; each side
-- expands to @W = max(nA, nB) + 1@ two's-complement words in a
-- zeroed buffer ('mstg.integerCopyDown' copies the magnitude limbs,
-- and a negative side negates in place through
-- 'mstg.integerNegateBuf'). The extra top word is pure sign
-- extension on both sides, so the word-wise @op@ result truncated
-- to @W@ words is exact; the sign of the top result word selects
-- the back-conversion (negate for negative) and 'intEncode'
-- normalizes (zero is always 'IS' @0@).
emitIntegerBitwise :: IntTags -> M ()
emitIntegerBitwise tags =
  emitIntHelper "mstg.integerBitwise" TyPtr
    [(TyPtr, []), (TyPtr, []), (i64, [])] $ do
    let aObj = ValArg 0
        bObj = ValArg 1
        op = ValArg 2
        copySig = TyFun TyVoid [TyPtr, TyPtr, i64] False
        negSig = TyFun i64 [TyPtr, i64, i64] False
        loopSig = TyFun TyVoid [TyPtr, TyPtr, TyPtr, i64, i64] False
        expand p n s w = do
          t <- callocMagBuf w
          _ <- emit
            (ICall TailNone CCFast copySig
              (ValGlobal "mstg.integerCopyDown") [t, p, n] [])
          neg <- emitV (ICmp ICmpSlt i64 s (intConst i64 0))
          tNeg <- fresh "bitwise.neg"
          tJoin <- fresh "bitwise.join"
          _ <- emit (ICondBr neg tNeg tJoin)
          beginBlock tNeg
          _ <- emit
            (ICall TailNone CCFast negSig
              (ValGlobal "mstg.integerNegateBuf") [t, w, intConst i64 1] [])
          _ <- emit (IBr tJoin)
          beginBlock tJoin
          pure t
    (sA, nA, pA) <- intDecode tags aObj
    (sB, nB, pB) <- intDecode tags bObj
    aGe <- emitV (ICmp ICmpSge i64 nA nB)
    maxN <- emitV (ISelect i64 aGe nA nB)
    w <- emitV (IBinop BAdd [] i64 maxN (intConst i64 1))
    tA <- expand pA nA sA w
    tB <- expand pB nB sB w
    dst <- callocMagBuf w
    _ <- emit
      (ICall TailNone CCFast loopSig (ValGlobal "mstg.integerBitwiseLoop")
        [dst, tA, tB, w, op] [])
    topK <- emitV (IBinop BSub [] i64 w (intConst i64 1))
    top <- limbLoad dst topK
    neg <- emitV (ICmp ICmpSlt i64 top (intConst i64 0))
    tBackNeg <- fresh "bitwise.backneg"
    tBackJoin <- fresh "bitwise.backjoin"
    _ <- emit (ICondBr neg tBackNeg tBackJoin)
    beginBlock tBackNeg
    _ <- emit
      (ICall TailNone CCFast negSig (ValGlobal "mstg.integerNegateBuf")
        [dst, w, intConst i64 1] [])
    _ <- emit (IBr tBackJoin)
    beginBlock tBackJoin
    s <- emitV (ISelect i64 neg (intConst i64 (-1)) (intConst i64 1))
    out <- intEncode tags s w dst
    _ <- emit (IRet (Just (TyPtr, out)))
    pure ()

-- | @mstg.ratioReduce(x, y) -> {num, den}@: the pinned-9.14
-- 'GHC.Internal.Real.reduce' worker shape (see Note [Canonical
-- Integer Bignum Lowering]). A zero denominator traps ('mstg.abort':
-- native raises 'divZeroError', and taken paths never supply one).
-- Otherwise @g = gcd x y@ (@g >= 1@ since @y /= 0@) and the pair is
-- the exact truncating quotients @(x `quot` g, y `quot` g)@, signs
-- preserved (no normalization: @reduce 6 (-9) = 2/:-3@ per the
-- oracle).
emitRatioReduce :: IntTags -> M ()
emitRatioReduce tags =
  emitIntHelper "mstg.ratioReduce" (TyStruct False [TyPtr, TyPtr])
    [(TyPtr, []), (TyPtr, [])] $ do
    let qrTy = TyStruct False [TyPtr, TyPtr]
        qrSig = TyFun qrTy [TyPtr, TyPtr, TyInt 1] False
        gcdSig = TyFun TyPtr [TyPtr, TyPtr] False
        truncFlag = ValConst (ConstInt (TyInt 1) 0)
        x = ValArg 0
        y = ValArg 1
    (_, nY, _) <- intDecode tags y
    yZero <- emitV (ICmp ICmpEq i64 nY (intConst i64 0))
    tBad <- fresh "ratio.bad"
    tOk <- fresh "ratio.ok"
    _ <- emit (ICondBr yZero tBad tOk)
    beginBlock tBad
    trapHere
    beginBlock tOk
    g <- emitV
      (ICall TailNone CCFast gcdSig (ValGlobal "mstg.integerGcd") [x, y] [])
    bothN <- emitV
      (ICall TailNone CCFast qrSig (ValGlobal "mstg.integerDivModQR") [x, g, truncFlag] [])
    (num, _) <- extractComponent bothN qrTy 0
    bothD <- emitV
      (ICall TailNone CCFast qrSig (ValGlobal "mstg.integerDivModQR") [y, g, truncFlag] [])
    (den, _) <- extractComponent bothD qrTy 0
    (out, _) <- buildStruct [TyPtr, TyPtr] [(num, TyPtr), (den, TyPtr)]
    _ <- emit (IRet (Just (qrTy, out)))
    pure ()

-- | @mstg.ratioPercent(x, y) -> {num, den}@: the pinned-9.14
-- @GHC.Internal.Real.(%)@ worker shape @x % y = reduce (x * signum y)
-- (abs y)@ (See Note [Canonical Integer Bignum Lowering]):
-- @3 % (-2) = -3/:2@, @0 % (-5) = 0/:1@ per the oracle. A zero
-- denominator traps; otherwise the sign-folded pair reduces through
-- 'mstg.ratioReduce'.
emitRatioPercent :: IntTags -> M ()
emitRatioPercent tags =
  emitIntHelper "mstg.ratioPercent" (TyStruct False [TyPtr, TyPtr])
    [(TyPtr, []), (TyPtr, [])] $ do
    let qrTy = TyStruct False [TyPtr, TyPtr]
        redSig = TyFun qrTy [TyPtr, TyPtr] False
        negSig = TyFun TyPtr [TyPtr] False
        x = ValArg 0
        y = ValArg 1
    (sY, nY, _) <- intDecode tags y
    yZero <- emitV (ICmp ICmpEq i64 nY (intConst i64 0))
    tBad <- fresh "percent.bad"
    tOk <- fresh "percent.ok"
    _ <- emit (ICondBr yZero tBad tOk)
    beginBlock tBad
    trapHere
    beginBlock tOk
    neg <- emitV (ICmp ICmpSlt i64 sY (intConst i64 0))
    n0 <- branchVal TyPtr neg
      (do v <- emitV
            (ICall TailNone CCFast negSig (ValGlobal "mstg.integerNegate") [x] [])
          pure (v, TyPtr))
      (pure (x, TyPtr))
    d0 <- branchVal TyPtr neg
      (do v <- emitV
            (ICall TailNone CCFast negSig (ValGlobal "mstg.integerNegate") [y] [])
          pure (v, TyPtr))
      (pure (y, TyPtr))
    out <- emitV
      (ICall TailNone CCFast redSig (ValGlobal "mstg.ratioReduce") [n0, d0] [])
    _ <- emit (IRet (Just (qrTy, out)))
    pure ()

-- | @mstg.ratioPlus(x, y, x', y') -> {num, den}@: the pinned-9.14
-- @(+)@ on 'Ratio Integer' worker shape
-- @(x:%y) + (x':%y') = reduce (x*y' + x'*y) (y*y')@ (see Note
-- [Canonical Integer Bignum Lowering]). All four lanes are exact
-- 'Integer' values; the cross sum reduces through
-- 'mstg.ratioReduce' (whose zero-denominator trap covers the
-- degenerate @y*y' == 0@ case exactly like native 'divZeroError').
emitRatioPlus :: M ()
emitRatioPlus =
  emitIntHelper "mstg.ratioPlus" (TyStruct False [TyPtr, TyPtr])
    [(TyPtr, []), (TyPtr, []), (TyPtr, []), (TyPtr, [])] $ do
    let qrTy = TyStruct False [TyPtr, TyPtr]
        binSig = TyFun TyPtr [TyPtr, TyPtr] False
        redSig = TyFun qrTy [TyPtr, TyPtr] False
        x = ValArg 0
        y = ValArg 1
        xp = ValArg 2
        yp = ValArg 3
        mul a b = emitV
          (ICall TailNone CCFast binSig (ValGlobal "mstg.integerMul") [a, b] [])
        add a b = emitV
          (ICall TailNone CCFast binSig (ValGlobal "mstg.integerAdd") [a, b] [])
    t1 <- mul x yp
    t2 <- mul xp y
    num <- add t1 t2
    den <- mul y yp
    out <- emitV
      (ICall TailNone CCFast redSig (ValGlobal "mstg.ratioReduce") [num, den] [])
    _ <- emit (IRet (Just (qrTy, out)))
    pure ()

-- | Load a 'C#' codepoint as a zero-extended 'i64' (ASCII comparisons
-- only; See Note [Read-Int Token Lowering]).
charCode :: LlvmValue -> M LlvmValue
charCode box = do
  forced <- forceObj box
  w <- loadWord forced 0
  c32 <- emitV (ICast CTrunc w i32)
  emitV (ICast CZExt c32 i64)

-- | Gate a list spine: 'Nil' runs @nilM@, a cons cell runs @consM@
-- with @(headBox, tailRaw)@, anything else traps loudly. Validity is
-- gated up front with an explicit trap block, so the join only ever
-- sees well-formed arms (See Note [Read-Int Token Lowering]).
gateCons :: ReadTags -> LlvmValue -> LlvmType
  -> M (LlvmValue, LlvmType)
  -> (LlvmValue -> LlvmValue -> LlvmValue -> M (LlvmValue, LlvmType))
  -> M (LlvmValue, LlvmType)
gateCons tags xs retTy nilM consM = do
  let rt = rdRt tags
  forced <- forceObj xs
  tag <- loadTag forced
  isNil <- emitV (ICmp ICmpEq i64 tag (intConst i64 (rtNil rt)))
  isCons <- emitV (ICmp ICmpEq i64 tag (intConst i64 (rtCons rt)))
  valid <- emitV (IBinop BOr [] i1 isNil isCons)
  tBad <- fresh "rd.bad"
  tOk <- fresh "rd.ok"
  _ <- emit (ICondBr valid tOk tBad)
  beginBlock tBad
  trapHere
  beginBlock tOk
  v <- branchVal retTy isNil nilM $ do
    hb <- loadPtr forced 0
    tp <- loadPtr forced 1
    consM forced hb tp
  pure (v, retTy)

-- | Gate a heap object tag: trap loudly on mismatch, continue
-- otherwise (single live path, no join).
gateTagVal :: LlvmValue -> Integer -> M ()
gateTagVal obj want = do
  tag <- loadTag obj
  ok <- emitV (ICmp ICmpEq i64 tag (intConst i64 want))
  tBad <- fresh "gate.bad"
  tOk <- fresh "gate.ok"
  _ <- emit (ICondBr ok tOk tBad)
  beginBlock tBad
  trapHere
  beginBlock tOk
  pure ()

-- | Checked 'C#' codepoint load (See Note [Read-Int Token Lowering]).
checkedCharCode :: ReadTags -> LlvmValue -> M LlvmValue
checkedCharCode tags box = do
  forced <- forceObj box
  gateTagVal forced (rdChar tags)
  charCode forced

-- | @mstg.readSkipWs(s) -> ptr@: drop leading @[\\t\\n\\r ]@
-- (See Note [Read-Int Token Lowering]).
emitReadSkipWs :: ReadTags -> M ()
emitReadSkipWs tags =
  emitIntHelper "mstg.readSkipWs" TyPtr [(TyPtr, [])] $ do
    let s = ValArg 0
        rt = rdRt tags
        selfSig = TyFun TyPtr [TyPtr] False
    forced <- forceObj s
    tag <- loadTag forced
    isNil <- emitV (ICmp ICmpEq i64 tag (intConst i64 (rtNil rt)))
    out <- branchVal TyPtr isNil
      (pure (forced, TyPtr))
      (do isCons <- emitV (ICmp ICmpEq i64 tag (intConst i64 (rtCons rt)))
          valid <- emitV (IBinop BOr [] i1 isNil isCons)
          tBad <- fresh "skipws.bad"
          tOk <- fresh "skipws.ok"
          _ <- emit (ICondBr valid tOk tBad)
          beginBlock tBad
          trapHere
          beginBlock tOk
          hb <- loadPtr forced 0
          tp <- loadPtr forced 1
          c <- checkedCharCode tags hb
          w9 <- emitV (ICmp ICmpEq i64 c (intConst i64 9))
          w10 <- emitV (ICmp ICmpEq i64 c (intConst i64 10))
          w13 <- emitV (ICmp ICmpEq i64 c (intConst i64 13))
          w32 <- emitV (ICmp ICmpEq i64 c (intConst i64 32))
          wA <- emitV (IBinop BOr [] i1 w9 w10)
          wB <- emitV (IBinop BOr [] i1 w13 w32)
          ws <- emitV (IBinop BOr [] i1 wA wB)
          branchValP TyPtr ws
            (do v <- emitV
                  (ICall TailNone CCFast selfSig (ValGlobal "mstg.readSkipWs") [tp] [])
                pure (v, TyPtr))
            (pure (forced, TyPtr)))
    _ <- emit (IRet (Just (TyPtr, out)))
    pure ()

-- | @mstg.readHead(s) -> i64@: head codepoint, or -1 on 'Nil'
-- (See Note [Read-Int Token Lowering]).
emitReadHead :: ReadTags -> M ()
emitReadHead tags =
  emitIntHelper "mstg.readHead" i64 [(TyPtr, [])] $ do
    (out, _) <- gateCons tags (ValArg 0) i64
      (pure (intConst i64 (-1), i64))
      (\ _ hb _ -> do
        c <- checkedCharCode tags hb
        pure (c, i64))
    _ <- emit (IRet (Just (i64, out)))
    pure ()

-- | Digit value and validity for a codepoint in the given base
-- (See Note [Read-Int Token Lowering]).
readDigit :: LlvmValue -> LlvmValue -> M (LlvmValue, LlvmValue)
readDigit c base = do
  is10 <- emitV (ICmp ICmpEq i64 base (intConst i64 10))
  is16 <- emitV (ICmp ICmpEq i64 base (intConst i64 16))
  is8 <- emitV (ICmp ICmpEq i64 base (intConst i64 8))
  ge0 <- emitV (ICmp ICmpUge i64 c (intConst i64 48))
  le9 <- emitV (ICmp ICmpUle i64 c (intConst i64 57))
  is09 <- emitV (IBinop BAnd [] i1 ge0 le9)
  dv09 <- emitV (IBinop BSub [] i64 c (intConst i64 48))
  geA <- emitV (ICmp ICmpUge i64 c (intConst i64 97))
  leF <- emitV (ICmp ICmpUle i64 c (intConst i64 102))
  isLO <- emitV (IBinop BAnd [] i1 geA leF)
  dvLO0 <- emitV (IBinop BSub [] i64 c (intConst i64 97))
  dvLO <- emitV (IBinop BAdd [] i64 dvLO0 (intConst i64 10))
  geAH <- emitV (ICmp ICmpUge i64 c (intConst i64 65))
  leFH <- emitV (ICmp ICmpUle i64 c (intConst i64 70))
  isHI <- emitV (IBinop BAnd [] i1 geAH leFH)
  dvHI0 <- emitV (IBinop BSub [] i64 c (intConst i64 65))
  dvHI <- emitV (IBinop BAdd [] i64 dvHI0 (intConst i64 10))
  dvHexLO <- emitV (ISelect i64 isLO dvLO dvHI)
  dvHex <- emitV (ISelect i64 is09 dv09 dvHexLO)
  hex0 <- emitV (IBinop BOr [] i1 is09 isLO)
  hexValid <- emitV (IBinop BOr [] i1 hex0 isHI)
  le7 <- emitV (ICmp ICmpUle i64 c (intConst i64 55))
  octValid <- emitV (IBinop BAnd [] i1 is09 le7)
  is0 <- emitV (ICmp ICmpEq i64 c (intConst i64 48))
  is1 <- emitV (ICmp ICmpEq i64 c (intConst i64 49))
  binValid <- emitV (IBinop BOr [] i1 is0 is1)
  octOrBin <- emitV (ISelect i1 is8 octValid binValid)
  hexOrRest <- emitV (ISelect i1 is16 hexValid octOrBin)
  valid <- emitV (ISelect i1 is10 is09 hexOrRest)
  dv <- emitV (ISelect i64 is16 dvHex dv09)
  pure (dv, valid)

-- | @mstg.readDigits(s, base, acc, count) -> {acc, count, tail}@:
-- maximal digit munch (See Note [Read-Int Token Lowering]).
emitReadDigits :: ReadTags -> M ()
emitReadDigits tags =
  emitIntHelper "mstg.readDigits" (TyStruct False [i64, i64, TyPtr])
    [(TyPtr, []), (i64, []), (i64, []), (i64, [])] $ do
    let s = ValArg 0
        base = ValArg 1
        acc = ValArg 2
        count = ValArg 3
        retTy = TyStruct False [i64, i64, TyPtr]
        selfSig = TyFun retTy [TyPtr, i64, i64, i64] False
    (out, _) <- gateCons tags s retTy
      (buildStruct [i64, i64, TyPtr] [(acc, i64), (count, i64), (s, TyPtr)])
      (\ node hb tp -> do
        c <- checkedCharCode tags hb
        (dv, valid) <- readDigit c base
        -- A valid digit is consumed (accumulate and recurse on the
        -- tail); anything else ends the maximal munch with the
        -- current cons cell as the remainder. The arm order is
        -- load-bearing: swapping them parses no digits at all (every
        -- 'read @Int@' fails with 'no parse').
        branchValP retTy valid
          (do accB <- emitV (IBinop BMul [] i64 acc base)
              acc' <- emitV (IBinop BAdd [] i64 accB dv)
              count' <- emitV (IBinop BAdd [] i64 count (intConst i64 1))
              v <- emitV
                (ICall TailNone CCFast selfSig (ValGlobal "mstg.readDigits")
                  [tp, base, acc', count'] [])
              (rAcc, _) <- extractComponent v retTy 0
              (rCount, _) <- extractComponent v retTy 1
              (rTail, _) <- extractComponent v retTy 2
              buildStruct [i64, i64, TyPtr]
                [(rAcc, i64), (rCount, i64), (rTail, TyPtr)])
          (buildStruct [i64, i64, TyPtr] [(acc, i64), (count, i64), (node, TyPtr)]))
    _ <- emit (IRet (Just (retTy, out)))
    pure ()

-- | @mstg.readIntRun(parser, str) -> [(Int, String)]@: interpret the
-- token parser (See Note [Read-Int Token Lowering]).
emitReadIntRun :: ReadTags -> M ()
emitReadIntRun tags =
  emitIntHelper "mstg.readIntRun" TyPtr [(TyPtr, []), (TyPtr, [])] $ do
    let rt = rdRt tags
        skipSig = TyFun TyPtr [TyPtr] False
        headSig = TyFun i64 [TyPtr] False
        digitsTy = TyStruct False [i64, i64, TyPtr]
        digitsSig = TyFun digitsTy [TyPtr, i64, i64, i64] False
        skip s = emitV (ICall TailNone CCFast skipSig (ValGlobal "mstg.readSkipWs") [s] [])
        hd s = emitV (ICall TailNone CCFast headSig (ValGlobal "mstg.readHead") [s] [])
    pF <- forceObj (ValArg 0)
    gateTagVal pF (rdLook tags)
    tok <- loadPtr pF 0
    gateTagVal tok readTokTag
    s1 <- skip (ValArg 1)
    h1 <- hd s1
    isMinus <- emitV (ICmp ICmpEq i64 h1 (intConst i64 45))
    sA <- branchVal TyPtr isMinus
      (do s1F <- forceObj s1
          t1 <- loadPtr s1F 1
          v <- skip t1
          pure (v, TyPtr))
      (pure (s1, TyPtr))
    (out, _) <- gateCons tags sA TyPtr
      (pure (rdNil tags, TyPtr))
      (\ n2 hb2 t2 -> do
        c2 <- checkedCharCode tags hb2
        isZeroH <- emitV (ICmp ICmpEq i64 c2 (intConst i64 48))
        h3 <- hd t2
        xLo <- emitV (ICmp ICmpEq i64 h3 (intConst i64 120))
        xHi <- emitV (ICmp ICmpEq i64 h3 (intConst i64 88))
        isX <- emitV (IBinop BOr [] i1 xLo xHi)
        oLo <- emitV (ICmp ICmpEq i64 h3 (intConst i64 111))
        oHi <- emitV (ICmp ICmpEq i64 h3 (intConst i64 79))
        isO <- emitV (IBinop BOr [] i1 oLo oHi)
        bLo <- emitV (ICmp ICmpEq i64 h3 (intConst i64 98))
        bHi <- emitV (ICmp ICmpEq i64 h3 (intConst i64 66))
        isB <- emitV (IBinop BOr [] i1 bLo bHi)
        pfx16 <- emitV (IBinop BAnd [] i1 isZeroH isX)
        pfx8 <- emitV (IBinop BAnd [] i1 isZeroH isO)
        pfx2 <- emitV (IBinop BAnd [] i1 isZeroH isB)
        -- Base priority is '0x' > '0o' > '0b': the '0x' flag
        -- selects 16 over the '0o'/'0b' fallback ('ISelect' takes
        -- the true arm first; selecting on 'pfx2' here would route
        -- '0o' to 16).
        base8or2 <- emitV (ISelect i64 pfx8 (intConst i64 8) (intConst i64 2))
        basePfx <- emitV (ISelect i64 pfx16 (intConst i64 16) base8or2)
        hasPfx0 <- emitV (IBinop BOr [] i1 pfx16 pfx8)
        hasPfx <- emitV (IBinop BOr [] i1 hasPfx0 pfx2)
        base <- emitV (ISelect i64 hasPfx basePfx (intConst i64 10))
        s3 <- branchVal TyPtr hasPfx
          (do t2F <- forceObj t2
              tt <- loadPtr t2F 1
              pure (tt, TyPtr))
          (pure (n2, TyPtr))
        dig <- emitV
          (ICall TailNone CCFast digitsSig (ValGlobal "mstg.readDigits")
            [s3, base, intConst i64 0, intConst i64 0] [])
        (acc, _) <- extractComponent dig digitsTy 0
        (count, _) <- extractComponent dig digitsTy 1
        (tailR, _) <- extractComponent dig digitsTy 2
        hasDigits <- emitV (ICmp ICmpNe i64 count (intConst i64 0))
        branchValP TyPtr hasDigits
          (do negAcc <- emitV (IBinop BSub [] i64 (intConst i64 0) acc)
              value <- emitV (ISelect i64 isMinus negAcc acc)
              tail2 <- skip tailR
              (box, _) <- allocObject (intConst i64 (rdIBox tags)) [(value, i64)]
              (pair, _) <- allocObject (intConst i64 (rdPair tags))
                [(box, TyPtr), (tail2, TyPtr)]
              single <- consCell (rtCons rt) (pair, TyPtr) (rdNil tags, TyPtr)
              pure (single, TyPtr))
          (pure (rdNil tags, TyPtr)))
    _ <- emit (IRet (Just (TyPtr, out)))
    pure ()

-- | @mstg.readEitherFull(xs) -> [a]@: keep pairs with an empty
-- remainder (See Note [Read-Int Token Lowering]).
emitReadEitherFull :: ReadTags -> M ()
emitReadEitherFull tags =
  emitIntHelper "mstg.readEitherFull" TyPtr [(TyPtr, [])] $ do
    let rt = rdRt tags
        selfSig = TyFun TyPtr [TyPtr] False
    (out, _) <- gateCons tags (ValArg 0) TyPtr
      (pure (rdNil tags, TyPtr))
      (\ _ hb tp -> do
        hbF <- forceObj hb
        gateTagVal hbF (rdPair tags)
        x <- loadPtr hbF 0
        rest <- loadPtr hbF 1
        restF <- forceObj rest
        restTag <- loadTag restF
        restNil <- emitV (ICmp ICmpEq i64 restTag (intConst i64 (rtNil rt)))
        restCons <- emitV (ICmp ICmpEq i64 restTag (intConst i64 (rtCons rt)))
        restValid <- emitV (IBinop BOr [] i1 restNil restCons)
        tBad <- fresh "either.bad"
        tOk <- fresh "either.ok"
        _ <- emit (ICondBr restValid tOk tBad)
        beginBlock tBad
        trapHere
        beginBlock tOk
        branchValP TyPtr restNil
          (do tl <- emitV
                (ICall TailNone CCFast selfSig (ValGlobal "mstg.readEitherFull") [tp] [])
              kept <- consCell (rtCons rt) (x, TyPtr) (tl, TyPtr)
              pure (kept, TyPtr))
          (do tl <- emitV
                (ICall TailNone CCFast selfSig (ValGlobal "mstg.readEitherFull") [tp] [])
              pure (tl, TyPtr)))
    _ <- emit (IRet (Just (TyPtr, out)))
    pure ()

-- | Emit the whole read chain (see 'ensureReadIntCore').
emitReadHelpers :: ReadTags -> M ()
emitReadHelpers tags = do
  emitReadSkipWs tags
  emitReadHead tags
  emitReadDigits tags
  emitReadIntRun tags
  emitReadEitherFull tags

-- | Zero-extend an 'i64' limb to the exact 'i128' accumulator lane.
zext128 :: LlvmValue -> M LlvmValue
zext128 v = emitV (ICast CZExt v i128)

-- | @mstg.integerAddMag(dst, a, b, n) -> i64@: equal-length limb add,
-- returning the final carry (see Note [Canonical Integer Bignum
-- Lowering]).
emitIntegerAddMag :: M ()
emitIntegerAddMag =
  emitIntHelper "mstg.integerAddMag" i64 [(TyPtr, []), (TyPtr, []), (TyPtr, []), (i64, []), (i64, []), (i64, [])] $ do
    let dst = ValArg 0
        a = ValArg 1
        b = ValArg 2
        n = ValArg 3
        k = ValArg 4
        carry = ValArg 5
        sig = TyFun i64 [TyPtr, TyPtr, TyPtr, i64, i64, i64] False
        call k' c' = emitV
          (ICall TailNone CCFast sig (ValGlobal "mstg.integerAddMag") [dst, a, b, n, k', c'] [])
    done <- emitV (ICmp ICmpEq i64 k n)
    (out, _) <- branchValP i64 done
      (pure (carry, i64))
      (do av <- limbLoad a k
          bv <- limbLoad b k
          x <- zext128 av
          y <- zext128 bv
          c <- zext128 carry
          xy <- emitV (IBinop BAdd [] i128 x y)
          s <- emitV (IBinop BAdd [] i128 xy c)
          lo <- emitV (ICast CTrunc s i64)
          _ <- limbStore dst k lo
          hi <- emitV (IBinop BLShr [] i128 s (intConst i128 64))
          carry' <- emitV (ICast CTrunc hi i64)
          k1 <- emitV (IBinop BAdd [] i64 k (intConst i64 1))
          r <- call k1 carry'
          pure (r, i64))
    _ <- emit (IRet (Just (i64, out)))
    pure ()

-- | @mstg.integerSubMag(dst, a, b, n) -> i64@: equal-length limb
-- subtract (@a >= b@), returning the final borrow (see Note [Canonical
-- Integer Bignum Lowering]).
emitIntegerSubMag :: M ()
emitIntegerSubMag =
  emitIntHelper "mstg.integerSubMag" i64 [(TyPtr, []), (TyPtr, []), (TyPtr, []), (i64, []), (i64, []), (i64, [])] $ do
    let dst = ValArg 0
        a = ValArg 1
        b = ValArg 2
        n = ValArg 3
        k = ValArg 4
        borrow = ValArg 5
        sig = TyFun i64 [TyPtr, TyPtr, TyPtr, i64, i64, i64] False
        call k' bw' = emitV
          (ICall TailNone CCFast sig (ValGlobal "mstg.integerSubMag") [dst, a, b, n, k', bw'] [])
    done <- emitV (ICmp ICmpEq i64 k n)
    (out, _) <- branchValP i64 done
      (pure (borrow, i64))
      (do av <- limbLoad a k
          bv <- limbLoad b k
          t <- emitV (IBinop BSub [] i64 av bv)
          b1 <- emitV (ICmp ICmpUlt i64 av bv)
          s <- emitV (IBinop BSub [] i64 t borrow)
          b2 <- emitV (ICmp ICmpUlt i64 t borrow)
          bw1 <- emitV (IBinop BOr [] i1 b1 b2)
          bw' <- emitV (ICast CZExt bw1 i64)
          _ <- limbStore dst k s
          k1 <- emitV (IBinop BAdd [] i64 k (intConst i64 1))
          r <- call k1 bw'
          pure (r, i64))
    _ <- emit (IRet (Just (i64, out)))
    pure ()

-- | @mstg.integerMulMag(dst, a, nA, b, nB)@: schoolbook product into
-- the zeroed @(nA + nB)@-limb @dst@ (see Note [Canonical Integer
-- Bignum Lowering]).
emitIntegerMulMag :: M ()
emitIntegerMulMag =
  emitIntHelper "mstg.integerMulMag" TyVoid [(TyPtr, []), (TyPtr, []), (i64, []), (TyPtr, []), (i64, [])] $ do
    let dst = ValArg 0
        a = ValArg 1
        nA = ValArg 2
        b = ValArg 3
        nB = ValArg 4
        sig = TyFun TyVoid [TyPtr, TyPtr, i64, TyPtr, i64, i64] False
    _ <- emit
      (ICall TailNone CCFast sig (ValGlobal "mstg.integerMulOuter") [dst, a, nA, b, nB, intConst i64 0] [])
    _ <- emit (IRet Nothing)
    pure ()

-- | Outer schoolbook loop over @i@.
emitIntegerMulOuter :: M ()
emitIntegerMulOuter =
  emitIntHelper "mstg.integerMulOuter" TyVoid [(TyPtr, []), (TyPtr, []), (i64, []), (TyPtr, []), (i64, []), (i64, [])] $ do
    let dst = ValArg 0
        a = ValArg 1
        nA = ValArg 2
        b = ValArg 3
        nB = ValArg 4
        i = ValArg 5
        outSig = TyFun TyVoid [TyPtr, TyPtr, i64, TyPtr, i64, i64] False
        inSig = TyFun TyVoid [TyPtr, TyPtr, TyPtr, i64, i64, i64, i64] False
    done <- emitV (ICmp ICmpEq i64 i nA)
    tDone <- fresh "mulouter.done"
    tStep <- fresh "mulouter.step"
    _ <- emit (ICondBr done tDone tStep)
    beginBlock tStep
    _ <- emit
      (ICall TailNone CCFast inSig (ValGlobal "mstg.integerMulInner") [dst, a, b, nB, i, intConst i64 0, intConst i64 0] [])
    iNext <- emitV (IBinop BAdd [] i64 i (intConst i64 1))
    _ <- emit (ICall TailNone CCFast outSig (ValGlobal "mstg.integerMulOuter") [dst, a, nA, b, nB, iNext] [])
    _ <- emit (IBr tDone)
    beginBlock tDone
    _ <- emit (IRet Nothing)
    pure ()

-- | Inner schoolbook loop over @j@ with carry.
emitIntegerMulInner :: M ()
emitIntegerMulInner =
  emitIntHelper "mstg.integerMulInner" TyVoid [(TyPtr, []), (TyPtr, []), (TyPtr, []), (i64, []), (i64, []), (i64, []), (i64, [])] $ do
    let dst = ValArg 0
        a = ValArg 1
        b = ValArg 2
        nB = ValArg 3
        i = ValArg 4
        j = ValArg 5
        carry = ValArg 6
        inSig = TyFun TyVoid [TyPtr, TyPtr, TyPtr, i64, i64, i64, i64] False
        propSig = TyFun TyVoid [TyPtr, i64, i64] False
    done <- emitV (ICmp ICmpEq i64 j nB)
    tDone <- fresh "mulinner.done"
    tStep <- fresh "mulinner.step"
    _ <- emit (ICondBr done tDone tStep)
    beginBlock tStep
    k <- emitV (IBinop BAdd [] i64 i j)
    dk <- limbLoad dst k
    ai <- limbLoad a i
    bj <- limbLoad b j
    x <- zext128 dk
    y <- zext128 ai
    z <- zext128 bj
    c <- zext128 carry
    yz <- emitV (IBinop BMul [] i128 y z)
    xyc <- emitV (IBinop BAdd [] i128 x yz)
    t <- emitV (IBinop BAdd [] i128 xyc c)
    lo <- emitV (ICast CTrunc t i64)
    _ <- limbStore dst k lo
    hi <- emitV (IBinop BLShr [] i128 t (intConst i128 64))
    carry' <- emitV (ICast CTrunc hi i64)
    j1 <- emitV (IBinop BAdd [] i64 j (intConst i64 1))
    _ <- emit (ICall TailNone CCFast inSig (ValGlobal "mstg.integerMulInner") [dst, a, b, nB, i, j1, carry'] [])
    _ <- emit (IBr tDone)
    beginBlock tDone
    tProp <- fresh "mulinner.prop"
    tRet <- fresh "mulinner.ret"
    _ <- emit (ICondBr done tProp tRet)
    beginBlock tProp
    k2 <- emitV (IBinop BAdd [] i64 i j)
    _ <- emit (ICall TailNone CCFast propSig (ValGlobal "mstg.integerMulProp") [dst, k2, carry] [])
    _ <- emit (IBr tRet)
    beginBlock tRet
    _ <- emit (IRet Nothing)
    pure ()

-- | Carry propagation for the final column.
emitIntegerMulProp :: M ()
emitIntegerMulProp =
  emitIntHelper "mstg.integerMulProp" TyVoid [(TyPtr, []), (i64, []), (i64, [])] $ do
    let dst = ValArg 0
        k = ValArg 1
        cy = ValArg 2
        sig = TyFun TyVoid [TyPtr, i64, i64] False
    done <- emitV (ICmp ICmpEq i64 cy (intConst i64 0))
    tDone <- fresh "mulprop.done"
    tStep <- fresh "mulprop.step"
    _ <- emit (ICondBr done tDone tStep)
    beginBlock tStep
    dk <- limbLoad dst k
    x <- zext128 dk
    c <- zext128 cy
    t <- emitV (IBinop BAdd [] i128 x c)
    lo <- emitV (ICast CTrunc t i64)
    _ <- limbStore dst k lo
    hi <- emitV (IBinop BLShr [] i128 t (intConst i128 64))
    cy' <- emitV (ICast CTrunc hi i64)
    k1 <- emitV (IBinop BAdd [] i64 k (intConst i64 1))
    _ <- emit (ICall TailNone CCFast sig (ValGlobal "mstg.integerMulProp") [dst, k1, cy'] [])
    _ <- emit (IBr tDone)
    beginBlock tDone
    _ <- emit (IRet Nothing)
    pure ()

-- | @mstg.integerShl1(dst, src, n) -> i64@: shift left by one,
-- returning the dropped carry (see Note [Canonical Integer Bignum
-- Lowering]).
emitIntegerShl1 :: M ()
emitIntegerShl1 =
  emitIntHelper "mstg.integerShl1" i64 [(TyPtr, []), (TyPtr, []), (i64, []), (i64, []), (i64, [])] $ do
    let dst = ValArg 0
        src = ValArg 1
        n = ValArg 2
        k = ValArg 3
        carry = ValArg 4
        sig = TyFun i64 [TyPtr, TyPtr, i64, i64, i64] False
        call k' c' = emitV
          (ICall TailNone CCFast sig (ValGlobal "mstg.integerShl1") [dst, src, n, k', c'] [])
    done <- emitV (ICmp ICmpEq i64 k n)
    out <- branchVal i64 done
      (pure (carry, i64))
      (do v <- limbLoad src k
          shifted <- emitV (IBinop BShl [] i64 v (intConst i64 1))
          nv <- emitV (IBinop BOr [] i64 shifted carry)
          _ <- limbStore dst k nv
          carry' <- emitV (IBinop BLShr [] i64 v (intConst i64 63))
          k1 <- emitV (IBinop BAdd [] i64 k (intConst i64 1))
          r <- call k1 carry'
          pure (r, i64))
    _ <- emit (IRet (Just (i64, out)))
    pure ()

-- Note [Pointer-Equality Primop Spellings]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The pinned frontend (9.14) spells 'sameTVar#' as an application
-- of the 'GHC.Internal.Prim.PtrEq' worker rather than a 'primop'
-- node (observed live in real JSTG: an @"app"@ of
-- @ghc-internal:GHC.Internal.Prim.PtrEq.sameTVar#@ over the two
-- cells). The worker is pointer equality on the two 'TVar#'
-- cells -- the same answer the 'sameTVar#' primop dispatch
-- computes (see Note [STM Transactions Run Inline]) -- so the
-- builtin lowers identically: two heap references in, the unboxed
-- 'Int#' lane out. Any other arity or a non-pointer cell refuses
-- loudly. Only the (module, name) pair is matched, with the unit
-- ignored (see 'isExtFn'): never any benchmark, program, or symbol.
-- See Note [Pointer-Equality Primop Spellings] at
-- 'sameTVarAppBuiltin'.
sameTVarAppBuiltin :: [AstArg] -> M (LlvmValue, LlvmType)
sameTVarAppBuiltin args = case args of
  [aArg, bArg] -> do
    (a, at) <- lowerArg aArg
    (b, bt) <- lowerArg bArg
    case (at, bt) of
      (TyPtr, TyPtr) -> do
        cmp <- emitV (ICmp ICmpEq TyPtr a b)
        out <- emitV (ICast CZExt cmp i64)
        pure (out, i64)
      _ -> lowerFail
        "MstgToLlvmBitcode: sameTVar# needs lifted (pointer) cells"
  _ -> lowerFail "MstgToLlvmBitcode: sameTVar# needs 2 args"

-- | Attempt to lower an application of a recognized base-library
-- function ('Nothing' = ordinary callee; the normal resolution path
-- and its loud refusals apply).
lowerBuiltinApp
  :: Ctx -> AstIdent -> [AstArg] -> M (Maybe (LlvmValue, LlvmType))
lowerBuiltinApp ctx callee args
  | isBaseFn callee "GHC.Internal.IO.Handle.Text" "hPutStr2" =
      Just <$> hPutStr2Builtin ctx args
  | isBaseFn callee "GHC.Internal.TopHandler" "runMainIO1" =
      Just <$> runMainIO1Builtin ctx args
  | isBaseFn callee "GHC.Internal.Show" "itos" =
      Just <$> itosBuiltin ctx args
  | isBaseFn callee "GHC.Internal.Show" "$fShowCallStack_itos'" =
      Just <$> itosBuiltin ctx args
  | isBaseFn callee "GHC.Internal.Show" "showWord" =
      Just <$> showWordBuiltin ctx args
  -- Boxed fixed-width byte swaps (See Note [Boxed Word Byte Swaps]).
  | isBaseFn callee "GHC.Internal.Word" "byteSwap16" =
      Just <$> byteSwapWordBuiltin ctx args 16
  | isBaseFn callee "GHC.Internal.Word" "byteSwap32" =
      Just <$> byteSwapWordBuiltin ctx args 32
  | isBaseFn callee "GHC.Internal.Word" "byteSwap64" =
      Just <$> byteSwapWordBuiltin ctx args 64
  | isBaseFn callee "GHC.Internal.Show" "$fShowInt_$cshow" =
      Just <$> cshowIntBuiltin ctx args
  | isBaseFn callee "GHC.Internal.Show" "$fShowTuple2_go" =
      Just <$> tupleGoBuiltin ctx args
  | isBaseFn callee "GHC.Internal.Show" "$fShowTuple3_go" =
      Just <$> tupleGoBuiltin ctx args
  | isBaseFn callee "GHC.Internal.Float" "$fShowDouble_$sshowSignedFloat" =
      Just <$> sshowDoubleBuiltin args
  | isBaseFn callee "GHC.Internal.List" "reverse1" =
      Just <$> reverse1Builtin args
  -- See Note [Strict Higher-Order List Combinators]: exact spine
  -- equality, strict pairing, and the strict lifted map fragment.
  | isBaseFn callee "GHC.Internal.Base" "eqString" =
      Just <$> eqStringBuiltin ctx args
  | isBaseFn callee "GHC.Internal.Base" "map" =
      Just <$> mapBuiltin ctx args
  | isBaseFn callee "GHC.Internal.List" "zip" =
      Just <$> zipBuiltin ctx args
  -- See Note [Structural Assoc Lookup]: structural key comparison,
  -- never a dictionary-method call.
  | isBaseFn callee "GHC.Internal.List" "lookup" =
      Just <$> lookupBuiltin ctx args
  -- 'Bits'/'FiniteBits Word64' counting methods (see Note
  -- [Word64 Bits Methods]): each takes one boxed word and returns a
  -- boxed 'Int'.
  | isBaseFn callee "GHC.Internal.Word" "$fBitsWord64_$cpopCount" =
      Just <$> bitsWord64Builtin ctx args ICtpop
  | isBaseFn callee "GHC.Internal.Word" "$fFiniteBitsWord64_$ccountLeadingZeros" =
      Just <$> bitsWord64Builtin ctx args ICtlz
  | isBaseFn callee "GHC.Internal.Word" "$fFiniteBitsWord64_$ccountTrailingZeros" =
      Just <$> bitsWord64Builtin ctx args ICttz
  -- List index worker (See Note [List Index Worker]): call stack,
  -- spine and bare 'Int#' index in, element out.
  | isBaseFn callee "GHC.Internal.List" "$w!!" =
      Just <$> indexBuiltin ctx args
  -- List take worker (See Note [List Unsafe Take]): bare 'Int#'
  -- count and spine in, prefix list out.
  | isBaseFn callee "GHC.Internal.List" "$wunsafeTake" =
      Just <$> unsafeTakeBuiltin ctx args
  -- Lazy infinite spine builder (See Note [List Iterate]): known
  -- lifted-to-lifted function and variable seed in, spine out.
  | isBaseFn callee "GHC.Internal.List" "iterate" =
      Just <$> iterateBuiltin ctx args
  -- Pinned-base floated 'tail'-empty error closure (see Note [List
  -- Tail Empty]): call stack in, never returns.
  | isBaseFn callee "GHC.Internal.List" "lvl" =
      Just <$> tailEmptyBuiltin args
  -- List length worker (See Note [List Length Worker]): spine plus
  -- bare 'Int#' accumulator in, bare 'Int#' out.
  | isBaseFn callee "GHC.Internal.List" "$wlenAcc" =
      Just <$> lenAccBuiltin ctx args
  -- See Note [Program Arguments]: the @allocaBytesAligned#@ worker
  -- applied to @getArgs2@ materializes the argument vector.
  | isBaseFn callee "GHC.Internal.Foreign.Marshal.Alloc" "$wallocaBytesAligned" =
      Just <$> wallocaGetArgsBuiltin ctx args
  -- See Note [Harness File Writes]: open, bracket, and close.
  | isBaseFn callee "GHC.Internal.IO.Handle.FD" "withFile1" =
      Just <$> withFile1Builtin ctx args
  -- See Note [Foreign Text Encoding]: the synthetic foreign
  -- 'TextEncoding' and the UTF-8 'CString' bracket behind
  -- 'puts'/'write'-style foreign IO.
  | isBaseFn callee "GHC.Internal.IO.Encoding" "getForeignEncoding" =
      Just <$> getForeignEncodingBuiltin ctx args
  | isBaseFn callee "GHC.Internal.Foreign.C.String.Encoding"
      "$wwithCString" =
      Just <$> withCStringWorkerBuiltin ctx args
  | isBaseFn callee "GHC.Internal.Foreign.C.String.Encoding"
      "withCString" =
      Just <$> withCStringBuiltin ctx args
  -- See Note [Diagnostic Bottoms]: fail-loudly exits.
  | isBaseFn callee "GHC.Internal.Err" "error" =
      Just <$> errorBuiltin ctx args
  -- 'MonadFail IO' 'fail' (See Note [Diagnostic Bottoms]): the
  -- do-notation pattern-match-failure bottom; same force-print-trap
  -- contract as 'error'.
  | isBaseFn callee "GHC.Internal.Control.Monad.Fail" "$fMonadFailIO_$cfail" =
      Just <$> failBuiltin ctx args
  | isBaseFn callee "GHC.Internal.System.Exit" "exitFailure" =
      Just <$> exitFailureBuiltin args
  -- 'Data.ByteString.moduleError' (See Note [Diagnostic Bottoms]):
  -- the bytestring bounds-error bottom; same fail-loudly contract
  -- as 'error'. The unit is version-pinned (see 'isExtFn'), so only
  -- the (module, name) pair is matched.
  | isExtFn callee "Data.ByteString" "moduleError" =
      Just <$> moduleErrorBuiltin ctx args
  -- 'Data.ByteString.Builder.Internal' buffer workers (see Note
  -- [ByteString Builder Workers]): the pinned unit is ignored (see
  -- 'isExtFn'); only the (module, name) pair is matched, never any
  -- benchmark.
  | isExtFn callee "Data.ByteString.Builder.Internal" "$wwrappedBytesCopyStep" =
      Just <$> bsCopyStepBuiltin ctx callee args
  | isExtFn callee "Data.ByteString.Builder.Internal" "toLazyByteString" =
      Just <$> bsToLazyByteStringBuiltin ctx callee args
  | isExtFn callee "Data.ByteString.Internal.Type" "$wcompareBytes" =
      Just <$> bsCompareBytesBuiltin ctx args
  | isExtFn callee "Data.ByteString.Internal.Type" "$wunsafePackLenBytes" =
      Just <$> bsPackLenBytesBuiltin ctx args
  | isExtFn callee "Data.ByteString.Lazy.Internal" "$wgoLen" =
      Just <$> bsGoLenBuiltin ctx callee args
  -- 'sameTVar#' worker application (see Note [Pointer-Equality
  -- Primop Spellings]): the pinned frontend's out-of-line spelling
  -- of the pointer-equality primop; two cells in, unboxed 'Int#' out.
  | isExtFn callee "GHC.Internal.Prim.PtrEq" "sameTVar#" =
      Just <$> sameTVarAppBuiltin args
  -- 'patError' (See Note [Diagnostic Bottoms]): the incomplete-
  -- pattern bottom (@Addr# -> a@); the unboxed message names no
  -- materializable value, so it aborts like 'errorWithoutStackTrace'.
  | isBaseFn callee "GHC.Internal.Control.Exception.Base" "patError" =
      Just <$> patErrorBuiltin args
  -- 'ioError'\/'ioError1'\/'ioException' (see Note [Frozen Call
  -- Stacks and IO Errors]): raising an 'IOException' aborts; the
  -- fragment has no exception handlers, so a taken path traps.
  | isIoErrorFn callee =
      Just <$> ioErrorBuiltin args
  -- 'throwIO' (see Note [Exceptions Are Uncatchable]): raising any
  -- exception aborts; the fragment has no handlers, so a taken
  -- path traps. The payload (dictionaries, exception value, state)
  -- is never lowered, exactly like 'ioError'.
  | isBaseFn callee "GHC.Internal.IO" "throwIO" =
      Just <$> throwIOBuiltin args
  -- 'withFrozenCallStack' (see Note [Frozen Call Stacks and IO
  -- Errors]): the frozen evidence supplies the body's own evidence
  -- argument. Only 'ioError' bodies lower today; anything else
  -- refuses loudly.
  | isBaseFn callee "GHC.Internal.Stack" "withFrozenCallStack" =
      Just <$> withFrozenCallStackBuiltin ctx args
  -- 'Show Integer'\/'Show Natural' precedence worker (see Note
  -- [Integer ShowsPrec Worker]): the pinned '$w$cshowsPrec<N>'
  -- specialization (also used by 'show' and 'showList') renders exact
  -- decimal digits with base's precedence\/parenthesisation rules.
  | isSuffixedBaseFn "GHC.Internal.Show" "$w$cshowsPrec" callee =
      Just <$> showsIntegerBuiltin ctx args
  -- See Note [Buffering Is Write-Through]: buffering is a no-op.
  | isBaseFn callee "GHC.Internal.IO.Handle" "hSetBuffering1" =
      Just <$> hSetBufferingBuiltin ctx args
  -- See Note [CString Unpacking]: string-literal helpers (Latin-1 and
  -- UTF-8, appending and non-appending) unpack a NUL-terminated C
  -- string into a genuine @[Char]@ spine.
  | isBaseFn callee "GHC.Internal.CString" "unpackCString#" =
      Just <$> unpackCStringBuiltin ctx args
  | isBaseFn callee "GHC.Internal.CString" "unpackCStringUtf8#" =
      Just <$> unpackCStringUtf8Builtin ctx args
  | isBaseFn callee "GHC.Internal.CString" "unpackAppendCString#" =
      Just <$> unpackAppendCStringBuiltin ctx args
  | isBaseFn callee "GHC.Internal.CString" "unpackAppendCStringUtf8#" =
      Just <$> unpackAppendCStringUtf8Builtin ctx args
  -- Division error helpers: GHC inserts nullary 'overflowError'\/
  -- 'divZeroError' calls on statically-dead divisor-check branches
  -- ('minBound `div` -1', 'x `div` 0'). The supported kernels never
  -- take those branches (the native oracle proves it); lower them to
  -- the 'mstg.abort' trap so a genuine trigger fails loudly instead
  -- of continuing with a fabricated value. Any argument shape is a
  -- loud refusal.
  | isBaseFn callee "GHC.Internal.Real" "overflowError" =
      Just <$> divErrorBuiltin args
  | isBaseFn callee "GHC.Internal.Real" "divZeroError" =
      Just <$> divErrorBuiltin args
  -- Canonical bignum core (see Note [Canonical Integer Bignum
  -- Lowering]): the exact 'GHC.Internal.Bignum.Integer' entry points
  -- surviving @-O2@ in the canonical suite ('bernoulli',
  -- 'integer-divmod'). Anything else from that module falls through
  -- to the honest 'unknown callee' refusal.
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerAbs" =
      Just <$> integerAbsBuiltin ctx args
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerNegate" =
      Just <$> integerNegateBuiltin ctx args
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerAdd" =
      Just <$> integerAddBuiltin ctx args
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerSub" =
      Just <$> integerSubBuiltin ctx args
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerMul" =
      Just <$> integerMulBuiltin ctx args
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerDiv" =
      Just <$> integerDivBuiltin ctx args
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerMod" =
      Just <$> integerModBuiltin ctx args
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerDivMod" =
      Just <$> integerDivModBuiltin ctx args
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerQuotRem" =
      Just <$> integerQuotRemBuiltin ctx args
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerNe" =
      Just <$> integerNeBuiltin ctx args
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerGe" =
      Just <$> integerGeBuiltin ctx args
  -- Canonical 'Integer' bitwise family (see Note [Canonical Integer
  -- Bignum Lowering]): two's-complement 'and'\/'or'\/'xor' over the
  -- decoded heap values through one shared 'mstg.integerBitwise'
  -- core. Anything else bitwise ('integerComplement', shifts, ...)
  -- falls through to the honest 'unknown callee' refusal.
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerAnd" =
      Just <$> integerBitwiseBuiltin ctx args 0
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerOr" =
      Just <$> integerBitwiseBuiltin ctx args 1
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerXor" =
      Just <$> integerBitwiseBuiltin ctx args 2
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerToInt#" =
      Just <$> integerToIntBuiltin ctx args
  -- 'Word#' to 'Integer' conversion (See Note [Integer From Word]):
  -- one bare word in, one heap 'Integer' out.
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerFromWord#" =
      Just <$> integerFromWordBuiltin ctx args
  -- 'Integer' to bare 'Word#' conversion (see Note [Integer To
  -- Word]): one heap 'Integer' in, low 64 bits out.
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerToWord#" =
      Just <$> integerToWordBuiltin ctx args
  -- Integer power worker (see Note [Canonical Integer Bignum
  -- Lowering]): the strict worker for '(^)' at 'Integer', exact shape
  -- 'Integer -> Int# -> Integer'. Any other arity or exponent
  -- representation falls through to the honest refusal.
  | isBaseFn callee "GHC.Internal.Real" "$w$spowImpl1" =
      Just <$> integerPowBuiltin ctx args
  -- Integer-base @(^)@ with an 'Integer' exponent (see Note
  -- [Integer Big-Exponent Power]): the opaque pinned @USPEC@
  -- specialization. Any other arity or a non-heap argument is a
  -- loud refusal, never a guessed power.
  | isBaseFn callee "GHC.Internal.Real" "powImpl_$spowImpl2" =
      Just <$> powImpl2Builtin ctx args
  -- Unboxed machine-word @(^)@ worker (see Note [Word Power
  -- Worker]); never the @Integer@ helper above.
  | isBaseFn callee "GHC.Internal.Real" "$w$spowImpl" =
      Just <$> wordPowBuiltin ctx args
  -- Specialized 'Ratio Integer' workers (see Note [Canonical Integer
  -- Bignum Lowering]): '$w$s%' (@(%)@), '$w$sreduce' (@reduce@) and
  -- '$w$s$c+' (@(+)@). Anything else from 'GHC.Internal.Real'
  -- ('gcd', 'lcm', 'fromRational', ...) falls through to the honest
  -- refusal.
  | isBaseFn callee "GHC.Internal.Real" "$w$s%" =
      Just <$> ratioPercentBuiltin ctx args
  | isBaseFn callee "GHC.Internal.Real" "$w$sreduce" =
      Just <$> ratioReduceBuiltin ctx args
  | isBaseFn callee "GHC.Internal.Real" "$w$s$c+" =
      Just <$> ratioPlusBuiltin ctx args
  -- 'read @Int' chain (See Note [Read-Int Token Lowering]): the
  -- version-tolerant worker shapes ('$w$sreadNumber<N>',
  -- 'readEither<N>'); anything else falls through. The filter keeps
  -- the digit-suffixed-only match so a partial application of the
  -- real 'readEither' function never miscompiles as a filter.
  | isVersionedBaseFn "GHC.Internal.Read" "$w$sreadNumber" callee =
      Just <$> readNumberBuiltin ctx args
  | isBaseFn callee "GHC.Internal.Text.ParserCombinators.ReadP" "run" =
      Just <$> readRunBuiltin ctx args
  | isSuffixedBaseFn "GHC.Internal.Text.Read" "readEither" callee =
      Just <$> readEitherFullBuiltin ctx args
  -- 'errorWithoutStackTrace' (See Note [Diagnostic Bottoms]): the
  -- message may name an unmaterializable external CAF, so unlike
  -- 'error' the message is never forced or printed; the abort is the
  -- whole observable behavior on the taken path.
  | isBaseFn callee "GHC.Internal.Err" "errorWithoutStackTrace" =
      Just <$> errorNoStackBuiltin args
  -- 'HasCallStack' empty-list error closures (see Note [Empty-List
  -- Error Closures]): 'cycle1' and 'head1' are the unexported
  -- partial-application workers behind 'cycle' and 'head' (see
  -- '--show-iface' evidence at the Note); they take the call stack
  -- and never return, exactly like 'lvl' for 'tail'.
  | isBaseFn callee "GHC.Internal.List" "cycle1" =
      Just <$> emptyListBottomBuiltin args
  | isBaseFn callee "GHC.Internal.List" "head1" =
      Just <$> emptyListBottomBuiltin args
  -- 'Num Int' dictionary methods (See Note [Num Int Methods]): the
  -- pinned '$fNumInt' methods surviving @-O2@ as out-of-line calls
  -- (notably the accumulator step of list-building loops). Each
  -- takes boxed 'Int's and returns a boxed 'Int'.
  | isBaseFn callee "GHC.Internal.Num" "$fNumInt_$c+" =
      Just <$> numIntBinBuiltin BAdd args
  | isBaseFn callee "GHC.Internal.Num" "$fNumInt_$c-" =
      Just <$> numIntBinBuiltin BSub args
  | isBaseFn callee "GHC.Internal.Num" "$fNumInt_$c*" =
      Just <$> numIntBinBuiltin BMul args
  | isBaseFn callee "GHC.Internal.Num" "$fNumInt_$cnegate" =
      Just <$> numIntNegBuiltin args
  | isBaseFn callee "GHC.Internal.Num" "$fNumInt_$cabs" =
      Just <$> numIntAbsBuiltin args
  | isBaseFn callee "GHC.Internal.Num" "$fNumInt_$csignum" =
      Just <$> numIntSignumBuiltin args
  | isBaseFn callee "GHC.Internal.Num" "$fNumInt_$cfromInteger" =
      Just <$> numIntFromIntegerBuiltin ctx args
  -- Class-op dictionary application at @-O0@ (see Note
  -- [Num Int Class-Op Dictionary Application]): @op $fNumInt x y@.
  | Just act <- numIntClassOpBuiltin callee args = Just <$> act
  -- Boxed 'Double'/'Float' arithmetic wrappers (see Note [Boxed
  -- Double Float Methods]): unbox, run the exact IEEE-754 lane,
  -- rebox.
  | isBaseFn callee "GHC.Internal.Float" "plusDouble" =
      Just <$> doubleBinBuiltin BFAdd args
  | isBaseFn callee "GHC.Internal.Float" "minusDouble" =
      Just <$> doubleBinBuiltin BFSub args
  | isBaseFn callee "GHC.Internal.Float" "timesDouble" =
      Just <$> doubleBinBuiltin BFMul args
  | isBaseFn callee "GHC.Internal.Float" "divideDouble" =
      Just <$> doubleBinBuiltin BFDiv args
  | isBaseFn callee "GHC.Internal.Float" "negateDouble" =
      Just <$> doubleNegBuiltin args
  | isBaseFn callee "GHC.Internal.Float" "plusFloat" =
      Just <$> floatBoxedBinBuiltin BFAdd args
  | isBaseFn callee "GHC.Internal.Float" "minusFloat" =
      Just <$> floatBoxedBinBuiltin BFSub args
  | isBaseFn callee "GHC.Internal.Float" "timesFloat" =
      Just <$> floatBoxedBinBuiltin BFMul args
  | isBaseFn callee "GHC.Internal.Float" "divideFloat" =
      Just <$> floatBoxedBinBuiltin BFDiv args
  | isBaseFn callee "GHC.Internal.Float" "negateFloat" =
      Just <$> floatBoxedNegBuiltin args
  -- Boxed power workers (same Note): unbox both, run the exact
  -- 'llvm.pow' core, rebox.
  | isBaseFn callee "GHC.Internal.Float" "powerDouble" =
      Just <$> floatBoxedPowBuiltin "powerDouble" "llvm.pow.f64" TyDouble "D#" args
  | isBaseFn callee "GHC.Internal.Float" "powerFloat" =
      Just <$> floatBoxedPowBuiltin "powerFloat" "llvm.pow.f32" TyFloat "F#" args
  -- Boxed transcendental wrappers over the exact intrinsic core
  -- (same Note): unbox, run the intrinsic, rebox.
  | isBaseFn callee "GHC.Internal.Float" "sqrtDouble" =
      Just <$> floatBoxedUnaryBuiltin "sqrtDouble" "llvm.sqrt.f64" TyDouble "D#" args
  | isBaseFn callee "GHC.Internal.Float" "sinDouble" =
      Just <$> floatBoxedUnaryBuiltin "sinDouble" "llvm.sin.f64" TyDouble "D#" args
  | isBaseFn callee "GHC.Internal.Float" "cosDouble" =
      Just <$> floatBoxedUnaryBuiltin "cosDouble" "llvm.cos.f64" TyDouble "D#" args
  | isBaseFn callee "GHC.Internal.Float" "expDouble" =
      Just <$> floatBoxedUnaryBuiltin "expDouble" "llvm.exp.f64" TyDouble "D#" args
  | isBaseFn callee "GHC.Internal.Float" "logDouble" =
      Just <$> floatBoxedUnaryBuiltin "logDouble" "llvm.log.f64" TyDouble "D#" args
  | isBaseFn callee "GHC.Internal.Float" "fabsDouble" =
      Just <$> floatBoxedUnaryBuiltin "fabsDouble" "llvm.fabs.f64" TyDouble "D#" args
  | isBaseFn callee "GHC.Internal.Float" "sqrtFloat" =
      Just <$> floatBoxedUnaryBuiltin "sqrtFloat" "llvm.sqrt.f32" TyFloat "F#" args
  | isBaseFn callee "GHC.Internal.Float" "sinFloat" =
      Just <$> floatBoxedUnaryBuiltin "sinFloat" "llvm.sin.f32" TyFloat "F#" args
  | isBaseFn callee "GHC.Internal.Float" "cosFloat" =
      Just <$> floatBoxedUnaryBuiltin "cosFloat" "llvm.cos.f32" TyFloat "F#" args
  | isBaseFn callee "GHC.Internal.Float" "expFloat" =
      Just <$> floatBoxedUnaryBuiltin "expFloat" "llvm.exp.f32" TyFloat "F#" args
  | isBaseFn callee "GHC.Internal.Float" "logFloat" =
      Just <$> floatBoxedUnaryBuiltin "logFloat" "llvm.log.f32" TyFloat "F#" args
  | isBaseFn callee "GHC.Internal.Float" "fabsFloat" =
      Just <$> floatBoxedUnaryBuiltin "fabsFloat" "llvm.fabs.f32" TyFloat "F#" args
  -- Boxed transcendental wrappers over the exact libm core (same
  -- Note): unbox, call the like-named C function, rebox.
  | isBaseFn callee "GHC.Internal.Float" "tanDouble" =
      Just <$> floatBoxedLibmBuiltin "tanDouble" "tan" TyDouble "D#" args
  | isBaseFn callee "GHC.Internal.Float" "asinDouble" =
      Just <$> floatBoxedLibmBuiltin "asinDouble" "asin" TyDouble "D#" args
  | isBaseFn callee "GHC.Internal.Float" "acosDouble" =
      Just <$> floatBoxedLibmBuiltin "acosDouble" "acos" TyDouble "D#" args
  | isBaseFn callee "GHC.Internal.Float" "atanDouble" =
      Just <$> floatBoxedLibmBuiltin "atanDouble" "atan" TyDouble "D#" args
  | isBaseFn callee "GHC.Internal.Float" "sinhDouble" =
      Just <$> floatBoxedLibmBuiltin "sinhDouble" "sinh" TyDouble "D#" args
  | isBaseFn callee "GHC.Internal.Float" "coshDouble" =
      Just <$> floatBoxedLibmBuiltin "coshDouble" "cosh" TyDouble "D#" args
  | isBaseFn callee "GHC.Internal.Float" "tanhDouble" =
      Just <$> floatBoxedLibmBuiltin "tanhDouble" "tanh" TyDouble "D#" args
  | isBaseFn callee "GHC.Internal.Float" "asinhDouble" =
      Just <$> floatBoxedLibmBuiltin "asinhDouble" "asinh" TyDouble "D#" args
  | isBaseFn callee "GHC.Internal.Float" "acoshDouble" =
      Just <$> floatBoxedLibmBuiltin "acoshDouble" "acosh" TyDouble "D#" args
  | isBaseFn callee "GHC.Internal.Float" "atanhDouble" =
      Just <$> floatBoxedLibmBuiltin "atanhDouble" "atanh" TyDouble "D#" args
  | isBaseFn callee "GHC.Internal.Float" "expm1Double" =
      Just <$> floatBoxedLibmBuiltin "expm1Double" "expm1" TyDouble "D#" args
  | isBaseFn callee "GHC.Internal.Float" "log1pDouble" =
      Just <$> floatBoxedLibmBuiltin "log1pDouble" "log1p" TyDouble "D#" args
  | isBaseFn callee "GHC.Internal.Float" "tanFloat" =
      Just <$> floatBoxedLibmBuiltin "tanFloat" "tanf" TyFloat "F#" args
  | isBaseFn callee "GHC.Internal.Float" "asinFloat" =
      Just <$> floatBoxedLibmBuiltin "asinFloat" "asinf" TyFloat "F#" args
  | isBaseFn callee "GHC.Internal.Float" "acosFloat" =
      Just <$> floatBoxedLibmBuiltin "acosFloat" "acosf" TyFloat "F#" args
  | isBaseFn callee "GHC.Internal.Float" "atanFloat" =
      Just <$> floatBoxedLibmBuiltin "atanFloat" "atanf" TyFloat "F#" args
  | isBaseFn callee "GHC.Internal.Float" "sinhFloat" =
      Just <$> floatBoxedLibmBuiltin "sinhFloat" "sinhf" TyFloat "F#" args
  | isBaseFn callee "GHC.Internal.Float" "coshFloat" =
      Just <$> floatBoxedLibmBuiltin "coshFloat" "coshf" TyFloat "F#" args
  | isBaseFn callee "GHC.Internal.Float" "tanhFloat" =
      Just <$> floatBoxedLibmBuiltin "tanhFloat" "tanhf" TyFloat "F#" args
  | isBaseFn callee "GHC.Internal.Float" "asinhFloat" =
      Just <$> floatBoxedLibmBuiltin "asinhFloat" "asinhf" TyFloat "F#" args
  | isBaseFn callee "GHC.Internal.Float" "acoshFloat" =
      Just <$> floatBoxedLibmBuiltin "acoshFloat" "acoshf" TyFloat "F#" args
  | isBaseFn callee "GHC.Internal.Float" "atanhFloat" =
      Just <$> floatBoxedLibmBuiltin "atanhFloat" "atanhf" TyFloat "F#" args
  | isBaseFn callee "GHC.Internal.Float" "expm1Float" =
      Just <$> floatBoxedLibmBuiltin "expm1Float" "expm1f" TyFloat "F#" args
  | isBaseFn callee "GHC.Internal.Float" "log1pFloat" =
      Just <$> floatBoxedLibmBuiltin "log1pFloat" "log1pf" TyFloat "F#" args
  -- Boxed 'Double'/'Float' comparisons (same Note): unbox, run the
  -- ordered 'FCmp' predicate, select the shared 'Bool' objects.
  | isBaseFn callee "GHC.Internal.Float" "gtDouble" =
      Just <$> floatBoxedCmpBuiltin ctx TyDouble "Double" FCmpOgt args
  | isBaseFn callee "GHC.Internal.Float" "geDouble" =
      Just <$> floatBoxedCmpBuiltin ctx TyDouble "Double" FCmpOge args
  | isBaseFn callee "GHC.Internal.Float" "ltDouble" =
      Just <$> floatBoxedCmpBuiltin ctx TyDouble "Double" FCmpOlt args
  | isBaseFn callee "GHC.Internal.Float" "leDouble" =
      Just <$> floatBoxedCmpBuiltin ctx TyDouble "Double" FCmpOle args
  | isBaseFn callee "GHC.Internal.Float" "gtFloat" =
      Just <$> floatBoxedCmpBuiltin ctx TyFloat "Float" FCmpOgt args
  | isBaseFn callee "GHC.Internal.Float" "geFloat" =
      Just <$> floatBoxedCmpBuiltin ctx TyFloat "Float" FCmpOge args
  | isBaseFn callee "GHC.Internal.Float" "ltFloat" =
      Just <$> floatBoxedCmpBuiltin ctx TyFloat "Float" FCmpOlt args
  | isBaseFn callee "GHC.Internal.Float" "leFloat" =
      Just <$> floatBoxedCmpBuiltin ctx TyFloat "Float" FCmpOle args
  | isBaseFn callee "GHC.Internal.Classes" "eqDouble" =
      Just <$> floatBoxedCmpBuiltin ctx TyDouble "Double" FCmpOeq args
  | isBaseFn callee "GHC.Internal.Classes" "eqFloat" =
      Just <$> floatBoxedCmpBuiltin ctx TyFloat "Float" FCmpOeq args
  -- Unboxed 'Integer' comparisons (see Note [Canonical Integer
  -- Bignum Lowering]): the '#' family ('integerNe#', 'integerGe#',
  -- and siblings) takes two heap 'Integer's and returns a bare
  -- 'Int#' 0\/1, unlike the boxed 'Bool' family above.
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerEq#" =
      Just <$> integerNeHashBuiltin ctx args ICmpEq
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerNe#" =
      Just <$> integerNeHashBuiltin ctx args ICmpNe
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerLt#" =
      Just <$> integerNeHashBuiltin ctx args ICmpSlt
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerLe#" =
      Just <$> integerNeHashBuiltin ctx args ICmpSle
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerGt#" =
      Just <$> integerNeHashBuiltin ctx args ICmpSgt
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerGe#" =
      Just <$> integerNeHashBuiltin ctx args ICmpSge
  -- Unboxed 'Integer' division pairs: 'integerQuotRem#' and
  -- 'integerDivMod#' return '(# Integer, Integer #)' through the
  -- shared 'mstg.integerDivModQR' core (truncated versus floored by
  -- flag), repackaged as the two-lane struct the 'MultiAlt' use
  -- site unwraps lane by lane, exactly like the boxed pair.
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerQuotRem#" =
      Just <$> integerDivQRBuiltin ctx args False Nothing
  | isBaseFn callee "GHC.Internal.Bignum.Integer" "integerDivMod#" =
      Just <$> integerDivQRBuiltin ctx args True Nothing
  -- List append (See Note [List Append]): the general @[a]@ spine
  -- append surviving @-O2@ in library error-message code (notably
  -- 'bytestring' bounds errors built from 'itos' fragments).
  | isBaseFn callee "GHC.Internal.Base" "++" =
      Just <$> appendBuiltin ctx args
  -- 'ForeignPtr' finalizer workers (see Note [ForeignPtr
  -- Finalizers]): adding a Haskell finalizer and running a
  -- finalizer list synchronously. Anything else from that module
  -- ('mallocForeignPtrBytes', 'withForeignPtr' internals that need
  -- addresses, ...) falls through to the honest refusal.
  | isBaseFn callee "GHC.Internal.ForeignPtr" "$waddForeignPtrConcFinalizer" =
      Just <$> addForeignPtrFinalizerBuiltin ctx args
  | isBaseFn callee "GHC.Internal.ForeignPtr" "addForeignPtrConcFinalizer2" =
      Just <$> runForeignPtrFinalizersBuiltin ctx args
  -- Linked container workers (see Note [External Linked Callees]):
  -- out-of-line 'containers' operations surviving @-O2@, dispatched
  -- by (module, name) with the pinned unit ignored (see 'isExtFn').
  -- Each is a complete general implementation of its operation over
  -- the real heap layout, never a benchmark special case; anything
  -- outside the exact admitted shape refuses loudly.
  | isExtFn callee "Data.IntMap.Strict.Internal" "insertWithKey" =
      Just <$> intMapInsertWithKeyBuiltin ctx callee args
  | isExtFn callee "Data.IntMap.Strict.Internal" "$winsert" =
      Just <$> intMapWInsertBuiltin ctx callee args
  | isExtFn callee "Data.IntMap.Strict.Internal" "fromList1" =
      Just <$> intMapFromList1Builtin ctx callee args
  | isExtFn callee "Data.IntMap.Internal" "$wgo" =
      Just <$> intMapSizeBuiltin ctx callee args
  | isExtFn callee "Data.IntMap.Internal" "toAscList" =
      Just <$> intMapToAscListBuiltin ctx callee args
  | isExtFn callee "GHC.Internal.Classes" "$fEqList_$s$c==1" =
      Just <$> eqListBuiltin ctx callee args
  | isExtFn callee "GHC.Internal.Classes" "$fOrdList_$s$ccompare1" =
      Just <$> ordListCompareBuiltin ctx callee args
  | isBaseFn callee "GHC.Internal.Classes" "eqInt" =
      Just <$> eqIntBuiltin ctx args
  | isBaseFn callee "GHC.Internal.Data.OldList" "unlines" =
      Just <$> unlinesBuiltin ctx callee args
  | isBaseFn callee "GHC.Internal.Data.OldList" "words" =
      Just <$> wordsBuiltin ctx callee args
  | isBaseFn callee "GHC.Internal.List" "$wlength" =
      Just <$> lengthBuiltin ctx args
  | isExtFn callee "Data.ByteString.Internal.Type" "$fMonoidByteString1" =
      Just <$> bsEmptyBuiltin ctx callee args
  | isExtFn callee "Data.ByteString.Internal.Type" "empty" =
      Just <$> bsEmptyBuiltin ctx callee args
  | otherwise = pure Nothing

-- | Division error helpers (see 'lowerBuiltinApp' and Note [Diagnostic
-- Bottoms]): trap the dead branch and continue in a fresh block with
-- a dead 'undef' value (the 'mstg.abort' call is 'noreturn', so the
-- value never observes).
divErrorBuiltin :: [AstArg] -> M (LlvmValue, LlvmType)
divErrorBuiltin args = case args of
  [] -> do
    _ <- emit
      (ICall TailNone CCFast (TyFun TyVoid [] False)
        (ValGlobal "mstg.abort") [] [])
    _ <- emit IUnreachable
    cont <- fresh "diverr.cont"
    beginBlock cont
    pure (ValConstTy TyPtr ConstUndef, TyPtr)
  _ -> lowerFail
    "MstgToLlvmBitcode: div error helper takes no arguments"

-- | Lower an argument expected to be a heap object and force it.
-- Anything else is a loud refusal (never invent a pointer).
forceHeapArg :: AstArg -> M LlvmValue
forceHeapArg arg = do
  (val, ty) <- lowerArg arg
  case ty of
    TyPtr -> forceObj val
    _ -> lowerFail
      "MstgToLlvmBitcode: builtin needs a heap object argument"

-- | Lower an argument expected to hold an unboxed 64-bit integer,
-- forcing and unboxing one 'I#'/'W#' level for boxed values.
unboxMachineInt :: Ctx -> Integer -> (LlvmValue, LlvmType) -> M LlvmValue
unboxMachineInt _ctx wantTag (val, ty) = case ty of
  TyInt 64 -> pure val
  TyPtr -> do
    obj <- forceObj val
    tag <- loadTag obj
    isWant <- emitV (ICmp ICmpEq i64 tag (intConst i64 wantTag))
    tBad <- fresh "unbox.bad"
    tOk <- fresh "unbox.ok"
    tJoin <- fresh "unbox.join"
    _ <- emit (ICondBr isWant tOk tBad)
    beginBlock tBad
    trapHere
    beginBlock tOk
    w <- loadWord obj 0
    _ <- emit (IBr tJoin)
    beginBlock tJoin
    pure w
  _ ->
    lowerFail
      "MstgToLlvmBitcode: integer builtin needs Int#/Word# (or box)"

-- | Refuse unless a forced heap object is a @[Char]@ spine head.
checkListHead :: RtTags -> LlvmValue -> M ()
checkListHead tags obj = do
  tag <- loadTag obj
  isNil <- emitV (ICmp ICmpEq i64 tag (intConst i64 (rtNil tags)))
  isCons <- emitV (ICmp ICmpEq i64 tag (intConst i64 (rtCons tags)))
  ok <- emitV (IBinop BOr [] (TyInt 1) isNil isCons)
  tBad <- fresh "lst.bad"
  tOk <- fresh "lst.ok"
  _ <- emit (ICondBr ok tOk tBad)
  beginBlock tBad
  trapHere
  beginBlock tOk

-- | @itos n rest@ (and its specialized copy): exact decimal digits.
itosBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
itosBuiltin ctx args = case args of
  [nArg, restArg] -> do
    tags <- resolveRtTags ctx
    nVal <- lowerArg nArg
    n <- unboxMachineInt ctx (rtIBox tags) nVal
    rest <- forceHeapArg restArg
    checkListHead tags rest
    v <- emitV
      (ICall TailNone CCFast (TyFun TyPtr [i64, TyPtr] False)
        (ValGlobal "mstg.itos") [n, rest] [])
    pure (v, TyPtr)
  _ -> lowerFail "MstgToLlvmBitcode: itos needs 2 args"

-- | @showWord w rest@: exact decimal digits for 'Word#'.
showWordBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
showWordBuiltin ctx args = case args of
  [wArg, restArg] -> do
    tags <- resolveRtTags ctx
    wVal <- lowerArg wArg
    w <- unboxMachineInt ctx (rtWBox tags) wVal
    rest <- forceHeapArg restArg
    checkListHead tags rest
    v <- emitV
      (ICall TailNone CCFast (TyFun TyPtr [i64, TyPtr] False)
        (ValGlobal "mstg.showWord") [w, rest] [])
    pure (v, TyPtr)
  _ -> lowerFail "MstgToLlvmBitcode: showWord needs 2 args"

-- Note [Integer ShowsPrec Worker]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Pinned base compiles 'Show Integer' (and 'Show Natural' for big
-- values, plus 'show'\/'showList' which delegate) to the shared
-- worker @$w$cshowsPrec<N> :: Int# -> Integer -> [Char] -> [Char]@
-- (verified in the pinned interface files: the number varies per
-- module specialization census, hence the digit-suffixed match, and
-- 'Int' calls compile to direct 'itos' instead, so the worker only
-- ever carries 'Integer' values in the supported fragment). Its
-- semantics, read off the worker unfolding:
--
-- * @IS i@: 'itos' digits; a negative value with precedence above 6
--   parenthesizes (@(-5)@), otherwise renders bare (@-5@).
-- * @IP@: decimal digits of the magnitude, no sign.
-- * @IN@: @-@ plus decimal digits of the magnitude, parenthesized
--   when the precedence exceeds 6.
-- * zero (always @IS 0@ by the encoder) renders @0@.
--
-- 'showsIntegerBuiltin' takes a bare 'Int#' precedence (literal or
-- variable; anything else refuses), a heap 'Integer' (forcing the
-- argument, like every other bignum entry point) and a '[Char]'
-- tail (forced and head-checked, like 'itos'), and calls the
-- per-module 'mstg.showsInteger' helper. A non-heap second argument
-- refuses at compile time, so an 'Int'-shaped worker can never
-- misroute here; a heap object that is not an 'Integer' traps at
-- runtime in 'intDecode' (fail-closed, never a fabricated spine;
-- that shape never compiled before this entry existed, so no
-- previously-passing program changes behavior).
--
-- 'mstg.showsInteger' mirrors the worker exactly: single-limb values
-- go through the exact 'mstg.itos' core (including 'minBound');
-- multi-limb magnitudes render most-significant group first via
-- 'mstg.showsGroups' (repeated 'integerQuotRem' against @10^18@,
-- exactly base's chunking), each following group zero-padded to 18
-- digits ('mstg.showsPad18': digit count plus 'mstg.zerosFill'
-- ahead of 'mstg.itos', since 'itos' renders no leading zeros).
-- See Note [Integer ShowsPrec Worker] at 'showsIntegerBuiltin',
-- 'emitShowsIntegerHelp', 'emitShowsGroupsHelp' and
-- 'emitShowsPad18Help'.

-- | @$w$cshowsPrec prec int tail@: exact decimal 'Integer' rendering
-- with base's precedence\/parenthesisation rules (see Note [Integer
-- ShowsPrec Worker]). The precedence arrives bare ('Int#'); the
-- 'Integer' and the tail arrive as heap objects. Any other shape
-- refuses loudly.
-- See Note [Integer ShowsPrec Worker].
showsIntegerBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
showsIntegerBuiltin ctx args = case args of
  [precArg, intArg, tailArg] -> do
    intTags <- resolveIntTags ctx
    ensureIntegerCore intTags
    (precVal, precTy) <- lowerArg precArg
    prec <- case precTy of
      TyInt 64 -> pure precVal
      _ -> lowerFail
        "MstgToLlvmBitcode: $cshowsPrec needs a bare Int# precedence"
    intObj <- forceHeapArg intArg
    tags <- resolveRtTags ctx
    tailObj <- forceHeapArg tailArg
    checkListHead tags tailObj
    ensureHelper "mstg.showsInteger" (emitShowsIntegerHelp intTags)
    ensureHelper "mstg.showsGroups" (emitShowsGroupsHelp intTags)
    ensureHelper "mstg.showsPad18" emitShowsPad18Help
    ensureHelper "mstg.countDigits" emitCountDigitsHelp
    v <- emitV
      (ICall TailNone CCFast (TyFun TyPtr [i64, TyPtr, TyPtr] False)
        (ValGlobal "mstg.showsInteger") [prec, intObj, tailObj] [])
    pure (v, TyPtr)
  _ -> lowerFail "MstgToLlvmBitcode: $cshowsPrec needs precedence, Integer and tail"

-- Note [Boxed Word Byte Swaps]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'GHC.Internal.Word.byteSwap16/32/64' are the boxed entry points
-- behind 'Data.Word.byteSwap16/32/64' (and the 'NOINLINE'-wrapped
-- call sites '-O2' leaves behind): each takes one boxed fixed-width
-- word ('W16#'/'W32#'/'W64#') and returns the byte-reversed box.
-- The lowering unboxes by constructor tag (the same tag-checked
-- 'unboxMachineInt' every other machine-word builtin uses),
-- truncates to the named width, calls the matching @llvm.bswap.iN@
-- intrinsic (the same declaration 'noteBswap' records for the
-- 'byteSwapN#' primop family, so the declaration is emitted exactly
-- once), zero-extends back to the word lane ('coerceWord': the
-- swapped value is unsigned, so sign extension would corrupt bit
-- @w-1@), and allocates the result box with the input's constructor
-- tag. Any other arity, a missing constructor entry, or a non-word
-- argument is a loud refusal, never a guessed box.
byteSwapWordBuiltin :: Ctx -> [AstArg] -> Int -> M (LlvmValue, LlvmType)
byteSwapWordBuiltin ctx args w = case args of
  [xArg] -> do
    tag <- boxTagFor ("W" ++ show w ++ "#") ("cannot box byteSwap" ++ show w)
    xVal <- lowerArg xArg
    x <- unboxMachineInt ctx tag xVal
    noteBswap w
    let narrow = TyInt w
    xn <- coerceTo (x, i64) narrow
    let bswapTy = TyFun narrow [narrow] False
    swapped <-
      emitV
        (ICall TailNone CCC bswapTy
          (ValGlobal ("llvm.bswap.i" ++ show w)) [xn] [])
    out <- coerceWord (swapped, narrow)
    allocObject (intConst i64 tag) [(out, i64)]
  _ -> lowerFail
    "MstgToLlvmBitcode: byteSwapN needs 1 word argument"

-- Note [Word64 Bits Methods]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'GHC.Internal.Word.$fBitsWord64_$cpopCount' is the pinned 'Bits'
-- dictionary method behind 'Data.Bits.popCount' at 'Word64', and
-- '$fFiniteBitsWord64_$ccountLeadingZeros' /
-- '$ccountTrailingZeros' are the pinned 'FiniteBits' dictionary
-- methods behind 'Data.Bits.countLeadingZeros' and
-- 'countTrailingZeros' at 'Word64' (and the 'NOINLINE'-wrapped call
-- sites '-O2' leaves behind): each takes one boxed 'W64#' and
-- returns a boxed 'Int'. The lowering unboxes by constructor tag
-- (the same tag-checked 'unboxMachineInt' every other machine-word
-- builtin uses), calls the matching width-exact @llvm.ctpop.i64@\/
-- @llvm.ctlz.i64@\/@llvm.cttz.i64@ intrinsic (the declaration
-- 'noteIntrinsic' records, so it is emitted exactly once; the
-- @is_zero_undef@ lane is pinned to false, matching the pinned
-- oracle: counts of zero are the width, never poison), and boxes the
-- 'i64' count with the shared 'I#' box. Any other arity, a missing
-- 'W64#' entry, or a non-word argument is a loud refusal, never a
-- guessed count.
bitsWord64Builtin :: Ctx -> [AstArg] -> UsedIntrinsic -> M (LlvmValue, LlvmType)
bitsWord64Builtin ctx args intr = case args of
  [xArg] -> do
    tag <- boxTagFor "W64#" "cannot unbox Bits/FiniteBits Word64 method"
    xVal <- lowerArg xArg
    x <- unboxMachineInt ctx tag xVal
    v <- case intr of
      ICtpop -> do
        noteIntrinsic ICtpop
        emitV
          (ICall TailNone CCC (TyFun i64 [i64] False)
            (ValGlobal "llvm.ctpop.i64") [x] [])
      ICtlz -> countIntrinsic "llvm.ctlz.i64" ICtlz x
      ICttz -> countIntrinsic "llvm.cttz.i64" ICttz x
      IBswap _ -> lowerFail
        "MstgToLlvmBitcode: internal: byteSwap is not a Bits count method"
    (boxed, _) <- boxInt (v, i64)
    pure (boxed, TyPtr)
  _ -> lowerFail
    "MstgToLlvmBitcode: Bits/FiniteBits Word64 method needs 1 word argument"
  where
    countIntrinsic name note x = do
      noteIntrinsic note
      let flag = ValConst (ConstInt (TyInt 1) 0)
      emitV
        (ICall TailNone CCC (TyFun i64 [i64, TyInt 1] False)
          (ValGlobal name) [x, flag] [])

-- Note [List Length Worker]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'GHC.Internal.List.$wlenAcc' is the strict worker behind
-- 'length': @[a] -> 'Int#' -> 'Int#'@, the exact shape GHC's
-- worker/wrapper split leaves behind for monomorphic 'length' at
-- any element type. The lowering forces the spine, checks the
-- list head (the same 'checkListHead' every other list builtin
-- uses), and calls the per-module @mstg.lenAcc@ helper, which walks
-- the spine with direct self-recursion (the supported fragment's
-- rule for tail recursion, exactly like 'mstg.revAppend'), forcing
-- each tail and trapping loudly on a malformed spine instead of
-- returning a fabricated count. The accumulator arrives bare (the
-- worker takes unboxed values by construction); anything else is a
-- loud refusal. Wrapping 'add' is exact for GHC's unchecked
-- accumulator step.
lenAccBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
lenAccBuiltin ctx args = case args of
  [xsArg, accArg] -> do
    tags <- resolveRtTags ctx
    xs <- forceHeapArg xsArg
    checkListHead tags xs
    (av, at) <- lowerArg accArg
    case at of
      TyInt 64 -> do
        ensureHelper "mstg.lenAcc" (emitLenAccHelp tags)
        v <- emitV
          (ICall TailNone CCFast (TyFun i64 [TyPtr, i64] False)
            (ValGlobal "mstg.lenAcc") [xs, av] [])
        pure (v, i64)
      _ -> lowerFail
        "MstgToLlvmBitcode: $wlenAcc needs a bare Int# accumulator"
  _ -> lowerFail
    "MstgToLlvmBitcode: $wlenAcc needs a spine and an Int# accumulator"

-- Note [List Tail Empty]
-- ~~~~~~~~~~~~~~~~~~~~~~~
-- 'GHC.Internal.List.lvl' is the pinned-base (9.14) full-laziness
-- floater for the 'tail []' error closure: 'tail' unfolds to
-- @case xs of { [] -> lvl @a cs; ... }@ and 'lvl ::
-- 'HasCallStack' => [a]@ takes the call stack ('--show-iface'
-- evidence: @lvl :: HasCallStack => [a]@, arity 1). Entering it
-- means the pinned oracle raises (exiting nonzero), so the lowering
-- traps loudly instead of returning a fabricated list. Any other
-- arity is a loud refusal, never a guessed closure.
tailEmptyBuiltin :: [AstArg] -> M (LlvmValue, LlvmType)
tailEmptyBuiltin args = case args of
  [_csArg] -> do
    _ <- emit
      (ICall TailNone CCFast (TyFun TyVoid [] False)
        (ValGlobal "mstg.abort") [] [])
    _ <- emit IUnreachable
    cont <- fresh "tailempty.cont"
    beginBlock cont
    pure (ValConstTy TyPtr ConstUndef, TyPtr)
  _ -> lowerFail
    "MstgToLlvmBitcode: tail-empty closure needs 1 call-stack argument"

-- Note [Empty-List Error Closures]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Pinned base (9.14) keeps unexported @HasCallStack@ workers behind
-- the partial list functions ('--show-iface' evidence:
-- @cycle1 :: HasCallStack => [a]@, arity 1;
-- @head1 :: HasCallStack => a@, arity 1): 'cycle' unfolds to
-- @case xs of { [] -> cycle1 cs; ... }@ and 'head' to
-- @case xs of { [] -> head1 cs; ... }@. Entering one means the
-- pinned oracle raises (exiting nonzero), so the lowering traps
-- loudly instead of returning a fabricated value, exactly like
-- 'lvl' (See Note [List Tail Empty]). Any other arity is a loud
-- refusal, never a guessed closure.
-- See Note [Empty-List Error Closures] at 'emptyListBottomBuiltin'.
emptyListBottomBuiltin :: [AstArg] -> M (LlvmValue, LlvmType)
emptyListBottomBuiltin args = case args of
  [_csArg] -> do
    _ <- emit
      (ICall TailNone CCFast (TyFun TyVoid [] False)
        (ValGlobal "mstg.abort") [] [])
    _ <- emit IUnreachable
    cont <- fresh "emptylist.cont"
    beginBlock cont
    pure (ValConstTy TyPtr ConstUndef, TyPtr)
  _ -> lowerFail
    "MstgToLlvmBitcode: empty-list closure needs 1 call-stack argument"

-- Note [List Append]
-- ~~~~~~~~~~~~~~~~~~
-- The general @[a]@ spine append ('GHC.Internal.Base.++') survives
-- @-O2@ in library error-message code (notably 'bytestring' bounds
-- errors built from 'itos' fragments). It lowers through one shared
-- per-module @mstg.append@ helper with direct self-recursion (the
-- supported fragment's rule for tail recursion, exactly like
-- 'mstg.revAppend'): @[]@ yields the second spine, a cons cell
-- copies its lazy head pointer verbatim (never forced, so element
-- thunks stay lazy exactly like base) ahead of the recursion, and a
-- malformed spine traps loudly instead of returning a fabricated
-- list. The copy is spine-strict (the helper recurses eagerly):
-- error-message spines are finite by construction, and an infinite
-- first spine diverges where native @++@ answers prefix queries
-- lazily (documented boundary, never a silent value).
-- See Note [List Append] at 'appendBuiltin' and 'emitAppendHelp'.
--
-- | @xs ++ ys@: spine-strict append through the shared helper.
appendBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
appendBuiltin ctx args = case args of
  [xsArg, ysArg] -> do
    tags <- resolveRtTags ctx
    xs <- forceHeapArg xsArg
    (ysVal, ysTy) <- lowerArg ysArg
    ys <- coerceTo (ysVal, ysTy) TyPtr
    ensureHelper "mstg.append" (emitAppendHelp tags)
    v <- emitV
      (ICall TailNone CCFast (TyFun TyPtr [TyPtr, TyPtr] False)
        (ValGlobal "mstg.append") [xs, ys] [])
    pure (v, TyPtr)
  _ -> lowerFail "MstgToLlvmBitcode: ++ needs 2 spines"

-- | @mstg.append(xs, ys) -> ptr@: spine-strict append (see Note
-- [List Append]). Direct self-recursion, never native nose
-- recursion depth: each level copies one cons cell, so the native
-- stack grows with the first spine exactly like the @C@ stack
-- would for a hand-rolled loop-free append; long error-message
-- spines are short by construction.
emitAppendHelp :: RtTags -> M ()
emitAppendHelp tags = do
  let name = "mstg.append"
  ((), blocks, _) <- withFuncBody (name ++ ".entry") [] $ do
    let xs = ValArg 0
        ys = ValArg 1
    obj <- forceObj xs
    tag <- loadTag obj
    isNil <- emitV (ICmp ICmpEq i64 tag (intConst i64 (rtNil tags)))
    tNil <- fresh "append.nil"
    tCons <- fresh "append.cons"
    tBad <- fresh "append.bad"
    _ <- emit (ICondBr isNil tNil tCons)
    beginBlock tBad
    trapHere
    beginBlock tNil
    _ <- emit (IRet (Just (TyPtr, ys)))
    beginBlock tCons
    isCons <- emitV (ICmp ICmpEq i64 tag (intConst i64 (rtCons tags)))
    tGo <- fresh "append.go"
    _ <- emit (ICondBr isCons tGo tBad)
    beginBlock tGo
    h <- loadPtr obj 0
    t <- loadPtr obj 1
    rest <- emitV
      (ICall TailNone CCFast (TyFun TyPtr [TyPtr, TyPtr] False)
        (ValGlobal "mstg.append") [t, ys] [])
    out <- consCell (rtCons tags) (h, TyPtr) (rest, TyPtr)
    _ <- emit (IRet (Just (TyPtr, out)))
    pure ()
  checkBlocks blocks
  addFunc (mkFunc name LInternal CCFast TyPtr [(TyPtr, []), (TyPtr, [])] [] [] blocks)

-- Note [ForeignPtr Finalizers]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The pinned base represents a plain 'ForeignPtr' as
-- @PlainForeignPtr@ of a 'MutVar' holding the finalizer state
-- (@NoFinalizers@, @CFinalizers@, @HaskellFinalizers@): adding a
-- Haskell finalizer ('$waddForeignPtrConcFinalizer') reads the
-- state, conses the action ahead (a @CFinalizers@ cell refuses
-- loudly, mirroring base's no-mixing error), and writes the new
-- state back. Single-threaded cells admit no interleaving, so the
-- read-then-write is observably atomic. Running a finalizer list
-- ('addForeignPtrConcFinalizer2') walks the spine and applies each
-- 'IO ()' action to the state through the shared generic-apply
-- dispatch (See Note [First-Class Function Values]): heads are
-- ordinary outlined functions, so the true callee always survives
-- the registry filter while same-shaped impostors drop out. The
-- unit result is the shared @()@ global (actions return it too).
-- A malformed spine or a non-function list element traps loudly;
-- 'CFinalizers' execution and automatic collection need a real
-- collector ('finalizeWeak#' traps, see Note [Stable Pointers
-- Without a Collector]) -- explicit 'finalizeForeignPtr' runs only
-- the synchronous Haskell path. See Note [ForeignPtr Finalizers]
-- at 'addForeignPtrFinalizerBuiltin',
-- 'runForeignPtrFinalizersBuiltin' and 'unitObject'.
--
-- | Add one Haskell finalizer to a plain 'ForeignPtr'
-- ('$waddForeignPtrConcFinalizer'): @ForeignPtrContents -> IO ()
-- -> State# -> State#@. Returns the incoming state token (like
-- 'touch#': the 'MkSolo#' use site binds nothing).
addForeignPtrFinalizerBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
addForeignPtrFinalizerBuiltin ctx args = case args of
  [contentsArg, finArg, sArg] -> do
    contents <- forceHeapArg contentsArg
    (finVal, finTy) <- lowerArg finArg
    fin <- coerceTo (finVal, finTy) TyPtr
    (sVal, sTy) <- lowerArg sArg
    plainTag <- fst <$> findCon ctx (conIdent "GHC.Internal.ForeignPtr" "PlainForeignPtr")
    noFinTag <- fst <$> findCon ctx (conIdent "GHC.Internal.ForeignPtr" "NoFinalizers")
    cFinTag <- fst <$> findCon ctx (conIdent "GHC.Internal.ForeignPtr" "CFinalizers")
    haskTag <- fst <$> findCon ctx (conIdent "GHC.Internal.ForeignPtr" "HaskellFinalizers")
    tags <- resolveRtTags ctx
    tag <- loadTag contents
    isPlain <- emitV (ICmp ICmpEq i64 tag (intConst i64 plainTag))
    tPlain <- fresh "addfin.plain"
    tBad <- fresh "addfin.bad"
    _ <- emit (ICondBr isPlain tPlain tBad)
    beginBlock tBad
    trapHere
    beginBlock tPlain
    mvar <- loadPtr contents 0
    cur <- emitV (ILoad TyPtr mvar Nothing False)
    curObj <- forceObj cur
    curTag <- loadTag curObj
    isNo <- emitV (ICmp ICmpEq i64 curTag (intConst i64 noFinTag))
    tNo <- fresh "addfin.no"
    tHas <- fresh "addfin.has"
    tJoin <- fresh "addfin.join"
    _ <- emit (ICondBr isNo tNo tHas)
    beginBlock tNo
    (nilObj, _) <- allocObject (intConst i64 (rtNil tags)) []
    cellNo <- consCell (rtCons tags) (fin, TyPtr) (nilObj, TyPtr)
    (newNo, _) <- allocObject (intConst i64 haskTag) [(cellNo, TyPtr)]
    _ <- emit (IStore newNo mvar Nothing False)
    _ <- emit (IBr tJoin)
    beginBlock tHas
    isC <- emitV (ICmp ICmpEq i64 curTag (intConst i64 cFinTag))
    tC <- fresh "addfin.c"
    tHask <- fresh "addfin.hask"
    _ <- emit (ICondBr isC tC tHask)
    beginBlock tC
    trapHere
    beginBlock tHask
    oldList <- loadPtr curObj 0
    cellHask <- consCell (rtCons tags) (fin, TyPtr) (oldList, TyPtr)
    (newHask, _) <- allocObject (intConst i64 haskTag) [(cellHask, TyPtr)]
    _ <- emit (IStore newHask mvar Nothing False)
    _ <- emit (IBr tJoin)
    beginBlock tJoin
    pure (sVal, sTy)
  _ -> lowerFail
    "MstgToLlvmBitcode: $waddForeignPtrConcFinalizer needs contents, finalizer and state"

-- | Run one Haskell finalizer list ('addForeignPtrConcFinalizer2'):
-- @[IO ()] -> State# -> (# State#, () #)@. The per-module
-- @mstg.runFinalizers@ helper walks the spine with direct
-- self-recursion (the supported fragment's rule, exactly like
-- 'mstg.append'): @[]@ yields the shared @()@ global, a cons cell
-- runs its head action on the state through generic-apply dispatch
-- pinned to a lifted result (heads are ordinary outlined functions,
-- so the true callee always survives the registry filter) before
-- recursing on the tail, and a malformed spine traps loudly. The
-- call site repackages the result as the single-field struct the
-- 'MkSolo#' use site unwraps.
runForeignPtrFinalizersBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
runForeignPtrFinalizersBuiltin ctx args = case args of
  [listArg, sArg] -> do
    xs <- forceHeapArg listArg
    (sVal, sTy) <- lowerArg sArg
    s <- case sTy of
      TyInt 64 -> pure sVal
      _ -> pure voidDummy
    ensureHelper "mstg.runFinalizers" (emitRunFinHelp ctx)
    v <- emitV
      (ICall TailNone CCFast (TyFun TyPtr [TyPtr, i64] False)
        (ValGlobal "mstg.runFinalizers") [xs, s] [])
    buildStruct [TyPtr] [(v, TyPtr)]
  _ -> lowerFail
    "MstgToLlvmBitcode: addForeignPtrConcFinalizer2 needs a finalizer list and state"

-- | @mstg.runFinalizers(xs, s) -> ptr@: run one Haskell finalizer
-- list synchronously (See Note [ForeignPtr Finalizers]). Direct
-- self-recursion: each level runs one 'IO ()' action, so the
-- native stack grows with the finalizer list exactly like the
-- 'IO' sequencing it replaces; finalizer lists are short by
-- construction.
emitRunFinHelp :: Ctx -> M ()
emitRunFinHelp ctx = do
  tags <- resolveRtTags ctx
  let name = "mstg.runFinalizers"
  ((), blocks, _) <- withFuncBody (name ++ ".entry") [] $ do
    let xs = ValArg 0
        s = ValArg 1
    obj <- forceObj xs
    tag <- loadTag obj
    isNil <- emitV (ICmp ICmpEq i64 tag (intConst i64 (rtNil tags)))
    tNil <- fresh "runfin.nil"
    tCons <- fresh "runfin.cons"
    tBad <- fresh "runfin.bad"
    _ <- emit (ICondBr isNil tNil tCons)
    beginBlock tBad
    trapHere
    beginBlock tNil
    unit <- unitObject ctx
    _ <- emit (IRet (Just (TyPtr, unit)))
    beginBlock tCons
    isCons <- emitV (ICmp ICmpEq i64 tag (intConst i64 (rtCons tags)))
    tGo <- fresh "runfin.go"
    _ <- emit (ICondBr isCons tGo tBad)
    beginBlock tGo
    h <- loadPtr obj 0
    t <- loadPtr obj 1
    _ <- applyClosureVals TailNone ctx (conIdent "GHC.Internal.ForeignPtr" "addForeignPtrConcFinalizer2") h [(s, i64)] (Just TyPtr)
    rest <- emitV
      (ICall TailNone CCFast (TyFun TyPtr [TyPtr, i64] False)
        (ValGlobal "mstg.runFinalizers") [t, s] [])
    _ <- emit (IRet (Just (TyPtr, rest)))
    pure ()
  checkBlocks blocks
  addFunc (mkFunc name LInternal CCFast TyPtr [(TyPtr, []), (i64, [])] [] [] blocks)

-- | The shared @()@ global: the nullary constructor the document
-- declares (see 'declareNullaries' for the global naming).
unitObject :: Ctx -> M LlvmValue
unitObject ctx = do
  (tag, arity) <- findCon ctx (conIdent "GHC.Internal.Tuple" "()")
  if arity /= 0
    then lowerFail "MstgToLlvmBitcode: () constructor is not nullary"
    else pure (ValGlobal (mangleTop (conIdent "GHC.Internal.Tuple" "()") ++ ".null." ++ show tag))

-- Note [List Unsafe Take]
-- ~~~~~~~~~~~~~~~~~~~~~~
-- 'GHC.Internal.List.$wunsafeTake' is the strict worker behind
-- 'take': @'Int#' -> [a] -> [a]@ ('--show-iface' evidence: arity 2,
-- never inlined). The per-module @mstg.unsafeTake@ helper walks the
-- spine with direct self-recursion (the supported fragment's rule
-- for tail recursion, exactly like 'mstg.revAppend'): @n <= 0@
-- returns @[]@ without forcing the spine (so @take 0 undefined ==
-- []@ exactly like base), @[]@ returns @[]@ (so over-long takes
-- degrade to the spine, exactly like 'take'), and a cons cell copies
-- its lazy head pointer verbatim (never forced, so element thunks
-- stay lazy exactly like base) ahead of the recursion on @n-1@. The
-- count arrives bare (workers take unboxed values by construction);
-- anything else is a loud refusal.
unsafeTakeBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
unsafeTakeBuiltin ctx args = case args of
  [nArg, xsArg] -> do
    rt <- resolveRtTags ctx
    (nv, nt) <- lowerArg nArg
    (xsv, xst) <- lowerArg xsArg
    case (nt, xst) of
      (TyInt 64, TyPtr) -> do
        ensureHelper "mstg.unsafeTake" (emitUnsafeTakeHelp rt)
        -- The spine rides unforced: the helper checks @n <= 0@ first,
        -- so @take 0 undefined == []@ exactly like base.
        v <- emitV
          (ICall TailNone CCFast (TyFun TyPtr [i64, TyPtr] False)
            (ValGlobal "mstg.unsafeTake") [nv, xsv] [])
        pure (v, TyPtr)
      _ -> lowerFail
        "MstgToLlvmBitcode: $wunsafeTake needs a bare Int# count and a spine"
  _ -> lowerFail
    "MstgToLlvmBitcode: $wunsafeTake needs a count and a spine"

-- | @mstg.unsafeTake(n, spine) -> ptr@: strict prefix onto a
-- bare-'Int#' count (See Note [List Unsafe Take]). A flat
-- destination-passing loop, never native self-recursion: @n <= 0@ or
-- @[]@ yields a fresh tag-only @[]@ object (observably identical to
-- the shared global: immutable nullaries carry no identity), the
-- first cell is built up front, and every further cell is linked
-- through the previous cell's tail slot. A 200000-long prefix is an
-- ordinary heap spine, not 200000 native frames. Heads ride lazy
-- (the helper copies each head pointer verbatim, never forcing it),
-- and a malformed spine traps loudly instead of returning a
-- fabricated prefix.
emitUnsafeTakeHelp :: RtTags -> M ()
emitUnsafeTakeHelp tags = do
  let name = "mstg.unsafeTake"
      entryBlk = name ++ ".entry"
      hdrBlk = name ++ ".loop"
      doneBlk = name ++ ".done"
  ((), blocks, backs) <- withFuncBody entryBlk [] $ do
    let n = ValArg 0
        cur = ValArg 1
    (nilObj, _) <- allocObject (intConst i64 (rtNil tags)) []
    exhausted <- emitV (ICmp ICmpSle i64 n (intConst i64 0))
    out <- branchVal TyPtr exhausted
      (pure (nilObj, TyPtr))
      (do obj <- forceObj cur
          tag <- loadTag obj
          isNil <- emitV (ICmp ICmpEq i64 tag (intConst i64 (rtNil tags)))
          branchValP TyPtr isNil
            (pure (nilObj, TyPtr))
            (do isCons <- emitV (ICmp ICmpEq i64 tag (intConst i64 (rtCons tags)))
                tBad <- fresh "take.bad"
                tCons <- fresh "take.cons"
                _ <- emit (ICondBr isCons tCons tBad)
                beginBlock tBad
                trapHere
                beginBlock tCons
                e0 <- loadPtr obj 0
                tail0 <- forceObj =<< loadPtr obj 1
                headCell <- consCell (rtCons tags) (e0, TyPtr) (nilObj, TyPtr)
                hole0 <- fieldAddr headCell (objView 1) (ptrField 1)
                i0 <- emitV (IBinop BSub [] i64 n (intConst i64 1))
                _ <- emit (IBr hdrBlk)
                beginBlock hdrBlk
                phiI <- emitV (IPhi i64 [(i0, tCons)])
                phiCur <- emitV (IPhi TyPtr [(tail0, tCons)])
                phiHole <- emitV (IPhi TyPtr [(hole0, tCons)])
                finished <- emitV (ICmp ICmpSle i64 phiI (intConst i64 0))
                tBody <- fresh "take.body"
                _ <- emit (ICondBr finished doneBlk tBody)
                beginBlock tBody
                objL <- forceObj phiCur
                tagL <- loadTag objL
                isNilL <- emitV (ICmp ICmpEq i64 tagL (intConst i64 (rtNil tags)))
                tNil <- fresh "take.nil"
                tStep <- fresh "take.step"
                _ <- emit (ICondBr isNilL tNil tStep)
                beginBlock tNil
                _ <- emit (IStore nilObj phiHole Nothing False)
                _ <- emit (IBr doneBlk)
                beginBlock tStep
                isConsL <- emitV (ICmp ICmpEq i64 tagL (intConst i64 (rtCons tags)))
                tBadL <- fresh "take.badloop"
                tLink <- fresh "take.link"
                _ <- emit (ICondBr isConsL tLink tBadL)
                beginBlock tBadL
                trapHere
                beginBlock tLink
                eL <- loadPtr objL 0
                tailL <- forceObj =<< loadPtr objL 1
                cellL <- consCell (rtCons tags) (eL, TyPtr) (nilObj, TyPtr)
                _ <- emit (IStore cellL phiHole Nothing False)
                holeL <- fieldAddr cellL (objView 1) (ptrField 1)
                iL <- emitV (IBinop BSub [] i64 phiI (intConst i64 1))
                _ <- recordBackedge tLink [iL, tailL, holeL]
                _ <- emit (IBr hdrBlk)
                beginBlock doneBlk
                pure (headCell, TyPtr)))
    _ <- emit (IRet (Just (TyPtr, out)))
    pure ()
  patched <- patchTakeLoop hdrBlk blocks backs
  checkBlocks patched
  addFunc (mkFunc name LInternal CCFast TyPtr [(i64, []), (TyPtr, [])] [] [] patched)
  where
    -- Complete the loop-header phis once the latch block is known.
    -- The header must open with exactly the three single-edge phis
    -- and there must be exactly one back edge; anything else is a
    -- code-generation bug, refused loudly. Entry-edge blocks are
    -- preserved as emitted.
    patchTakeLoop hdr blks backs = mapM patch blks
      where
        patch blk
          | blockName blk == hdr =
              case (splitAt 3 (blockInsts blk), backs) of
                (([IPhi ti [(i0, e0)], IPhi tc [(c0, e1)], IPhi th [(h0, e2)]], rest)
                 ,[(latch, [iL, cL, hL])]) ->
                  pure blk { blockInsts =
                    [ IPhi ti [(i0, e0), (iL, latch)]
                    , IPhi tc [(c0, e1), (cL, latch)]
                    , IPhi th [(h0, e2), (hL, latch)]
                    ] ++ rest }
                _ -> lowerFail
                  "MstgToLlvmBitcode: take loop header shape drift"
          | otherwise = pure blk

-- Note [ByteString Builder Workers]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The pinned @bytestring-0.12.2.0@ library's buffer workers survive
-- @-O2@ intact as external calls: the link unit only ever merges the
-- home modules (@Main@ plus the harness), so cross-module
-- @bytestring@ workers have no definitions to link and the generic
-- higher-order machinery honestly refuses them (see 'lowerAppPlain').
-- Six such references reach this backend in builder programs:
-- @Data.ByteString.Builder.Internal.$wwrappedBytesCopyStep@ (the
-- buffer-wrap copy step), @... .toLazyByteString@ (the builder
-- driver), @Data.ByteString.Internal.Type.$wcompareBytes@ (the
-- lexicographic comparator), @... .$wunsafePackLenBytes@ (the
-- list-packing worker), @Data.ByteString.Lazy.Internal.$wgoLen@
-- (the multi-chunk @toStrict@ worker), and the @... .toStrict1@
-- checked-arithmetic error bottom (a bare external thunk value, so it
-- lowers at 'lowerVar', not at 'lowerBuiltinApp').
--
-- Each builtin mirrors the pinned unfolding exactly (verified with
-- @ghc --show-iface@ on the pinned @.hi@ files and the
-- @bytestring-0.12.2.0@ sources): the copy step copies what fits and
-- otherwise returns @BufferFull@ with a heap continuation that
-- resumes the remaining copy; the driver runs @runBuilder@ with a
-- backend @finalBuildStep@ over @safeStrategy@ buffers
-- (@smallChunkSize = 4080@, @defaultChunkSize = 32752@, first buffer
-- @4080@, later @max minSize 32752@), collecting flat lazy @Chunk@
-- values; trimming is observably irrelevant (it only decides whether
-- the filled prefix is copied, never the bytes), so chunks always
-- reference their buffers directly. @compareBytes@ is @memcmp@ over
-- the common prefix with a signed length tiebreak; @packLenBytes@
-- allocates the computed length and fills it from the @[Word8]@
-- spine; @goLen@ measures the remaining spine with checked addition,
-- allocates the total once, and copies every chunk of the original
-- spine. @toStrict1@ is the dead checked-addition overflow path, so
-- it traps like every other diagnostic bottom.
--
-- Matching is always by library identity, never by benchmark: the
-- pinned unit is ignored ('isExtFn', 'findExtCon',
-- 'resolveExtTag'), exactly like 'Data.ByteString.moduleError'. Tags
-- and layouts come from the linked document's own tables (datacon
-- entries where the home modules mention the constructor, tycon
-- declaration order otherwise); nothing is hardcoded and nothing is
-- invented. Foreign-pointer contents ride opaque ('touch#' is a
-- no-op keep-alive, so contents are never inspected); every payload
-- read goes through the documented lane ('loadPtr'\/'loadWord' at
-- the datacon field position). Malformed spines, unknown signal
-- tags, length overruns and arithmetic overflow trap loudly (fail
-- closed); the fragment has no exception handlers, so a taken bottom
-- never returns.
--
-- | Resolved @bytestring@ constructor tags (see Note [ByteString
-- Builder Workers]). Every tag comes from the linked document's own
-- tables ('findExtCon' for mentioned constructors, 'resolveExtTag'
-- for the never-mentioned 'Done'); nothing is hardcoded.
data BsTags = BsTags
  { bsBufRangeTag :: Integer
  , bsBufFullTag :: Integer
  , bsDoneTag :: Integer
  , bsInsertTag :: Integer
  , bsChunkTag :: Integer
  , bsEmptyTag :: Integer
  , bsPlainPtrTag :: Integer
  , bsLtTag :: Integer
  , bsEqTag :: Integer
  , bsGtTag :: Integer
  , bsW8Tag :: Integer
  , bsNilTag :: Integer
  , bsConsTag :: Integer
  }

-- | Resolve every tag the @bytestring@ builtins need (see Note
-- [ByteString Builder Workers]). Anything missing is a loud refusal,
-- never an invented layout.
resolveBsTags :: Ctx -> M BsTags
resolveBsTags ctx = do
  (_, bufRangeTag, _) <-
    findExtCon ctx "Data.ByteString.Builder.Internal" "BufferRange"
  (_, bufFullTag, _) <-
    findExtCon ctx "Data.ByteString.Builder.Internal" "BufferFull"
  doneTag <-
    resolveExtTag ctx "Data.ByteString.Builder.Internal" "BuildSignal" "Done"
  (_, insertTag, _) <-
    findExtCon ctx "Data.ByteString.Builder.Internal" "InsertChunk"
  (_, chunkTag, _) <-
    findExtCon ctx "Data.ByteString.Lazy.Internal" "Chunk"
  (_, emptyTag, _) <-
    findExtCon ctx "Data.ByteString.Lazy.Internal" "Empty"
  (_, plainPtrTag, _) <-
    findExtCon ctx "GHC.Internal.ForeignPtr" "PlainPtr"
  ltTag <- resolveExtTag ctx "GHC.Internal.Types" "Ordering" "LT"
  eqTag <- resolveExtTag ctx "GHC.Internal.Types" "Ordering" "EQ"
  gtTag <- resolveExtTag ctx "GHC.Internal.Types" "Ordering" "GT"
  (_, w8Tag, _) <- findExtCon ctx "GHC.Internal.Word" "W8#"
  nilTag <- resolveExtTag ctx "GHC.Internal.Types" "List" "[]"
  consTag <- resolveExtTag ctx "GHC.Internal.Types" "List" ":"
  pure
    (BsTags bufRangeTag bufFullTag doneTag insertTag chunkTag emptyTag
      plainPtrTag ltTag eqTag gtTag w8Tag nilTag consTag)

-- | The pinned @toStrict1@ checked-arithmetic error bottom (see Note
-- [ByteString Builder Workers]): trap the dead branch and continue
-- in a fresh block with a dead 'undef' value (the 'mstg.abort' call
-- is 'noreturn', so the value never observes).
bsErrorThunk :: AstIdent -> M (LlvmValue, LlvmType)
bsErrorThunk _ = do
  _ <- emit
    (ICall TailNone CCFast (TyFun TyVoid [] False)
      (ValGlobal "mstg.abort") [] [])
  _ <- emit IUnreachable
  cont <- fresh "bserr.cont"
  beginBlock cont
  pure (ValConstTy TyPtr ConstUndef, TyPtr)

-- Note [ByteString Builders]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Strict @ByteString@ values are the @(Addr#, contents, Int#)@
-- triple the pack/compare workers already traffic in (see Note
-- [ByteString Builder Workers]): @empty@ (and the @Monoid@
-- @mempty@ worker, which names the same empty value) is the
-- @(null, null, 0)@ triple. The null lanes are never dereferenced:
-- every consumer is length-driven, so a zero length ends the loop
-- (@$wcompareBytes@ takes the @min@-length @memcmp@ with @0@
-- returning @0@; fill/unpack loops exit at length @0@) before any
-- lane load. The applied shape admits no live argument (bare or
-- erased state\/void only); anything else refuses loudly, never
-- guessing a payload.
-- See Note [ByteString Builders] at 'bsEmptyValue' and
-- 'bsEmptyBuiltin'.
--
-- | The empty strict @ByteString@ (see Note [ByteString
-- Builders]): the @(null, null, 0)@ triple.
bsEmptyValue :: M (LlvmValue, LlvmType)
bsEmptyValue =
  buildStruct
    [TyPtr, TyPtr, i64]
    [ (ValConstTy TyPtr ConstNull, TyPtr)
    , (ValConstTy TyPtr ConstNull, TyPtr)
    , (intConst i64 0, i64)
    ]

-- | Applied @empty@\/@mempty@ (see Note [ByteString Builders]):
-- the empty value with no live argument.
bsEmptyBuiltin :: Ctx -> AstIdent -> [AstArg] -> M (LlvmValue, LlvmType)
bsEmptyBuiltin _ctx _callee args =
  case filter (not . isErased) args of
    [] -> bsEmptyValue
    _ ->
      lowerFail
        "MstgToLlvmBitcode: ByteString empty takes no live arguments"
  where
    isErased (AstVar ident) = isVoidPrim ident || isRealWorldPrim ident
    isErased _ = False

-- | @Data.ByteString.Internal.Type.$wcompareBytes@ (see Note
-- [ByteString Builder Workers]): @(Addr#, contents, Int#)@ pairs in,
-- fresh @Ordering@ out. @memcmp@ over the common prefix decides
-- unequal prefixes (unsigned bytes, exactly like the @memcmp@ core in
-- the pinned unfolding); equal prefixes fall through to the signed
-- length tiebreak. The @Ordering@ object is freshly allocated (the
-- home modules may only mention @EQ@, so the shared globals cannot
-- be relied on); immutable nullaries carry no identity.
bsCompareBytesBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
bsCompareBytesBuiltin ctx args = case args of
  [p1A, _fpc1A, n1A, p2A, _fpc2A, n2A] -> do
    tags <- resolveBsTags ctx
    p1p <- lowerArg p1A
    p1 <- coerceTo p1p TyPtr
    (n1v, n1t) <- lowerArg n1A
    n1 <- coerceI64 (n1v, n1t)
    p2p <- lowerArg p2A
    p2 <- coerceTo p2p TyPtr
    (n2v, n2t) <- lowerArg n2A
    n2 <- coerceI64 (n2v, n2t)
    isN1Lt <- emitV (ICmp ICmpUlt i64 n1 n2)
    m <- emitV (ISelect i64 isN1Lt n1 n2)
    isEmpty <- emitV (ICmp ICmpEq i64 m (intConst i64 0))
    (r, _) <- branchValP i32 isEmpty
      (pure (intConst i32 0, i32))
      (do
        v <- emitV
          (ICall TailNone CCC (TyFun i32 [TyPtr, TyPtr, i64] False)
            (ValGlobal "memcmp") [p1, p2, m] [])
        pure (v, i32))
    neg <- emitV (ICmp ICmpSlt i32 r (intConst i32 0))
    pos <- emitV (ICmp ICmpSgt i32 r (intConst i32 0))
    n1Lt <- emitV (ICmp ICmpSlt i64 n1 n2)
    n1Gt <- emitV (ICmp ICmpSgt i64 n1 n2)
    out <- branchValP TyPtr neg
      (allocOrd (bsLtTag tags))
      (branchValP TyPtr pos
        (allocOrd (bsGtTag tags))
        (branchValP TyPtr n1Lt
          (allocOrd (bsLtTag tags))
          (branchValP TyPtr n1Gt
            (allocOrd (bsGtTag tags))
            (allocOrd (bsEqTag tags)))))
    pure out
  _ -> lowerFail
    "MstgToLlvmBitcode: $wcompareBytes needs (ptr, contents, len, ptr, contents, len)"
  where
    allocOrd tag = do
      (obj, _) <- allocObject (intConst i64 tag) []
      pure (obj, TyPtr)

-- | @Data.ByteString.Internal.Type.$wunsafePackLenBytes@ (see Note
-- [ByteString Builder Workers]): @Int#@ length plus @[Word8]@ spine
-- in, the @(Addr#, contents, Int#)@ triple out. The buffer is
-- zero-allocated (deterministic under the caller-guaranteed exact
-- length) and filled from the spine with a direct recursive helper;
-- overruns trap (memory safety) and short spines trap (fail closed).
-- The contents lane carries the buffer itself, exactly as the pinned
-- unfolding threads the pinned array through @PlainPtr@.
bsPackLenBytesBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
bsPackLenBytesBuiltin ctx args = case args of
  [lenA, xsA] -> do
    tags <- resolveBsTags ctx
    (lenv, lent) <- lowerArg lenA
    n <- coerceI64 (lenv, lent)
    (xsv, xst) <- lowerArg xsA
    case xst of
      TyPtr -> do
        buf <- emitV
          (ICall TailNone CCC (TyFun TyPtr [i64, i64] False)
            (ValGlobal "calloc") [n, intConst i64 1] [])
        ensureHelper "mstg.bsPackFill" (emitBsPackFillHelp ctx tags)
        filled <- emitV
          (ICall TailNone CCFast (TyFun i64 [TyPtr, i64, TyPtr] False)
            (ValGlobal "mstg.bsPackFill") [buf, n, xsv] [])
        filledOk <- emitV (ICmp ICmpEq i64 filled n)
        okBlock <- fresh "pack.ok"
        badBlock <- fresh "pack.bad"
        _ <- emit (ICondBr filledOk okBlock badBlock)
        beginBlock badBlock
        trapHere
        beginBlock okBlock
        buildStruct [TyPtr, TyPtr, i64] [(buf, TyPtr), (buf, TyPtr), (n, i64)]
      _ -> lowerFail
        "MstgToLlvmBitcode: $wunsafePackLenBytes needs a heap spine"
  _ -> lowerFail
    "MstgToLlvmBitcode: $wunsafePackLenBytes needs a length and a spine"

-- | @mstg.bsPackFill(buf, n, xs) -> i64@: fill the zeroed buffer
-- from the @[Word8]@ spine (See Note [ByteString Builder Workers]),
-- returning the byte count. @[]@ ends the fill; a cons cell unboxes
-- its @W8#@ head (tag-checked) and stores the low byte, trapping on
-- overrun; anything else traps.
emitBsPackFillHelp :: Ctx -> BsTags -> M ()
emitBsPackFillHelp ctx tags = do
  let name = "mstg.bsPackFill"
      entryBlk = name ++ ".entry"
  ((), blocks, _) <- withFuncBody entryBlk [] $ do
    let buf = ValArg 0
        n = ValArg 1
        xs = ValArg 2
    (filled, _) <- emitBsPackLoop ctx tags buf n (intConst i64 0) xs
    _ <- emit (IRet (Just (i64, filled)))
    pure ()
  checkBlocks blocks
  addFunc
    (mkFunc name LInternal CCFast i64
      [(TyPtr, []), (i64, []), (TyPtr, [])] [] [] blocks)

-- | The pack-fill recursion body used by 'emitBsPackFillHelp'.
emitBsPackLoop :: Ctx -> BsTags -> LlvmValue -> LlvmValue -> LlvmValue -> LlvmValue -> M (LlvmValue, LlvmType)
emitBsPackLoop ctx tags buf n i xs = do
  obj <- forceObj xs
  tag <- loadTag obj
  isNil <- emitV (ICmp ICmpEq i64 tag (intConst i64 (bsNilTag tags)))
  isCons <- emitV (ICmp ICmpEq i64 tag (intConst i64 (bsConsTag tags)))
  isList <- emitV (IBinop BOr [] (TyInt 1) isNil isCons)
  tBad <- fresh "packfill.bad"
  tOk <- fresh "packfill.ok"
  _ <- emit (ICondBr isList tOk tBad)
  beginBlock tBad
  trapHere
  beginBlock tOk
  (out, _) <- branchValP i64 isNil
    (pure (i, i64))
    (do
      full <- emitV (ICmp ICmpUge i64 i n)
      tFull <- fresh "packfill.full"
      tRoom <- fresh "packfill.room"
      _ <- emit (ICondBr full tFull tRoom)
      beginBlock tFull
      trapHere
      beginBlock tRoom
      (hv, _) <- (do
        h <- loadPtr obj 0
        w <- unboxMachineInt ctx (bsW8Tag tags) (h, TyPtr)
        pure (w, i64))
      byte <- emitV (ICast CTrunc hv (TyInt 8))
      slot <- emitV (IGetElementPtr True (TyInt 8) buf [i])
      _ <- emit (IStore byte slot Nothing False)
      iNext <- emitV (IBinop BAdd [] i64 i (intConst i64 1))
      tailObj <- forceObj =<< loadPtr obj 1
      emitBsPackLoop ctx tags buf n iNext tailObj)
  pure (out, i64)

-- | @Data.ByteString.Lazy.Internal.$wgoLen@ (see Note [ByteString
-- Builder Workers]): the multi-chunk @toStrict@ worker. @cs0@ is the
-- original spine (copied from), @total@ the accumulated length, @cs@
-- the remaining spine (measured): the total is checked-added
-- (overflow traps, exactly like @S.checkedAdd@), a single buffer is
-- allocated, and every chunk of @cs0@ is copied in order. Returns
-- the @(Addr#, contents, Int#)@ triple; the contents lane carries
-- the buffer itself.
bsGoLenBuiltin :: Ctx -> AstIdent -> [AstArg] -> M (LlvmValue, LlvmType)
bsGoLenBuiltin ctx _callee args = case args of
  [cs0A, totalA, csA] -> do
    tags <- resolveBsTags ctx
    cs0 <- forceHeapArg cs0A
    (totalv, totalt) <- lowerArg totalA
    total <- coerceI64 (totalv, totalt)
    cs <- forceHeapArg csA
    ensureHelper "mstg.bsGoLenSum" (emitBsGoLenSumHelp ctx tags)
    ensureHelper "mstg.bsGoCopy" (emitBsGoCopyHelp ctx tags)
    rest <- emitV
      (ICall TailNone CCFast (TyFun i64 [TyPtr] False)
        (ValGlobal "mstg.bsGoLenSum") [cs] [])
    total1 <- bsCheckedAdd total rest
    buf <- emitV
      (ICall TailNone CCC (TyFun TyPtr [i64] False)
        (ValGlobal "malloc") [total1] [])
    _ <- emitV
      (ICall TailNone CCFast (TyFun TyPtr [TyPtr, TyPtr] False)
        (ValGlobal "mstg.bsGoCopy") [cs0, buf] [])
    buildStruct [TyPtr, TyPtr, i64] [(buf, TyPtr), (buf, TyPtr), (total1, i64)]
  _ -> lowerFail
    "MstgToLlvmBitcode: $wgoLen needs (spine, total, spine)"

-- | Checked addition for chunk lengths (see Note [ByteString Builder
-- Workers]): the sum of non-negative lengths, trapping on overflow
-- (negative result), exactly like @S.checkedAdd@.
bsCheckedAdd :: LlvmValue -> LlvmValue -> M LlvmValue
bsCheckedAdd a b = do
  s <- emitV (IBinop BAdd [] i64 a b)
  neg <- emitV (ICmp ICmpSlt i64 s (intConst i64 0))
  tBad <- fresh "checkedadd.bad"
  tOk <- fresh "checkedadd.ok"
  _ <- emit (ICondBr neg tBad tOk)
  beginBlock tBad
  trapHere
  beginBlock tOk
  pure s

-- | @mstg.bsGoLenSum(xs) -> i64@: checked length of a lazy spine
-- (See Note [ByteString Builder Workers]). @Empty@ ends the sum; a
-- @Chunk@ adds its length lane with checked addition and recurses on
-- the tail; anything else traps.
emitBsGoLenSumHelp :: Ctx -> BsTags -> M ()
emitBsGoLenSumHelp _ctx tags = do
  let name = "mstg.bsGoLenSum"
      entryBlk = name ++ ".entry"
  ((), blocks, _) <- withFuncBody entryBlk [] $ do
    (total, _) <- emitBsGoLenSumLoop tags (ValArg 0) (intConst i64 0)
    _ <- emit (IRet (Just (i64, total)))
    pure ()
  checkBlocks blocks
  addFunc
    (mkFunc name LInternal CCFast i64 [(TyPtr, [])] [] [] blocks)

-- | The length-measure recursion body used by
-- 'emitBsGoLenSumHelp'.
emitBsGoLenSumLoop :: BsTags -> LlvmValue -> LlvmValue -> M (LlvmValue, LlvmType)
emitBsGoLenSumLoop tags xs acc = do
  obj <- forceObj xs
  tag <- loadTag obj
  isEmpty <- emitV (ICmp ICmpEq i64 tag (intConst i64 (bsEmptyTag tags)))
  isChunk <- emitV (ICmp ICmpEq i64 tag (intConst i64 (bsChunkTag tags)))
  isSpine <- emitV (IBinop BOr [] (TyInt 1) isEmpty isChunk)
  tBad <- fresh "golen.bad"
  tOk <- fresh "golen.ok"
  _ <- emit (ICondBr isSpine tOk tBad)
  beginBlock tBad
  trapHere
  beginBlock tOk
  (out, _) <- branchValP i64 isEmpty
    (pure (acc, i64))
    (do
      len <- loadWord obj 2
      acc1 <- bsCheckedAdd acc len
      tailObj <- forceObj =<< loadPtr obj 3
      emitBsGoLenSumLoop tags tailObj acc1)
  pure (out, i64)

-- | @mstg.bsGoCopy(xs, dst) -> ptr@: copy every chunk of the lazy
-- spine @xs@ to @dst@ in order (see Note [ByteString Builder
-- Workers]), returning the end pointer. @Empty@ ends the copy; a
-- @Chunk@ @memmove@s its @(addr, len)@ lanes and recurses on the
-- tail; anything else traps.
emitBsGoCopyHelp :: Ctx -> BsTags -> M ()
emitBsGoCopyHelp _ctx tags = do
  let name = "mstg.bsGoCopy"
      entryBlk = name ++ ".entry"
  ((), blocks, _) <- withFuncBody entryBlk [] $ do
    (endp, _) <- emitBsGoCopyLoop tags (ValArg 0) (ValArg 1)
    _ <- emit (IRet (Just (TyPtr, endp)))
    pure ()
  checkBlocks blocks
  addFunc
    (mkFunc name LInternal CCFast TyPtr
      [(TyPtr, []), (TyPtr, [])] [] [] blocks)

-- | The chunk-copy recursion body used by 'emitBsGoCopyHelp'.
emitBsGoCopyLoop :: BsTags -> LlvmValue -> LlvmValue -> M (LlvmValue, LlvmType)
emitBsGoCopyLoop tags xs dst = do
  obj <- forceObj xs
  tag <- loadTag obj
  isEmpty <- emitV (ICmp ICmpEq i64 tag (intConst i64 (bsEmptyTag tags)))
  isChunk <- emitV (ICmp ICmpEq i64 tag (intConst i64 (bsChunkTag tags)))
  isSpine <- emitV (IBinop BOr [] (TyInt 1) isEmpty isChunk)
  tBad <- fresh "gocopy.bad"
  tOk <- fresh "gocopy.ok"
  _ <- emit (ICondBr isSpine tOk tBad)
  beginBlock tBad
  trapHere
  beginBlock tOk
  (out, _) <- branchValP TyPtr isEmpty
    (pure (dst, TyPtr))
    (do
      addr <- loadPtr obj 0
      len <- loadWord obj 2
      let moveTy = TyFun TyPtr [TyPtr, TyPtr, i64] False
      _ <- emitV
        (ICall TailNone CCC moveTy (ValGlobal "memmove") [dst, addr, len] [])
      dst1 <- emitV (IGetElementPtr True (TyInt 8) dst [len])
      tailObj <- forceObj =<< loadPtr obj 3
      emitBsGoCopyLoop tags tailObj dst1)
  pure (out, TyPtr)

-- | @Data.ByteString.Builder.Internal.$wwrappedBytesCopyStep@
-- (See Note [ByteString Builder Workers]): @(src, contents, len,
-- step, dst, dstEnd, state)@ in, the @BuildSignal@ out (the state
-- lane is erased, so the pair is a single object). The whole @$wgo@
-- loop is delegated to the registered backend continuation (see
-- 'emitBsCopyContHelp'): the worker materializes the initial
-- @BufferRange@ and applies its own continuation object to it,
-- exactly as the pinned unfolding applies @$wgo@ to the initial
-- range.
bsCopyStepBuiltin :: Ctx -> AstIdent -> [AstArg] -> M (LlvmValue, LlvmType)
bsCopyStepBuiltin ctx callee args = case args of
  [srcA, fpcA, lenA, kA, dstA, dstEndA, sA] -> do
    ensureBsCopyCont ctx callee
    tags <- resolveBsTags ctx
    srcp <- lowerArg srcA
    src <- coerceTo srcp TyPtr
    fpcp <- lowerArg fpcA
    fpc <- coerceTo fpcp TyPtr
    (lenv, lent) <- lowerArg lenA
    len <- coerceI64 (lenv, lent)
    kp <- lowerArg kA
    k <- coerceTo kp TyPtr
    dstp <- lowerArg dstA
    dst <- coerceTo dstp TyPtr
    dstEndp <- lowerArg dstEndA
    dstEnd <- coerceTo dstEndp TyPtr
    (sv, st) <- lowerArg sA
    s <- coerceI64 (sv, st)
    (rangeObj, _) <- allocObject (intConst i64 (bsBufRangeTag tags))
      [(dst, TyPtr), (dstEnd, TyPtr)]
    (contObj, _) <- materializeClosure "mstg.bsCopyStepCont"
      [(src, TyPtr), (fpc, TyPtr), (len, i64), (k, TyPtr)]
    applyClosureVals TailNone ctx callee contObj
      [(rangeObj, TyPtr), (s, i64)] (Just TyPtr)
  _ -> lowerFail
    "MstgToLlvmBitcode: $wwrappedBytesCopyStep needs (src, contents, len, step, dst, end, state)"

-- | Ensure the copy-step continuation and the final step (see Note
-- [ByteString Builder Workers]): register their closure sites (so
-- every generic-apply site, in any lowering order and in the
-- registry pre-pass replay, sees them) and emit their code once.
-- Idempotent: safe to call from every builtin that needs either.
ensureBsCopyCont :: Ctx -> AstIdent -> M ()
ensureBsCopyCont ctx callee = do
  registerClosure "mstg.bsCopyStepCont"
    (Sig [TyPtr, TyPtr, i64, TyPtr, TyPtr, i64] TyPtr False [])
    [TyPtr, TyPtr, i64, TyPtr]
  registerClosure "mstg.bsFinalStep"
    (Sig [TyPtr, i64] TyPtr False [])
    []
  ensureHelper "mstg.bsCopyStepCont" (emitBsCopyContHelp ctx callee)
  ensureHelper "mstg.bsFinalStep" (emitBsFinalStepHelp ctx)

-- | @mstg.bsCopyStepCont(src, contents, len, step, range, state)@
-- (See Note [ByteString Builder Workers]): the backend @$wgo@ loop
-- for the wrapped copy step, mirroring the pinned unfolding lane for
-- lane. Fits: copy and apply the step to the advanced range.
-- Overflows: copy what fits and return @BufferFull@ with a fresh
-- continuation closing over the remaining copy. The explicit slots
-- @(range, state)@ match every backend @BuildStep@ application, so
-- generic dispatch reaches this code by code pointer.
emitBsCopyContHelp :: Ctx -> AstIdent -> M ()
emitBsCopyContHelp ctx callee = do
  tags <- resolveBsTags ctx
  let name = "mstg.bsCopyStepCont"
      entryBlk = name ++ ".entry"
  ((), blocks, _) <- withFuncBody entryBlk [] $ do
    let src = ValArg 0
        fpc = ValArg 1
        len = ValArg 2
        k = ValArg 3
        range = ValArg 4
        s = ValArg 5
    dst <- loadPtr range 0
    dstEnd <- loadPtr range 1
    dstI <- emitV (ICast CPtrToInt dst i64)
    endI <- emitV (ICast CPtrToInt dstEnd i64)
    outRem <- emitV (IBinop BSub [] i64 endI dstI)
    fits <- emitV (ICmp ICmpSle i64 len outRem)
    -- The join carries the @BuildSignal@ out of both arms, then the
    -- helper returns it: without the 'IRet' the join block would be
    -- left with only its phi and fail 'checkBlocks'.
    (out, _) <- branchValP TyPtr fits
      (do
        let moveTy = TyFun TyPtr [TyPtr, TyPtr, i64] False
        _ <- emitV
          (ICall TailNone CCC moveTy (ValGlobal "memmove") [dst, src, len] [])
        dst1 <- emitV (IGetElementPtr True (TyInt 8) dst [len])
        (newRange, _) <- allocObject (intConst i64 (bsBufRangeTag tags))
          [(dst1, TyPtr), (dstEnd, TyPtr)]
        applyClosureVals TailNone ctx callee k
          [(newRange, TyPtr), (s, i64)] (Just TyPtr))
      (do
        let moveTy = TyFun TyPtr [TyPtr, TyPtr, i64] False
        _ <- emitV
          (ICall TailNone CCC moveTy (ValGlobal "memmove") [dst, src, outRem] [])
        newSrc <- emitV (IGetElementPtr True (TyInt 8) src [outRem])
        newRem <- emitV (IBinop BSub [] i64 len outRem)
        (contObj, _) <- materializeClosure "mstg.bsCopyStepCont"
          [(newSrc, TyPtr), (fpc, TyPtr), (newRem, i64), (k, TyPtr)]
        (bfObj, _) <- allocObject (intConst i64 (bsBufFullTag tags))
          [(intConst i64 1, i64), (dstEnd, TyPtr), (contObj, TyPtr)]
        pure (bfObj, TyPtr))
    _ <- emit (IRet (Just (TyPtr, out)))
    pure ()
  checkBlocks blocks
  addFunc
    (mkFunc name LInternal CCFast TyPtr
      [(TyPtr, []), (TyPtr, []), (i64, []), (TyPtr, []), (TyPtr, []), (i64, [])]
      [] [] blocks)

-- | @mstg.bsFinalStep(range, state)@ (see Note [ByteString Builder
-- Workers]): the backend @finalBuildStep@: wrap the range start in
-- a @Done@ signal. The payload is unobserved (the driver discards
-- it), so it rides null.
emitBsFinalStepHelp :: Ctx -> M ()
emitBsFinalStepHelp ctx = do
  tags <- resolveBsTags ctx
  let name = "mstg.bsFinalStep"
      entryBlk = name ++ ".entry"
  ((), blocks, _) <- withFuncBody entryBlk [] $ do
    let range = ValArg 0
    op <- loadPtr range 0
    (doneObj, _) <- allocObject (intConst i64 (bsDoneTag tags))
      [(op, TyPtr), (ValConstTy TyPtr ConstNull, TyPtr)]
    _ <- emit (IRet (Just (TyPtr, doneObj)))
    pure ()
  checkBlocks blocks
  addFunc
    (mkFunc name LInternal CCFast TyPtr
      [(TyPtr, []), (i64, [])] [] [] blocks)

-- | Allocate a builder buffer (see Note [ByteString Builder
-- Workers]): @malloc@ payload plus a @PlainPtr@ contents object
-- wrapping it. Contents are never inspected ('touch#' is a no-op),
-- but the object is a genuine data value, so an accidental force
-- passes through instead of blackholing.
bsNewBuffer :: Integer -> LlvmValue -> M (LlvmValue, LlvmValue, LlvmValue)
bsNewBuffer plainPtrTag n = do
  base <- emitV
    (ICall TailNone CCC (TyFun TyPtr [i64] False)
      (ValGlobal "malloc") [n] [])
  end <- emitV (IGetElementPtr True (TyInt 8) base [n])
  (fpc, _) <- allocObject (intConst i64 plainPtrTag) [(base, TyPtr)]
  pure (fpc, base, end)

-- | Prepend the filled prefix @[base, op)@ as a flat lazy @Chunk@
-- ahead of @tail@ (See Note [ByteString Builder Workers]); an empty
-- prefix links @tail@ directly, exactly like @wrapChunk@.
bsPrependChunk :: BsTags -> LlvmValue -> LlvmValue -> LlvmValue -> LlvmValue -> M LlvmValue
bsPrependChunk tags base op fpc rest = do
  baseI <- emitV (ICast CPtrToInt base i64)
  opI <- emitV (ICast CPtrToInt op i64)
  len <- emitV (IBinop BSub [] i64 opI baseI)
  isEmpty <- emitV (ICmp ICmpEq i64 len (intConst i64 0))
  branchVal TyPtr isEmpty
    (pure (rest, TyPtr))
    (do
      (chunk, _) <- allocObject (intConst i64 (bsChunkTag tags))
        [(base, TyPtr), (fpc, TyPtr), (len, i64), (rest, TyPtr)]
      pure (chunk, TyPtr))

-- | @mstg.bsDrive(step, contents, base, cur, end, state)@ (see Note
-- [ByteString Builder Workers]): run one @BuildStep@ to a signal
-- and stream it into flat lazy @Chunk@s, recursing through
-- continuations with fresh @safeStrategy@ buffers. @Done@ ends the
-- spine with @Empty@; @BufferFull@ chunks the filled prefix and
-- continues with @max minSize 32752@; @InsertChunk@ links the
-- strict chunk (skipped when empty, exactly like @yield1@) then
-- continues on a fresh @32752@ buffer (or the same buffer when the
-- prefix is empty). Unknown signal tags trap.
emitBsDriveHelp :: Ctx -> AstIdent -> M ()
emitBsDriveHelp ctx callee = do
  tags <- resolveBsTags ctx
  let name = "mstg.bsDrive"
      entryBlk = name ++ ".entry"
      driveTy = TyFun TyPtr
        [TyPtr, TyPtr, TyPtr, TyPtr, TyPtr, i64] False
  ((), blocks, _) <- withFuncBody entryBlk [] $ do
    let step = ValArg 0
        fpc = ValArg 1
        base = ValArg 2
        cur = ValArg 3
        end = ValArg 4
        s = ValArg 5
    (rangeObj, _) <- allocObject (intConst i64 (bsBufRangeTag tags))
      [(cur, TyPtr), (end, TyPtr)]
    (sigObj, _) <- applyClosureVals TailNone ctx callee step
      [(rangeObj, TyPtr), (s, i64)] (Just TyPtr)
    sig <- forceObj sigObj
    tag <- loadTag sig
    isDone <- emitV (ICmp ICmpEq i64 tag (intConst i64 (bsDoneTag tags)))
    isFull <- emitV (ICmp ICmpEq i64 tag (intConst i64 (bsBufFullTag tags)))
    isIns <- emitV (ICmp ICmpEq i64 tag (intConst i64 (bsInsertTag tags)))
    known1 <- emitV (IBinop BOr [] (TyInt 1) isDone isFull)
    known <- emitV (IBinop BOr [] (TyInt 1) known1 isIns)
    tBad <- fresh "drive.bad"
    tKnown <- fresh "drive.known"
    _ <- emit (ICondBr known tKnown tBad)
    beginBlock tBad
    trapHere
    beginBlock tKnown
    out <- branchValP TyPtr isDone
      (do
        op <- loadPtr sig 0
        (emptyObj, _) <- allocObject (intConst i64 (bsEmptyTag tags)) []
        endChunk <- bsPrependChunk tags base op fpc emptyObj
        pure (endChunk, TyPtr))
      (branchValP TyPtr isFull
        (do
          minSize <- loadWord sig 0
          op <- loadPtr sig 1
          cont <- loadPtr sig 2
          bigEnough <- emitV (ICmp ICmpSge i64 minSize (intConst i64 32752))
          newSize <- emitV (ISelect i64 bigEnough minSize (intConst i64 32752))
          (newFpc, newBase, newEnd) <- bsNewBuffer (bsPlainPtrTag tags) newSize
          (tailObj, _) <- (do
            v <- emitV
              (ICall TailNone CCFast driveTy (ValGlobal "mstg.bsDrive")
                [cont, newFpc, newBase, newBase, newEnd, s] [])
            pure (v, TyPtr))
          fullChunk <- bsPrependChunk tags base op fpc tailObj
          pure (fullChunk, TyPtr))
        (do
          op <- loadPtr sig 0
          bs <- loadPtr sig 1
          cont <- loadPtr sig 2
          bAddr <- loadPtr bs 0
          bFpc <- loadPtr bs 1
          bLen <- loadWord bs 2
          prefixEmpty <- emitV (ICmp ICmpEq TyPtr op base)
          tSame <- fresh "drive.samebuf"
          tFresh <- fresh "drive.freshbuf"
          tJoin <- fresh "drive.join"
          _ <- emit (ICondBr prefixEmpty tSame tFresh)
          beginBlock tSame
          sameTail <- emitV
            (ICall TailNone CCFast driveTy (ValGlobal "mstg.bsDrive")
              [cont, fpc, base, cur, end, s] [])
          _ <- emit (IBr tJoin)
          beginBlock tFresh
          (newFpc, newBase, newEnd) <-
            bsNewBuffer (bsPlainPtrTag tags) (intConst i64 32752)
          freshTail <- emitV
            (ICall TailNone CCFast driveTy (ValGlobal "mstg.bsDrive")
              [cont, newFpc, newBase, newBase, newEnd, s] [])
          _ <- emit (IBr tJoin)
          beginBlock tJoin
          restTail <- emitV (IPhi TyPtr [(sameTail, tSame), (freshTail, tFresh)])
          -- The inserted strict chunk links between the filled
          -- prefix and the tail; an empty one is skipped, exactly
          -- like 'yield1'.
          bsEmpty <- emitV (ICmp ICmpEq i64 bLen (intConst i64 0))
          (withBs, _) <- branchValP TyPtr bsEmpty
            (pure (restTail, TyPtr))
            (do
              (chunk, _) <- allocObject (intConst i64 (bsChunkTag tags))
                [(bAddr, TyPtr), (bFpc, TyPtr), (bLen, i64), (restTail, TyPtr)]
              pure (chunk, TyPtr))
          insChunk <- bsPrependChunk tags base op fpc withBs
          pure (insChunk, TyPtr)))
    -- The join carries the signal object out; the helper returns it
    -- (a bare join value would leave the join block unterminated,
    -- see 'emitBsCopyContHelp').
    _ <- emit (IRet (Just (TyPtr, fst out)))
    pure ()
  checkBlocks blocks
  addFunc
    (mkFunc name LInternal CCFast TyPtr
      [(TyPtr, []), (TyPtr, []), (TyPtr, []), (TyPtr, []), (TyPtr, []), (i64, [])]
      [] [] blocks)

-- | @Data.ByteString.Builder.Internal.toLazyByteString@ (see Note
-- [ByteString Builder Workers]): run the builder with the backend
-- @finalBuildStep@ over a fresh @4080@-byte buffer and stream it
-- with 'emitBsDriveHelp'. The tail is @Empty@ and the strategy is
-- @safeStrategy@, exactly as the pinned definition bakes in.
bsToLazyByteStringBuiltin :: Ctx -> AstIdent -> [AstArg] -> M (LlvmValue, LlvmType)
bsToLazyByteStringBuiltin ctx callee args = case args of
  [bA] -> do
    ensureBsCopyCont ctx callee
    tags <- resolveBsTags ctx
    (bv, bt) <- lowerArg bA
    builder0 <- coerceTo (bv, bt) TyPtr
    builder <- forceObj builder0
    (finObj, _) <- materializeClosure "mstg.bsFinalStep" []
    (stepObj, _) <- applyClosureVals TailNone ctx callee builder
      [(finObj, TyPtr)] (Just TyPtr)
    (fpc0, base0, end0) <-
      bsNewBuffer (bsPlainPtrTag tags) (intConst i64 4080)
    ensureHelper "mstg.bsDrive" (emitBsDriveHelp ctx callee)
    spine <- emitV
      (ICall TailNone CCFast
        (TyFun TyPtr [TyPtr, TyPtr, TyPtr, TyPtr, TyPtr, i64] False)
        (ValGlobal "mstg.bsDrive")
        [stepObj, fpc0, base0, base0, end0, intConst i64 0] [])
    pure (spine, TyPtr)
  _ -> lowerFail
    "MstgToLlvmBitcode: toLazyByteString needs a builder"

-- Note [List Iterate]
-- ~~~~~~~~~~~~~~~~~~~~~
-- 'GHC.Internal.List.iterate' (@(a -> a) -> a -> [a]@) builds the
-- infinite spine @x0 : f x0 : f (f x0) : ...@: the element function
-- must be a backend-known lifted-to-lifted closed function (the same
-- resolution discipline as 'mapBuiltin', plus the no-environment
-- requirement below: top-level or outlined closures with no overflow
-- or environment parameters; the '%cap' register is forwarded by
-- 'callWith', so capability-carrying functions apply as well;
-- anything else is a loud refusal, never an indirect guess), and
-- the seed must be a
-- scope-resolvable variable (captures are ident-keyed). The lowering
-- allocates the head cons cell with the lazy seed and a tail thunk
-- per step (see 'emitIterateStepHelp'): forcing the tail re-enters
-- the step with the head thunk as its seed, and the element
-- application itself rides behind a second head thunk, so evaluation
-- is demand-driven exactly like base -- @take 0 (iterate f
-- undefined) == []@, over-long takes degrade to the spine, and a
-- diverging element function diverges only when its value is
-- consumed. The initial tail captures the first application thunk,
-- never the bare seed: @iterate f x0@ is @x0 : <t0>@ with @t0@
-- capturing @f x0@, so forcing @t0@ builds @f x0 : <t1>@ exactly
-- like every later step (whose tail captures the step's own
-- application). Capturing the seed instead would duplicate @x0@ as
-- the second spine element. Direct self-recursion (the supported
-- fragment's rule for tail recursion, exactly like 'mstg.revAppend')
-- threads the steps; a malformed spine traps loudly instead of
-- fabricating elements.
-- Capture discipline across the outline boundary: the host call-site
-- 'caps' name SSA temporaries of the enclosing host function, so
-- neither outlined body may reuse those values. Each body re-resolves
-- the seed from its own unpacked environment ('unpackValueEnv' plus a
-- fresh 'lowerArg'); the app thunk captures exactly that fresh seed
-- under the same shape, and global (capture-free) seeds capture
-- nothing. Reusing host values across the boundary references
-- temporaries that do not dominate (or are not defined in) the
-- outlined body, which the LLVM verifier rejects.
iterateBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
iterateBuiltin ctx args = case args of
  [fArg, xArg] -> do
    (funCode, funSig) <- case fArg of
      AstVar f -> do
        found <- lookupEnv f
        mine <- case found of
          Just (EVFun funCode funSig freevals) ->
            pure (funCode, funSig, freevals)
          _ -> case lookup f (ctxTops ctx) of
            Just (EVFun funCode funSig freevals) ->
              pure (funCode, funSig, freevals)
            _ -> lowerFail
              ("MstgToLlvmBitcode: iterate needs a known function, got: "
                ++ show f)
        case mine of
          (funCode, funSig, freevals)
            | null (sigOverflow funSig)
            , null freevals
            , sigCallParams funSig == [TyPtr]
            , sigRet funSig == TyPtr ->
                pure (funCode, funSig)
            | otherwise -> lowerFail
                ("MstgToLlvmBitcode: iterate needs a closed "
                  ++ "lifted-to-lifted function, got: " ++ show f
                  ++ " sig=" ++ show funSig
                  ++ " freevals=" ++ show (length freevals))
      _ -> lowerFail "MstgToLlvmBitcode: iterate needs a function variable"
    xIdent <- case xArg of
      AstVar x -> pure x
      _ -> lowerFail
        "MstgToLlvmBitcode: iterate needs a variable seed (captures are ident-keyed)"
    (xv, xt) <- lowerArg xArg
    case xt of
      TyPtr -> do
        tags <- resolveRtTags ctx
        stepCode <- fmap ("mstg.iterate.step." ++) (fresh "iterate")
        appCode <- fmap ("mstg.iterate.app." ++) (fresh "iterate")
        caps <- resolveCaptured ctx [xIdent]
        emitIterateStepHelp ctx tags stepCode appCode funCode funSig caps xIdent
        -- The initial tail captures the first application, never the
        -- bare seed (See Note [List Iterate]): forcing @t0@ runs
        -- stepCode with the capture as its seed and builds the head
        -- from that capture, so capturing @x0@ would duplicate the
        -- seed as the second spine element. The capture shape mirrors
        -- the step's own application capture (global seeds capture
        -- nothing); anything else is a loud refusal, never a
        -- mis-stepped spine.
        appCaps0 <- case caps of
          [] -> pure []
          [CapVal _ _] -> pure [CapVal xIdent (xv, xt)]
          _ ->
            lowerFail
              "MstgToLlvmBitcode: iterate needs a value seed (function seeds are unsupported)"
        tfx0 <- allocThunkObject appCode appCaps0
        t0 <- allocThunkObject stepCode [CapVal xIdent (tfx0, TyPtr)]
        cell <- consCell (rtCons tags) (xv, TyPtr) (t0, TyPtr)
        pure (cell, TyPtr)
      _ -> lowerFail
        "MstgToLlvmBitcode: iterate needs a lifted seed"
  _ -> lowerFail "MstgToLlvmBitcode: iterate needs a function and a seed"

-- | Emit the iterate step pair once per call site (see Note [List
-- Iterate]): @stepCode@ is the spine-tail thunk code (self plus
-- capability, exactly like 'emitThunkCode'), building @x : <tail
-- thunk>@ with the head riding lazy; @appCode@ is the element
-- thunk code evaluating one @f x@ application to WHNF. Forcing the
-- tail re-enters @stepCode@ with the head thunk as its seed, so each
-- element is computed at most once, on demand.
emitIterateStepHelp
  :: Ctx -> RtTags -> String -> String -> String -> Sig -> [Capture] -> AstIdent
  -> M ()
emitIterateStepHelp ctx tags stepCode appCode funCode funSig caps xIdent = do
  let thunkParams = [(TyPtr, []), (TyPtr, [ANoAlias, ANonNull])]
  ((), appBlocks, _) <-
    withFuncBody (appCode ++ ".entry") (ctxTops ctx) $ do
      setCap (Just (ValArg 1))
      unpackValueEnv caps
      (xv, _) <- lowerArg (AstVar xIdent)
      (fx, _) <- callWith TailNone ctx funCode funSig [(xv, TyPtr)]
      res <- thunkResult (fx, TyPtr)
      _ <- emit (IRet (Just (thunkRetTy, res)))
      pure ()
  checkBlocks appBlocks
  addFunc (mkFunc appCode LInternal CCFast thunkRetTy thunkParams [] [] appBlocks)
  ((), stepBlocks, _) <-
    withFuncBody (stepCode ++ ".entry") (ctxTops ctx) $ do
      setCap (Just (ValArg 1))
      unpackValueEnv caps
      (xv, xvt) <- lowerArg (AstVar xIdent)
      -- 'caps' values name SSA temporaries from the enclosing host
      -- function, which do not exist in this outlined body (see Note
      -- [List Iterate]): the app thunk re-captures the freshly
      -- unpacked seed instead, keeping the capture shape. A global
      -- (capture-free) seed needs no capture; a function seed has no
      -- first-order value to re-capture and is refused loudly rather
      -- than smuggling stale temporaries across the outline boundary.
      appCaps <- case caps of
        [] -> pure []
        [CapVal _ _] -> pure [CapVal xIdent (xv, xvt)]
        _ ->
          lowerFail
            "MstgToLlvmBitcode: iterate needs a value seed (function seeds are unsupported)"
      tfx <- allocThunkObject appCode appCaps
      t1 <- allocThunkObject stepCode [CapVal xIdent (tfx, TyPtr)]
      cell <- consCell (rtCons tags) (xv, TyPtr) (t1, TyPtr)
      res <- thunkResult (cell, TyPtr)
      _ <- emit (IRet (Just (thunkRetTy, res)))
      pure ()
  checkBlocks stepBlocks
  addFunc (mkFunc stepCode LInternal CCFast thunkRetTy thunkParams [] [] stepBlocks)

-- Note [List Index Worker]
-- ~~~~~~~~~~~~~~~~~~~~~~~~
-- 'GHC.Internal.List.$w!!' is the strict worker behind '(!!)' at a
-- 'HasCallStack' call site: @CallStack -> [a] -> 'Int#' -> a@. The
-- call stack is pure data (never inspected, exactly like
-- 'errorBuiltin'), the spine is forced and head-checked (the same
-- 'checkListHead' every other list builtin uses), and the index
-- arrives bare (workers take unboxed values by construction). The
-- per-module @mstg.index@ helper walks the spine with direct
-- self-recursion (the supported fragment's rule for tail recursion,
-- exactly like 'mstg.revAppend'): index 0 returns the head element
-- pointer lazy (never forced, so element thunks stay lazy exactly
-- like base), a positive index forces the tail and recurs with
-- @idx-1@, and a negative index or an exhausted spine traps loudly
-- (matching the pinned oracle, which raises, exiting nonzero)
-- instead of returning a fabricated element.
indexBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
indexBuiltin ctx args = case args of
  [_csArg, xsArg, nArg] -> do
    tags <- resolveRtTags ctx
    xs <- forceHeapArg xsArg
    checkListHead tags xs
    (nv, nt) <- lowerArg nArg
    case nt of
      TyInt 64 -> do
        ensureHelper "mstg.index" (emitIndexHelp tags)
        v <- emitV
          (ICall TailNone CCFast (TyFun TyPtr [TyPtr, i64] False)
            (ValGlobal "mstg.index") [xs, nv] [])
        pure (v, TyPtr)
      _ -> lowerFail
        "MstgToLlvmBitcode: $w!! needs a bare Int# index"
  _ -> lowerFail
    "MstgToLlvmBitcode: $w!! needs a call stack, a spine and an Int# index"

-- | @mstg.index(spine, idx) -> ptr@: strict spine indexing onto a
-- bare-'Int#' index (See Note [List Index Worker]). Direct
-- self-recursion (the supported fragment's rule for tail recursion,
-- exactly like 'mstg.revAppend'): a negative index or @[]@ traps
-- loudly, index 0 returns the lazy head element, and a positive
-- index forces the tail and recurs with @idx-1@.
emitIndexHelp :: RtTags -> M ()
emitIndexHelp tags = do
  let name = "mstg.index"
      sig = TyFun TyPtr [TyPtr, i64] False
  ((), blocks, _) <- withFuncBody (name ++ ".entry") [] $ do
    let cur = ValArg 0
        idx = ValArg 1
    neg <- emitV (ICmp ICmpSlt i64 idx (intConst i64 0))
    out <- branchVal TyPtr neg
      (do trapHere
          cont <- fresh "idx.negtrap"
          beginBlock cont
          pure (ValConstTy TyPtr ConstUndef, TyPtr))
      (do obj <- forceObj cur
          tag <- loadTag obj
          isNil <- emitV (ICmp ICmpEq i64 tag (intConst i64 (rtNil tags)))
          branchValP TyPtr isNil
            (do trapHere
                cont <- fresh "idx.niltrap"
                beginBlock cont
                pure (ValConstTy TyPtr ConstUndef, TyPtr))
            (do isCons <- emitV (ICmp ICmpEq i64 tag (intConst i64 (rtCons tags)))
                tBad <- fresh "idx.bad"
                tCons <- fresh "idx.cons"
                _ <- emit (ICondBr isCons tCons tBad)
                beginBlock tBad
                trapHere
                beginBlock tCons
                isZero <- emitV (ICmp ICmpEq i64 idx (intConst i64 0))
                branchValP TyPtr isZero
                  (do e <- loadPtr obj 0
                      pure (e, TyPtr))
                  (do nextTail <- forceObj =<< loadPtr obj 1
                      idx1 <- emitV (IBinop BSub [] i64 idx (intConst i64 1))
                      v <- emitV
                        (ICall TailNone CCFast sig (ValGlobal name) [nextTail, idx1] [])
                      pure (v, TyPtr))))
    _ <- emit (IRet (Just (TyPtr, out)))
    pure ()
  checkBlocks blocks
  addFunc (mkFunc name LInternal CCFast TyPtr [(TyPtr, []), (i64, [])] [] [] blocks)

-- | @mstg.lenAcc(spine, acc) -> i64@: strict spine length onto a
-- bare-'Int#' accumulator (See Note [List Length Worker]). Direct
-- self-recursion (the supported fragment's rule for tail recursion,
-- exactly like 'mstg.revAppend'): @[]@ returns the accumulator, a
-- cons forces its tail and recurs with @acc+1@ (wrapping 'add' is
-- exact for GHC's unchecked accumulator step), and anything else
-- traps loudly instead of returning a fabricated count.
emitLenAccHelp :: RtTags -> M ()
emitLenAccHelp tags = do
  let name = "mstg.lenAcc"
      sig = TyFun i64 [TyPtr, i64] False
  ((), blocks, _) <- withFuncBody (name ++ ".entry") [] $ do
    let cur = ValArg 0
        acc = ValArg 1
    obj <- forceObj cur
    tag <- loadTag obj
    isNil <- emitV (ICmp ICmpEq i64 tag (intConst i64 (rtNil tags)))
    out <- branchVal i64 isNil
      (pure (acc, i64))
      (do isCons <- emitV (ICmp ICmpEq i64 tag (intConst i64 (rtCons tags)))
          tBad <- fresh "len.bad"
          tCons <- fresh "len.cons"
          _ <- emit (ICondBr isCons tCons tBad)
          beginBlock tBad
          trapHere
          beginBlock tCons
          nextTail <- forceObj =<< loadPtr obj 1
          acc1 <- emitV (IBinop BAdd [] i64 acc (intConst i64 1))
          v <- emitV
            (ICall TailNone CCFast sig (ValGlobal name) [nextTail, acc1] [])
          pure (v, i64))
    _ <- emit (IRet (Just (i64, out)))
    pure ()
  checkBlocks blocks
  addFunc (mkFunc name LInternal CCFast i64 [(TyPtr, []), (i64, [])] [] [] blocks)

-- | Specialized @show :: Int -> String@.
cshowIntBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
cshowIntBuiltin ctx args = case args of
  [xArg] -> do
    tags <- resolveRtTags ctx
    xVal <- lowerArg xArg
    n <- unboxMachineInt ctx (rtIBox tags) xVal
    nil <- nilGlobal ctx
    v <- emitV
      (ICall TailNone CCFast (TyFun TyPtr [i64, TyPtr] False)
        (ValGlobal "mstg.itos") [n, nil] [])
    pure (v, TyPtr)
  _ -> lowerFail "MstgToLlvmBitcode: $cshow needs 1 arg"

-- | @$fShowTuple2_go@/@$fShowTuple3_go@: fragment-list application.
tupleGoBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
tupleGoBuiltin ctx args = case args of
  [fragsArg, restArg] -> do
    tags <- resolveRtTags ctx
    frags <- forceHeapArg fragsArg
    rest <- forceHeapArg restArg
    checkListHead tags rest
    v <- emitV
      (ICall TailNone CCFast (TyFun TyPtr [TyPtr, TyPtr] False)
        (ValGlobal "mstg.tupleGo") [frags, rest] [])
    pure (v, TyPtr)
  _ -> lowerFail "MstgToLlvmBitcode: tuple _go needs 2 args"

-- | Specialized @sshowSignedFloat showDouble prec x@: capture a
-- deferred 'ShowS' object, plus the fully-applied @sshowSignedFloat
-- showDouble prec x rest@ shape (what @show@ on a 'Double' emits in
-- string-append position): the same deferred object applied to the
-- tail via 'showSApply'. Only the 'Double' 'showPos' is supported.
-- The precedence is either a bare 'Int#' (from @showsPrec@) or the
-- pinned @GHC.Internal.Float.minExpt@ constant (what @show@
-- passes; the pinned oracle evaluates it to @0@, so no parens ever
-- -- exactly @show@'s contract).
sshowDoubleBuiltin :: [AstArg] -> M (LlvmValue, LlvmType)
sshowDoubleBuiltin args = case args of
  [fArg, precArg, xArg] -> do
    obj <- sshowDoubleObj fArg precArg xArg
    pure (obj, TyPtr)
  [fArg, precArg, xArg, restArg] -> do
    obj <- sshowDoubleObj fArg precArg xArg
    (restVal, restTy) <- lowerArg restArg
    rest <- case restTy of
      TyPtr -> pure restVal
      _ -> lowerFail
        "MstgToLlvmBitcode: sshowSignedFloat needs a String tail"
    showSApply obj rest
  _ -> lowerFail "MstgToLlvmBitcode: sshowSignedFloat needs 3 or 4 args"

-- | Build the deferred 'ShowS' object for one specialized
-- @sshowSignedFloat@ application (see 'sshowDoubleBuiltin').
sshowDoubleObj :: AstArg -> AstArg -> AstArg -> M LlvmValue
sshowDoubleObj fArg precArg xArg = do
  case fArg of
    AstVar f
      | f == showDoubleFnIdent -> pure ()
      | otherwise -> lowerFail
          "MstgToLlvmBitcode: sshowSignedFloat needs the Double showPos"
    _ -> lowerFail
      "MstgToLlvmBitcode: sshowSignedFloat needs the Double showPos"
  prec <- case precArg of
    AstVar v
      | v == minExptIdent -> pure (intConst i64 0)
    _ -> do
      (precVal, precTy) <- lowerArg precArg
      case precTy of
        TyInt 64 -> pure precVal
        -- Boxed 'Int' precedence: @show@'s @minExpt@ reaches here as
        -- the floated @I# 0@ CAF (lifted), not a bare 'Int#'. Force
        -- it and read the payload word, exactly like a boxed 'Double'
        -- below (w274-s10e).
        TyPtr -> do
          obj <- forceObj precVal
          loadWord obj 0
        _ -> lowerFail
          "MstgToLlvmBitcode: sshowSignedFloat needs an Int# precedence"
  (xVal, xTy) <- lowerArg xArg
  xbits <- case xTy of
    TyPtr -> do
      obj <- forceObj xVal
      loadWord obj 0
    TyDouble -> emitV (ICast CBitCast xVal i64)
    _ -> lowerFail
      "MstgToLlvmBitcode: sshowSignedFloat needs a Double"
  (obj, _) <- allocObject (intConst i64 showsTag)
    [ (intConst i64 showsKindSshow, i64)
    , (intConst i64 showsFkDouble2, i64)
    , (prec, i64)
    , (xbits, i64)
    ]
  pure obj

-- | @reverse1 xs acc@: spine-strict reversal onto an accumulator.
reverse1Builtin :: [AstArg] -> M (LlvmValue, LlvmType)
reverse1Builtin args = case args of
  [xsArg, accArg] -> do
    xs <- forceHeapArg xsArg
    acc <- forceHeapArg accArg
    v <- emitV
      (ICall TailNone CCFast (TyFun TyPtr [TyPtr, TyPtr] False)
        (ValGlobal "mstg.revAppend") [xs, acc] [])
    pure (v, TyPtr)
  _ -> lowerFail "MstgToLlvmBitcode: reverse1 needs 2 args"

-- Note [Strict Higher-Order List Combinators]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'eqString', 'zip', 'map' and the 'fst' function value form the
-- strict lifted list-combinator fragment. Every value is a lifted
-- heap object ('TyPtr'); spines are strict (built eagerly, observed
-- through 'forceObj' exactly like every other list the backend
-- produces, consistent with the fragment's strict direct recursion
-- for @fib@-style numeric code). Infinite spines diverge here
-- exactly as they do under direct recursion elsewhere: they are
-- outside the supported fragment, and the divergence is honest
-- (non-termination, never a fabricated prefix).
--
-- * 'eqString' compares two @[Char]@ spines element by element
--   ('C#' boxes, Latin-1 codepoints, matching 'unpackCString#');
--   length mismatch or any codepoint mismatch is 'False'. The
--   per-module @mstg.eqString@ helper recurses directly (the
--   supported fragment's rule for non-tail recursion) and the
--   builtin boxes the @i1@ verdict with the shared @True@\/@False@
--   nullaries, so pointer-identity observations agree with every
--   other 'True'\/'False' in the module.
-- * 'zip' pairs two lifted spines with the document's own @(,)@
--   constructor (tags from the constructor table, never invented);
--   the shorter spine wins, exactly like base. The per-module
--   @mstg.zip@ helper recurses directly (the supported fragment's
--   rule for non-tail recursion).
-- * 'map' applies a lifted-to-lifted function over a lifted spine.
--   The function argument is either the external 'fst' (lowered
--   through the per-module @mstg.fst@ projection helper), a known
--   top-level home function, or a known local closure (both called
--   directly with their captured values first, exactly like an
--   ordinary call site). The loop is outlined per call site as
--   @mstg.map.N(frees.., xs)@ with direct self-recursion; the
--   function must take exactly one lifted argument and return a
--   lifted result with no capability and no packed overflow (any
--   other shape refuses loudly). Any other external function value
--   refuses loudly: only 'fst' has a synthesized implementation.
-- See Note [Strict Higher-Order List Combinators] at
-- 'eqStringBuiltin', 'mapBuiltin', 'zipBuiltin', 'emitEqStringHelp',
-- 'emitZipHelp' and 'emitFstHelp'.
--
-- | @eqString s1 s2@: exact @[Char]@ spine equality as a shared
-- 'Bool' nullary (See Note [Strict Higher-Order List Combinators]).
-- See Note [Strict Higher-Order List Combinators].
eqStringBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
eqStringBuiltin ctx args = case args of
  [s1Arg, s2Arg] -> do
    tags <- resolveRtTags ctx
    s1 <- forceHeapArg s1Arg
    checkListHead tags s1
    s2 <- forceHeapArg s2Arg
    checkListHead tags s2
    ensureHelper "mstg.eqString" (emitEqStringHelp tags)
    verdict <- emitV
      (ICall TailNone CCFast (TyFun (TyInt 1) [TyPtr, TyPtr] False)
        (ValGlobal "mstg.eqString") [s1, s2] [])
    trueObj <- trueGlobal ctx
    falseObj <- falseGlobal ctx
    v <- branchVal TyPtr verdict
      (pure (trueObj, TyPtr))
      (pure (falseObj, TyPtr))
    pure (v, TyPtr)
  _ -> lowerFail "MstgToLlvmBitcode: eqString needs 2 args"

-- | @zip xs ys@: strict pairing over lifted spines with the
-- document's @(,)@ constructor (see Note [Strict Higher-Order List
-- Combinators]). The shorter spine wins, exactly like base.
-- See Note [Strict Higher-Order List Combinators].
zipBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
zipBuiltin ctx args = case args of
  [xsArg, ysArg] -> do
    tags <- resolveRtTags ctx
    xs <- forceHeapArg xsArg
    checkListHead tags xs
    ys <- forceHeapArg ysArg
    checkListHead tags ys
    (pairTag, _) <- findCon ctx (conIdent "GHC.Internal.Tuple" "(,)")
    ensureHelper "mstg.zip" (emitZipHelp ctx pairTag tags)
    v <- emitV
      (ICall TailNone CCFast (TyFun TyPtr [TyPtr, TyPtr] False)
        (ValGlobal "mstg.zip") [xs, ys] [])
    pure (v, TyPtr)
  _ -> lowerFail "MstgToLlvmBitcode: zip needs 2 args"

-- | @map f xs@: strict lifted map (see Note [Strict Higher-Order
-- List Combinators]). The loop is outlined per call site so the
-- element function lowers as a direct call with its exact
-- signature; anything but a lifted-to-lifted function refuses
-- loudly.
-- See Note [Strict Higher-Order List Combinators].
mapBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
mapBuiltin ctx args = case args of
  [fArg, xsArg] -> do
    tags <- resolveRtTags ctx
    xs <- forceHeapArg xsArg
    checkListHead tags xs
    (code, sig, frees) <- case fArg of
      AstVar f
        | isBaseFn f "GHC.Internal.Data.Tuple" "fst" -> do
            (pairTag, _) <- findCon ctx (conIdent "GHC.Internal.Tuple" "(,)")
            ensureHelper "mstg.fst" (emitFstHelp pairTag)
            pure ("mstg.fst", Sig [TyPtr] TyPtr False [], [])
        | otherwise -> do
            found <- lookupEnv f
            mine <- case found of
              Just (EVFun funCode funSig freevals) ->
                pure (funCode, funSig, freevals)
              _ -> case lookup f (ctxTops ctx) of
                Just (EVFun funCode funSig freevals) ->
                  pure (funCode, funSig, freevals)
                _ -> lowerFail
                  ("MstgToLlvmBitcode: map needs a known function, got: "
                    ++ show f)
            case mine of
              (funCode, funSig, freevals)
                | not (sigCap funSig)
                , null (sigOverflow funSig)
                , sigCallParams funSig
                    == map snd freevals ++ [TyPtr]
                , sigRet funSig == TyPtr ->
                    pure (funCode, funSig, freevals)
                | otherwise -> lowerFail
                    ("MstgToLlvmBitcode: map needs a lifted-to-lifted "
                      ++ "function, got: " ++ show f)
      _ -> lowerFail "MstgToLlvmBitcode: map needs a function variable"
    loopName <- fmap ("mstg.map." ++) (fresh "map")
    let freeTys = map snd frees
        loopSig = Sig (freeTys ++ [TyPtr]) TyPtr False []
    emitMapLoop ctx loopName loopSig code sig frees tags
    (v, _) <- callWith TailNone ctx loopName loopSig (frees ++ [(xs, TyPtr)])
    pure (v, TyPtr)
  _ -> lowerFail "MstgToLlvmBitcode: map needs 2 args"

-- | Outline one strict @map@ loop (see Note [Strict Higher-Order
-- List Combinators]): @loop frees.. xs@ forces the spine, applies
-- the element function to each head, and conses the results with
-- direct self-recursion.
emitMapLoop
  :: Ctx -> String -> Sig -> String -> Sig -> [(LlvmValue, LlvmType)]
  -> RtTags -> M ()
emitMapLoop ctx loopName loopSig funCode funSig frees tags = do
  ((), blocks, _) <-
    withFuncBody (loopName ++ ".entry") (ctxTops ctx) (do
      let freeTys = map snd frees
          (freeArgs, xsArgs) = splitAt (length frees) (sigParams loopSig)
      case xsArgs of
        [xsTy]
          | freeArgs == freeTys -> do
              let fArgs = [(ValArg i, ty) | (i, ty) <- zip [0 :: Int ..] freeTys]
                  xsVal = ValArg (length frees)
              _ <- pure xsTy
              obj <- forceObj xsVal
              tag <- loadTag obj
              isNil <- emitV (ICmp ICmpEq i64 tag (intConst i64 (rtNil tags)))
              out <- branchVal TyPtr isNil
                (do nil <- nilGlobal ctx
                    pure (nil, TyPtr))
                (do isCons <- emitV
                      (ICmp ICmpEq i64 tag (intConst i64 (rtCons tags)))
                    tBad <- fresh "map.bad"
                    tCons <- fresh "map.cons"
                    _ <- emit (ICondBr isCons tCons tBad)
                    beginBlock tBad
                    trapHere
                    beginBlock tCons
                    headObj <- loadPtr obj 0
                    tailObj <- loadPtr obj 1
                    nextTail <- forceObj tailObj
                    (r, _) <-
                      callWith TailNone ctx funCode funSig (fArgs ++ [(headObj, TyPtr)])
                    (rest, _) <-
                      callWith TailNone ctx loopName loopSig (fArgs ++ [(nextTail, TyPtr)])
                    cell <- consCell (rtCons tags) (r, TyPtr) (rest, TyPtr)
                    pure (cell, TyPtr))
              _ <- emit (IRet (Just (TyPtr, out)))
              pure ()
        _ -> lowerFail "MstgToLlvmBitcode: internal: map loop arity drift")
  checkBlocks blocks
  addFunc
    (mkFunc loopName LInternal CCFast TyPtr
      (map (, []) (sigParams loopSig)) [] [] blocks)

-- Note [Structural Assoc Lookup]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'GHC.Internal.List.lookup' (@Eq a -> a -> [(a, b)] -> Maybe b@, see
-- 'lookupBuiltin') compares keys structurally instead of applying the
-- 'Eq' dictionary method: dictionary methods of external (base-package)
-- instances are not callable code in this backend (external calls are
-- unsupported), so the method closure cannot be applied. The call is
-- admitted only when the dictionary argument is a GHC-generated 'Eq'
-- dictionary ('isEqDictArg': the '$fEq' occurrence family from a base
-- 'Eq' module, or carrying the '$s$' specialization marker GHC adds
-- when specializing, top-level-shaped like every external reference),
-- which proves the call really is an 'Eq'-class lookup rather than an
-- arbitrary same-shaped application. The key comparison is split by
-- position (see 'emitLookupKeyEq' and 'emitLookupKeyEqBox') because
-- document constructor tags are numbered per tycon and collide:
-- @[]@, 'C#', 'I#' and 'W#' boxes can all carry the same numeric tag
-- (notably @1@), so a single tag-switching helper cannot tell a nil
-- spine terminator from an element box. Comparing both levels in one
-- helper returned @True@ for any two same-tag boxes without comparing
-- payloads (the nil check fired first), which made misses descend
-- into length-mismatch aborts and equal-length mismatches compare
-- wrong -- observed live as a 'mstg.abort' in the parameter lookup of
-- any 'lookup'-plus-'read' benchmark. 'mstg.keyEq' therefore operates
-- only at SPINE level (@[]@ equals @[]@; @(:)@ recurses; anything else
-- traps, since boxes never occupy spine positions by construction),
-- and element heads compare through 'mstg.keyEqBox' (forced, same-tag
-- gated, payload-word equality; a @(:)@ cell there is an ill-typed
-- element and traps). The split is exact for every 'Eq' instance
-- whose equality coincides with structural equality over observable
-- first-order representations: 'Char'/'Int'/'Word' boxes compare by
-- payload word and list spines compare element-wise (so 'String' keys
-- compare exactly like 'eqString'). Anything else -- tuples,
-- 'Float'/'Double' boxes (where @NaN /= NaN@ breaks payload equality),
-- 'Integer' multi-constructor values, or differing key tags -- traps
-- loudly instead of guessing. A hand-written 'Eq' instance with
-- same-representation different-semantics (for example
-- case-insensitive 'String' equality) would diverge from its method
-- here; no such instance occurs at any canonical call site (every
-- canonical lookup is 'Eq String' over a harness parameter list), and
-- the dictionary gate keeps non-'Eq' applications out. Spine forcing
-- matches the native evaluation order (spine-strict, value-lazy: the
-- returned 'Just' payload is never forced), and 'Nothing'/'Just' are
-- freshly allocated constructor objects with document-resolved tags.
-- See Note [Structural Assoc Lookup] at 'lookupBuiltin',
-- 'emitLookupKeyEq' and 'emitLookupLoop'.

-- | Document tags the assoc-lookup builtins resolve once per document
-- (See Note [Structural Assoc Lookup]).
data LookupTags = LookupTags
  { lkCons :: Integer
  , lkNil :: Integer
  , lkPair :: Integer
  , lkJust :: Integer
  , lkNothing :: Integer
  }

-- | Resolve the assoc-lookup tags from the document's own constructor
-- table (See Note [Structural Assoc Lookup]). A missing entry is a
-- loud failure, never a guessed tag.
resolveLookupTags :: Ctx -> M LookupTags
resolveLookupTags ctx = do
  tags <- resolveRtTags ctx
  (pairTag, _) <- findCon ctx (conIdent "GHC.Internal.Tuple" "(,)")
  (justTag, _) <- findCon ctx (conIdent "GHC.Internal.Maybe" "Just")
  (nothingTag, _) <- findCon ctx (conIdent "GHC.Internal.Maybe" "Nothing")
  pure
    (LookupTags (rtCons tags) (rtNil tags) pairTag justTag nothingTag)

-- | GHC-generated 'Eq' dictionary argument of a 'lookup' call (See Note [Structural Assoc Lookup]): the '$fEq' occurrence family from a
-- base 'Eq' module, or a specialization thereof (the '$s$' marker GHC
-- adds when specializing, which user code never carries).
isEqDictArg :: AstArg -> Bool
isEqDictArg (AstVar ident) = isEqDictIdent ident
isEqDictArg _ = False

-- | 'GHC.Internal.List.lookup' over an assoc list (see Note
-- [Structural Assoc Lookup]): force the key and the spine, search
-- with 'mstg.lookupLoop', and return the fresh 'Maybe' object.
-- See Note [Structural Assoc Lookup].
lookupBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
lookupBuiltin ctx args = case args of
  [dictArg, keyArg, xysArg]
    | isEqDictArg dictArg -> do
        let !_ = trace ("TRACE-lookup-dict: " ++ show dictArg) ()
        tags <- resolveLookupTags ctx
        ensureLookupCore tags
        key <- forceHeapArg keyArg
        xys <- forceHeapArg xysArg
        v <- emitV
          (ICall TailNone CCFast (TyFun TyPtr [TyPtr, TyPtr] False)
            (ValGlobal "mstg.lookupLoop") [key, xys] [])
        pure (v, TyPtr)
  _ -> lowerFail
    "MstgToLlvmBitcode: lookup needs an Eq dictionary, key and assoc list"

-- | Emit the assoc-lookup helpers once (see Note [Structural Assoc
-- Lookup]).
ensureLookupCore :: LookupTags -> M ()
ensureLookupCore tags = do
  ensureHelper "mstg.keyEq" (emitLookupKeyEq tags)
  ensureHelper "mstg.keyEqBox" (emitLookupKeyEqBox tags)
  ensureHelper "mstg.lookupLoop" (emitLookupLoop tags)

-- | @mstg.keyEq(a, b) -> i1@: structural key equality at SPINE level
-- (See Note [Structural Assoc Lookup]). Both sides are forced;
-- differing tags trap (ill-typed). @[]@ equals @[]@; @(:)@ compares
-- heads with 'mstg.keyEqBox' and tails recursively with 'mstg.keyEq';
-- anything else traps loudly. Boxes never reach this helper: element
-- positions lower through 'mstg.keyEqBox', so a box tag here is an
-- ill-typed key and traps instead of miscomparing (see Note
-- [Structural Assoc Lookup]).
-- See Note [Structural Assoc Lookup].
emitLookupKeyEq :: LookupTags -> M ()
emitLookupKeyEq tags =
  emitIntHelper "mstg.keyEq" (TyInt 1) [(TyPtr, []), (TyPtr, [])] $ do
    let a = ValArg 0
        b = ValArg 1
        boxSig = TyFun (TyInt 1) [TyPtr, TyPtr] False
        spineSig = TyFun (TyInt 1) [TyPtr, TyPtr] False
        false1 = ValConst (ConstInt (TyInt 1) 0)
        true1 = ValConst (ConstInt (TyInt 1) 1)
    oa <- forceObj a
    ob <- forceObj b
    ta <- loadTag oa
    tb <- loadTag ob
    sameTag <- emitV (ICmp ICmpEq i64 ta tb)
    tTagBad <- fresh "keyeq.tagbad"
    tTagOk <- fresh "keyeq.tagok"
    _ <- emit (ICondBr sameTag tTagOk tTagBad)
    beginBlock tTagBad
    trapHere
    beginBlock tTagOk
    isCons <- emitV (ICmp ICmpEq i64 ta (intConst i64 (lkCons tags)))
    tBad <- fresh "keyeq.bad"
    tCons <- fresh "keyeq.cons"
    _ <- emit (ICondBr isCons tCons tBad)
    beginBlock tBad
    -- A non-cons spine position holds @[]@ (equal) or an ill-typed
    -- key (loud trap): boxes never appear here (see Note [Structural
    -- Assoc Lookup]), so there is no payload to compare.
    isNil <- emitV (ICmp ICmpEq i64 ta (intConst i64 (lkNil tags)))
    tNil <- fresh "keyeq.nil"
    tTrap <- fresh "keyeq.trap"
    _ <- emit (ICondBr isNil tNil tTrap)
    beginBlock tTrap
    trapHere
    beginBlock tNil
    tJoin <- fresh "keyeq.join"
    _ <- emit (IBr tJoin)
    beginBlock tCons
    ha <- loadPtr oa 0
    hb <- loadPtr ob 0
    e1 <- emitV
      (ICall TailNone CCFast boxSig (ValGlobal "mstg.keyEqBox")
        [ha, hb] [])
    e1nz <- emitV (ICmp ICmpNe (TyInt 1) e1 false1)
    (outConsV, _) <- branchValP (TyInt 1) e1nz
      (do tla <- loadPtr oa 1
          tlb <- loadPtr ob 1
          e2 <- emitV
            (ICall TailNone CCFast spineSig
              (ValGlobal "mstg.keyEq") [tla, tlb] [])
          pure (e2, TyInt 1))
      (pure (false1, TyInt 1))
    consExit <- currentBlock
    _ <- emit (IBr tJoin)
    beginBlock tJoin
    out <- emitV (IPhi (TyInt 1) [(true1, tNil), (outConsV, consExit)])
    _ <- emit (IRet (Just (TyInt 1, out)))
    pure ()

-- | @mstg.keyEqBox(a, b) -> i1@: payload equality at ELEMENT level
-- (See Note [Structural Assoc Lookup]). Both sides are forced;
-- differing tags trap (ill-typed). 'Char'/'Int'/'Word' boxes compare
-- by payload word. A @(:)@ cell here is an ill-typed element (nested
-- spines are compared by 'mstg.keyEq', never here) and traps loudly,
-- as does any other non-box shape.
-- See Note [Structural Assoc Lookup].
emitLookupKeyEqBox :: LookupTags -> M ()
emitLookupKeyEqBox tags =
  emitIntHelper "mstg.keyEqBox" (TyInt 1) [(TyPtr, []), (TyPtr, [])] $ do
    let a = ValArg 0
        b = ValArg 1
    oa <- forceObj a
    ob <- forceObj b
    ta <- loadTag oa
    tb <- loadTag ob
    sameTag <- emitV (ICmp ICmpEq i64 ta tb)
    tTagBad <- fresh "keyeqbox.tagbad"
    tTagOk <- fresh "keyeqbox.tagok"
    _ <- emit (ICondBr sameTag tTagOk tTagBad)
    beginBlock tTagBad
    trapHere
    beginBlock tTagOk
    isCons <- emitV (ICmp ICmpEq i64 ta (intConst i64 (lkCons tags)))
    tBad <- fresh "keyeqbox.bad"
    tBox <- fresh "keyeqbox.box"
    _ <- emit (ICondBr isCons tBad tBox)
    beginBlock tBad
    trapHere
    beginBlock tBox
    wa <- loadWord oa 0
    wb <- loadWord ob 0
    e <- emitV (ICmp ICmpEq i64 wa wb)
    _ <- emit (IRet (Just (TyInt 1, e)))
    pure ()

-- | @mstg.lookupLoop(key, xs) -> ptr@: assoc-list search (see Note
-- [Structural Assoc Lookup]). @[]@ yields a fresh 'Nothing'; a @(k, v)@
-- head with a matching key yields a fresh @'Just' v@ (the value is
-- never forced: lookup is value-lazy); anything else recurses on the
-- tail. Malformed spines and non-pair heads trap loudly.
-- See Note [Structural Assoc Lookup].
emitLookupLoop :: LookupTags -> M ()
emitLookupLoop tags =
  emitIntHelper "mstg.lookupLoop" TyPtr [(TyPtr, []), (TyPtr, [])] $ do
    let key = ValArg 0
        xs = ValArg 1
        sig = TyFun TyPtr [TyPtr, TyPtr] False
        eqSig = TyFun (TyInt 1) [TyPtr, TyPtr] False
        false1 = ValConst (ConstInt (TyInt 1) 0)
    oxs <- forceObj xs
    t <- loadTag oxs
    isNil <- emitV (ICmp ICmpEq i64 t (intConst i64 (lkNil tags)))
    out <- branchVal TyPtr isNil
      (do (obj, _) <- allocObject (intConst i64 (lkNothing tags)) []
          pure (obj, TyPtr))
      (do isCons <- emitV
            (ICmp ICmpEq i64 t (intConst i64 (lkCons tags)))
          tBad <- fresh "lookup.bad"
          tCons <- fresh "lookup.cons"
          _ <- emit (ICondBr isCons tCons tBad)
          beginBlock tBad
          trapHere
          beginBlock tCons
          headObj <- loadPtr oxs 0
          ohead <- forceObj headObj
          ht <- loadTag ohead
          isPair <- emitV (ICmp ICmpEq i64 ht (intConst i64 (lkPair tags)))
          tPairBad <- fresh "lookup.pairbad"
          tPair <- fresh "lookup.pair"
          _ <- emit (ICondBr isPair tPair tPairBad)
          beginBlock tPairBad
          trapHere
          beginBlock tPair
          k <- loadPtr ohead 0
          v <- loadPtr ohead 1
          tl <- loadPtr oxs 1
          eq <- emitV
            (ICall TailNone CCFast eqSig (ValGlobal "mstg.keyEq") [key, k] [])
          match <- emitV (ICmp ICmpNe (TyInt 1) eq false1)
          branchValP TyPtr match
            (do (obj, _) <- allocObject (intConst i64 (lkJust tags)) [(v, TyPtr)]
                pure (obj, TyPtr))
            (do r <- emitV
                  (ICall TailNone CCFast sig (ValGlobal "mstg.lookupLoop")
                    [key, tl] [])
                pure (r, TyPtr)))
    _ <- emit (IRet (Just (TyPtr, out)))
    pure ()

-- Note [External Linked Callees]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The link unit only contains home modules, but @-O2@ leaves
-- out-of-line calls (and values) naming 'containers', 'bytestring'
-- and 'ghc-internal' workers whose definitions are never linked:
-- 'IntMap' insert/size workers, 'Ord'/'Eq' list methods,
-- 'unlines'/'words', 'ByteString' pack/compare workers and the empty
-- 'ByteString' value, and concurrency exception workers ('throwIO').
-- Lowering these
-- generically -- by (module, name) with the pinned unit ignored
-- (see 'isExtFn') -- is the only complete option: each operation
-- gets a full general implementation over the real heap layout
-- (transliterated from the pinned library sources), never a
-- benchmark special case, and anything outside the exact admitted
-- shape refuses loudly. The constructor layouts the implementations
-- rely on come from the document's own constructor tables (see
-- 'findExtCon'), so layout drift fails closed at tag resolution.
-- See Note [External Linked Callees] at 'lowerBuiltinApp',
-- 'intMapInsertWithKeyBuiltin', 'eqListBuiltin',
-- 'ordListCompareBuiltin', 'unlinesBuiltin', 'bsEmptyValue' and
-- 'throwIOBuiltin'.

-- | Resolve a linked library constructor by (module, name) with the
-- pinned unit ignored (see Note [External Linked Callees] and
-- 'findExtCon'): the tag for building and the arity guard for
-- failing closed on layout drift.
linkedCon :: Ctx -> String -> String -> Int -> M Integer
linkedCon ctx modName conName wantArity = do
  (_, tag, arity) <- findExtCon ctx modName conName
  if fromIntegral arity == wantArity
    then pure tag
    else lowerFail
      ("MstgToLlvmBitcode: linked constructor arity drift: "
        ++ modName ++ "." ++ conName)

-- | Tags for the 'containers-0.8' 'IntMap' layout (see Note
-- [External Linked Callees]): @Bin prefix l r@ (prefix unpacked),
-- @Tip key value@ (key unpacked), @Nil@.
data IntMapTags = IntMapTags
  { imBin :: Integer
  , imTip :: Integer
  , imNil :: Integer
  }

-- | Resolve the 'IntMap' tags, failing closed on layout drift.
resolveIntMapTags :: Ctx -> M IntMapTags
resolveIntMapTags ctx = do
  binTag <- linkedCon ctx "Data.IntMap.Internal" "Bin" 3
  tipTag <- linkedCon ctx "Data.IntMap.Internal" "Tip" 2
  nilTag <- linkedCon ctx "Data.IntMap.Internal" "Nil" 0
  pure (IntMapTags binTag tipTag nilTag)

-- | Resolve a known function reference to its code, signature and
-- already-lowered captures (see Note [External Linked Callees]):
-- the combiner of 'insertWithKey' and the actions of
-- 'catch#'/'fork#' are always static functions. A heap closure (or
-- anything else) refuses loudly -- calling it would need the
-- generic-apply registry with argument lists the builtin does not
-- have.
resolveKnownFun
  :: Ctx -> String -> AstArg -> M (String, Sig, [(LlvmValue, LlvmType)])
resolveKnownFun ctx what arg = case arg of
  AstVar ident -> do
    found <- lookupEnv ident
    case found of
      Just (EVFun code sig frees) -> pure (code, sig, frees)
      _ -> case lookup ident (ctxTops ctx) of
        Just (EVFun code sig frees) -> pure (code, sig, frees)
        _ -> lowerFail
          ("MstgToLlvmBitcode: " ++ what ++ " needs a known function")
  _ -> lowerFail ("MstgToLlvmBitcode: " ++ what ++ " needs a known function")

-- | @Data.IntMap.Strict.Internal.insertWithKey f k x m@ (see Note
-- [External Linked Callees]): strict Patricia-trie insert
-- transliterated from the pinned @containers-0.8@ sources
-- (@nomatch@ bit test, @left@ unsigned navigation, @link@ with
-- @branchMask@/@mask@, strict @singleton@). The key arrives boxed
-- and is unboxed once; the combiner result is forced before the
-- colliding @Tip@ is built, exactly like the @($!)@ in the source;
-- @x@ is forced on every @singleton@ path, exactly like the source
-- bangs. Recursion runs through one helper per combiner function
-- (named after it, deduplicated by 'ensureHelper'), whose extra
-- leading parameters carry the combiner's captures.
intMapInsertWithKeyBuiltin
  :: Ctx -> AstIdent -> [AstArg] -> M (LlvmValue, LlvmType)
intMapInsertWithKeyBuiltin ctx _callee args = case args of
  [fArg, kArg, xArg, mArg] -> do
    tags <- resolveIntMapTags ctx
    kBox <- forceHeapArg kArg
    xVal <- forceHeapArg xArg
    mVal <- forceHeapArg mArg
    (fCode, fSig, fCaps) <- resolveKnownFun ctx "insertWithKey combiner" fArg
    let helperName = fCode ++ ".imapins"
        capLanes = map snd fCaps
        helperSig = TyFun TyPtr (capLanes ++ [TyPtr, TyPtr, TyPtr]) False
    ensureHelper helperName $
      emitIntHelper helperName TyPtr
        (map (, []) (capLanes ++ [TyPtr, TyPtr, TyPtr])) $ do
          let nCaps = length fCaps
              capArgs = [ValArg k | k <- [0 .. nCaps - 1]]
              kBoxH = ValArg nCaps
              xH = ValArg (nCaps + 1)
              mH = ValArg (nCaps + 2)
          emitIntMapInsert ctx tags helperName helperSig
            fCode fSig capArgs capLanes kBoxH xH mH
    out <- emitV
      (ICall TailNone CCFast helperSig (ValGlobal helperName)
        (map fst fCaps ++ [kBox, xVal, mVal]) [])
    pure (out, TyPtr)
  _ -> lowerFail
    "MstgToLlvmBitcode: insertWithKey needs 4 args"

-- | Emit the recursive insert body shared by the per-combiner
-- helper (see 'intMapInsertWithKeyBuiltin'): transliterated
-- @insertWithKey@ over the real 'IntMap' layout. Every @Bin@ built
-- carries its original prefix; @link@ computes fresh prefixes with
-- the exact bit formulas (@branchMask@ via @llvm.ctlz.i64@,
-- unsigned @left@ navigation, @mask@ recombination).
emitIntMapInsert
  :: Ctx
  -> IntMapTags
  -> String
  -> LlvmType
  -> String
  -> Sig
  -> [LlvmValue]
  -> [LlvmType]
  -> LlvmValue
  -> LlvmValue
  -> LlvmValue
  -> M ()
emitIntMapInsert ctx tags selfName selfSig
    fCode fSig capArgs capLanes kBoxH xH mH = do
  noteBitIntrin "llvm.ctlz.i64"
  k <- unboxTo i64 kBoxH
  om <- forceObj mH
  tm <- loadTag om
  isBin <- emitV (ICmp ICmpEq i64 tm (intConst i64 (imBin tags)))
  isTip <- emitV (ICmp ICmpEq i64 tm (intConst i64 (imTip tags)))
  isNil <- emitV (ICmp ICmpEq i64 tm (intConst i64 (imNil tags)))
  tBin <- fresh "imap.ins.bin"
  tTip <- fresh "imap.ins.tip"
  tNil <- fresh "imap.ins.nil"
  tBad <- fresh "imap.ins.bad"
  tNotBin <- fresh "imap.ins.notbin"
  tNotTip <- fresh "imap.ins.nottip"
  _ <- emit (ICondBr isBin tBin tNotBin)
  beginBlock tNotBin
  _ <- emit (ICondBr isTip tTip tNotTip)
  beginBlock tNotTip
  _ <- emit (ICondBr isNil tNil tBad)
  beginBlock tBad
  trapHere
  -- 'Bin p l r': mismatch links, otherwise descend left\/right.
  beginBlock tBin
  p <- loadWord om 0
  l <- loadPtr om 1
  r <- loadPtr om 2
  nm <- emitIntMapNomatch k p
  tLink <- fresh "imap.ins.link"
  tNav <- fresh "imap.ins.nav"
  _ <- emit (ICondBr nm tLink tNav)
  beginBlock tLink
  s <- emitIntMapSingleton tags kBoxH xH
  out <- emitIntMapLink tags k s p mH
  _ <- emit (IRet (Just (TyPtr, out)))
  beginBlock tNav
  goLeft <- emitIntMapLeft k p
  tGoL <- fresh "imap.ins.gol"
  tGoR <- fresh "imap.ins.gor"
  _ <- emit (ICondBr goLeft tGoL tGoR)
  beginBlock tGoL
  l2 <- emitV
    (ICall TailNone CCFast selfSig (ValGlobal selfName)
      (capArgs ++ [kBoxH, xH, l]) [])
  (b1, _) <- allocObject (intConst i64 (imBin tags))
    [(p, i64), (l2, TyPtr), (r, TyPtr)]
  _ <- emit (IRet (Just (TyPtr, b1)))
  beginBlock tGoR
  r2 <- emitV
    (ICall TailNone CCFast selfSig (ValGlobal selfName)
      (capArgs ++ [kBoxH, xH, r]) [])
  (b2, _) <- allocObject (intConst i64 (imBin tags))
    [(p, i64), (l, TyPtr), (r2, TyPtr)]
  _ <- emit (IRet (Just (TyPtr, b2)))
  -- 'Tip ky y': equal keys combine (forced), otherwise link.
  beginBlock tTip
  ky <- loadWord om 0
  y <- loadPtr om 1
  same <- emitV (ICmp ICmpEq i64 k ky)
  tSame <- fresh "imap.ins.same"
  tDiff <- fresh "imap.ins.diff"
  _ <- emit (ICondBr same tSame tDiff)
  beginBlock tSame
  (z, _) <- callWith TailNone ctx fCode fSig
    (zip capArgs capLanes ++ [(kBoxH, TyPtr), (xH, TyPtr), (y, TyPtr)])
  zf <- forceObj z
  (t1, _) <- allocObject (intConst i64 (imTip tags))
    [(k, i64), (zf, TyPtr)]
  _ <- emit (IRet (Just (TyPtr, t1)))
  beginBlock tDiff
  s2 <- emitIntMapSingleton tags kBoxH xH
  out2 <- emitIntMapLink tags k s2 ky mH
  _ <- emit (IRet (Just (TyPtr, out2)))
  -- 'Nil': singleton.
  beginBlock tNil
  s3 <- emitIntMapSingleton tags kBoxH xH
  _ <- emit (IRet (Just (TyPtr, s3)))
  pure ()

-- | @Data.IntMap.Strict.Internal.$winsert k x m@ (see Note
-- [External Linked Callees]): strict @insert@ -- the pinned
-- @insertWithKey const@ with the value forced -- transliterated from
-- the pinned @containers-0.8@ sources. The key arrives unboxed
-- (@Int#@); the value is forced before the tree is built, exactly
-- like the source bangs. Recursion runs through one shared helper
-- (deduplicated by 'ensureHelper'), which 'fromList1' reuses for
-- every element.
intMapWInsertBuiltin
  :: Ctx -> AstIdent -> [AstArg] -> M (LlvmValue, LlvmType)
intMapWInsertBuiltin ctx _callee args = case args of
  [kArg, xArg, mArg] -> do
    tags <- resolveIntMapTags ctx
    k <- unboxIntArg kArg
    xVal <- forceHeapArg xArg
    mVal <- forceHeapArg mArg
    ensureHelper "mstg.imap.winsert" $
      emitIntHelper "mstg.imap.winsert" TyPtr
        [(i64, []), (TyPtr, []), (TyPtr, [])] $ do
          let kH = ValArg 0
              xH = ValArg 1
              mH = ValArg 2
          emitIntMapWInsert tags kH xH mH
    out <- emitV
      (ICall TailNone CCFast
        (TyFun TyPtr [i64, TyPtr, TyPtr] False)
        (ValGlobal "mstg.imap.winsert") [k, xVal, mVal] [])
    pure (out, TyPtr)
  _ -> lowerFail "MstgToLlvmBitcode: $winsert needs 3 args"

-- | Emit the shared strict-insert helper body (see
-- 'intMapWInsertBuiltin'): the @insert@ recursion with the value
-- forced once upfront. Every colliding @Tip@ keeps the new value,
-- and @link@ computes fresh prefixes with the exact bit formulas.
emitIntMapWInsert :: IntMapTags -> LlvmValue -> LlvmValue -> LlvmValue -> M ()
emitIntMapWInsert tags kH xH mH = do
  noteBitIntrin "llvm.ctlz.i64"
  xf <- forceObj xH
  om <- forceObj mH
  tm <- loadTag om
  isBin <- emitV (ICmp ICmpEq i64 tm (intConst i64 (imBin tags)))
  isTip <- emitV (ICmp ICmpEq i64 tm (intConst i64 (imTip tags)))
  tBin <- fresh "imap.wins.bin"
  tTip <- fresh "imap.wins.tip"
  tNotBin <- fresh "imap.wins.notbin"
  tNotTip <- fresh "imap.wins.nottip"
  tBad <- fresh "imap.wins.bad"
  _ <- emit (ICondBr isBin tBin tNotBin)
  beginBlock tNotBin
  _ <- emit (ICondBr isTip tTip tNotTip)
  beginBlock tNotTip
  isNil <- emitV (ICmp ICmpEq i64 tm (intConst i64 (imNil tags)))
  tNil <- fresh "imap.wins.nil"
  _ <- emit (ICondBr isNil tNil tBad)
  beginBlock tBad
  trapHere
  beginBlock tBin
  p <- loadWord om 0
  l <- loadPtr om 1
  r <- loadPtr om 2
  nm <- emitIntMapNomatch kH p
  tLink <- fresh "imap.wins.link"
  tNav <- fresh "imap.wins.nav"
  _ <- emit (ICondBr nm tLink tNav)
  beginBlock tLink
  (s, _) <- allocObject (intConst i64 (imTip tags))
    [(kH, i64), (xf, TyPtr)]
  out <- emitIntMapLink tags kH s p mH
  _ <- emit (IRet (Just (TyPtr, out)))
  beginBlock tNav
  goLeft <- emitIntMapLeft kH p
  tGoL <- fresh "imap.wins.gol"
  tGoR <- fresh "imap.wins.gor"
  _ <- emit (ICondBr goLeft tGoL tGoR)
  beginBlock tGoL
  l2 <- emitV
    (ICall TailNone CCFast (TyFun TyPtr [i64, TyPtr, TyPtr] False)
      (ValGlobal "mstg.imap.winsert") [kH, xf, l] [])
  (b1, _) <- allocObject (intConst i64 (imBin tags))
    [(p, i64), (l2, TyPtr), (r, TyPtr)]
  _ <- emit (IRet (Just (TyPtr, b1)))
  beginBlock tGoR
  r2 <- emitV
    (ICall TailNone CCFast (TyFun TyPtr [i64, TyPtr, TyPtr] False)
      (ValGlobal "mstg.imap.winsert") [kH, xf, r] [])
  (b2, _) <- allocObject (intConst i64 (imBin tags))
    [(p, i64), (l, TyPtr), (r2, TyPtr)]
  _ <- emit (IRet (Just (TyPtr, b2)))
  beginBlock tTip
  ky <- loadWord om 0
  same <- emitV (ICmp ICmpEq i64 kH ky)
  tSame <- fresh "imap.wins.same"
  tDiff <- fresh "imap.wins.diff"
  _ <- emit (ICondBr same tSame tDiff)
  beginBlock tSame
  (t1, _) <- allocObject (intConst i64 (imTip tags))
    [(kH, i64), (xf, TyPtr)]
  _ <- emit (IRet (Just (TyPtr, t1)))
  beginBlock tDiff
  (s2, _) <- allocObject (intConst i64 (imTip tags))
    [(kH, i64), (xf, TyPtr)]
  out2 <- emitIntMapLink tags kH s2 ky mH
  _ <- emit (IRet (Just (TyPtr, out2)))
  beginBlock tNil
  (t3, _) <- allocObject (intConst i64 (imTip tags))
    [(kH, i64), (xf, TyPtr)]
  _ <- emit (IRet (Just (TyPtr, t3)))
  pure ()

-- | @Data.IntMap.Strict.Internal.fromList1 xs acc@ (see Note
-- [External Linked Callees]): strict left fold inserting every
-- @(key, value)@ pair through the shared 'insert' helper (see
-- 'intMapWInsertBuiltin'), so later pairs win exactly like the
-- pinned @fromListWithKey const@ fold. The spine walk is iterative
-- (slots, no helper); every pair cell is forced and must be @(,)@,
-- and every key must unbox, or lowering refuses loudly.
intMapFromList1Builtin
  :: Ctx -> AstIdent -> [AstArg] -> M (LlvmValue, LlvmType)
intMapFromList1Builtin ctx _callee args = case args of
  [xsArg, accArg] -> do
    tags <- resolveIntMapTags ctx
    pairTag <- linkedCon ctx "GHC.Internal.Tuple" "(,)" 2
    xsVal <- forceHeapArg xsArg
    accVal <- forceHeapArg accArg
    ensureHelper "mstg.imap.winsert" $
      emitIntHelper "mstg.imap.winsert" TyPtr
        [(i64, []), (TyPtr, []), (TyPtr, [])] $
        emitIntMapWInsert tags (ValArg 0) (ValArg 1) (ValArg 2)
    accSlot <- emitV (IAlloca TyPtr (intConst i64 1) (Just 8))
    xsSlot <- emitV (IAlloca TyPtr (intConst i64 1) (Just 8))
    _ <- emit (IStore accVal accSlot Nothing False)
    _ <- emit (IStore xsVal xsSlot Nothing False)
    nilTag <- linkedCon ctx "GHC.Internal.Types" "[]" 0
    consTag <- linkedCon ctx "GHC.Internal.Types" ":" 2
    tLoop <- fresh "imap.fromlist.loop"
    tCheck <- fresh "imap.fromlist.check"
    tStep <- fresh "imap.fromlist.step"
    tDone <- fresh "imap.fromlist.done"
    tBad <- fresh "imap.fromlist.bad"
    _ <- emit (IBr tLoop)
    beginBlock tLoop
    xs <- emitV (ILoad TyPtr xsSlot Nothing False)
    oxs <- forceObj xs
    t <- loadTag oxs
    isNil <- emitV (ICmp ICmpEq i64 t (intConst i64 nilTag))
    _ <- emit (ICondBr isNil tDone tCheck)
    beginBlock tCheck
    isCons <- emitV (ICmp ICmpEq i64 t (intConst i64 consTag))
    _ <- emit (ICondBr isCons tStep tBad)
    beginBlock tBad
    trapHere
    beginBlock tStep
    headCell <- loadPtr oxs 0
    tailCells <- loadPtr oxs 1
    _ <- emit (IStore tailCells xsSlot Nothing False)
    ohead <- forceObj headCell
    ht <- loadTag ohead
    isPair <- emitV (ICmp ICmpEq i64 ht (intConst i64 pairTag))
    tPairOk <- fresh "imap.fromlist.pairok"
    _ <- emit (ICondBr isPair tPairOk tBad)
    beginBlock tPairOk
    kBox <- loadPtr ohead 0
    vBox <- loadPtr ohead 1
    k <- unboxTo i64 kBox
    vf <- forceObj vBox
    acc <- emitV (ILoad TyPtr accSlot Nothing False)
    acc2 <- emitV
      (ICall TailNone CCFast (TyFun TyPtr [i64, TyPtr, TyPtr] False)
        (ValGlobal "mstg.imap.winsert") [k, vf, acc] [])
    _ <- emit (IStore acc2 accSlot Nothing False)
    _ <- emit (IBr tLoop)
    beginBlock tDone
    done <- emitV (ILoad TyPtr accSlot Nothing False)
    pure (done, TyPtr)
  _ -> lowerFail "MstgToLlvmBitcode: fromList1 needs 2 args"

-- | @Data.IntMap.Strict.Internal.$wgo :: Int -> IntMap v -> Int@
-- (see Note [External Linked Callees]): the pinned source is
-- @go n Nil = n; go n (Tip _ _) = n+1; go n (Bin _ l r) = go (go (n+1) l) r@
-- — the @n+1@ at 'Bin' counts the node itself plus @Tip@s. This is an
-- accumulating tail walk: a small stack (spine depth bound) holds
-- pending right subtrees. The stack is a bump area of 1024 slots on
-- the machine stack; exceeding it refuses loudly (fail-closed on
-- pathological depth) rather than corrupting memory.
intMapSizeBuiltin
  :: Ctx -> AstIdent -> [AstArg] -> M (LlvmValue, LlvmType)
intMapSizeBuiltin ctx _callee args = case args of
  [nArg, mArg] -> do
    tags <- resolveIntMapTags ctx
    n <- unboxIntArg nArg
    mVal <- forceHeapArg mArg
    sizeVal <- emitIntMapLen tags n mVal
    pure (sizeVal, i64)
  _ -> lowerFail "MstgToLlvmBitcode: IntMap size needs 2 args"

-- | Iterative @IntMap@ size (see 'intMapSizeBuiltin'): the pinned
-- @go n@ recursion with an explicit 1024-slot machine-stack spine
-- (fail-closed on overflow) and an accumulator slot seeded by the
-- caller's @n@. Every node is forced and must be @Bin@/@Tip@/@Nil@,
-- or lowering refuses loudly.
emitIntMapLen :: IntMapTags -> LlvmValue -> LlvmValue -> M LlvmValue
emitIntMapLen tags n0 m0 = do
  stack <- emitV (IAlloca TyPtr (intConst i64 1024) (Just 8))
  accSlot <- emitV (IAlloca i64 (intConst i64 1) (Just 8))
  curSlot <- emitV (IAlloca TyPtr (intConst i64 1) (Just 8))
  depthSlot <- emitV (IAlloca i64 (intConst i64 1) (Just 8))
  _ <- emit (IStore n0 accSlot Nothing False)
  _ <- emit (IStore m0 curSlot Nothing False)
  _ <- emit (IStore (intConst i64 0) depthSlot Nothing False)
  tLoop <- fresh "imap.len.loop"
  tPush <- fresh "imap.len.push"
  tPushBody <- fresh "imap.len.pushbody"
  tTipQ <- fresh "imap.len.tipq"
  tTipIncr <- fresh "imap.len.tipincr"
  tNilQ <- fresh "imap.len.nilq"
  tPop <- fresh "imap.len.pop"
  tPopBody <- fresh "imap.len.popbody"
  tDone <- fresh "imap.len.done"
  tBad <- fresh "imap.len.bad"
  _ <- emit (IBr tLoop)
  beginBlock tLoop
  cur <- emitV (ILoad TyPtr curSlot Nothing False)
  ocur <- forceObj cur
  t <- loadTag ocur
  isBin <- emitV (ICmp ICmpEq i64 t (intConst i64 (imBin tags)))
  _ <- emit (ICondBr isBin tPush tTipQ)
  beginBlock tPush
  l <- loadPtr ocur 1
  r <- loadPtr ocur 2
  d <- emitV (ILoad i64 depthSlot Nothing False)
  full <- emitV (ICmp ICmpSge i64 d (intConst i64 1024))
  _ <- emit (ICondBr full tBad tPushBody)
  beginBlock tPushBody
  slot <- emitV (IGetElementPtr True TyPtr stack [d])
  _ <- emit (IStore r slot Nothing False)
  d2 <- emitV (IBinop BAdd [] i64 d (intConst i64 1))
  _ <- emit (IStore d2 depthSlot Nothing False)
  _ <- emit (IStore l curSlot Nothing False)
  _ <- emit (IBr tLoop)
  beginBlock tTipQ
  isTip <- emitV (ICmp ICmpEq i64 t (intConst i64 (imTip tags)))
  _ <- emit (ICondBr isTip tTipIncr tNilQ)
  beginBlock tTipIncr
  a <- emitV (ILoad i64 accSlot Nothing False)
  a2 <- emitV (IBinop BAdd [] i64 a (intConst i64 1))
  _ <- emit (IStore a2 accSlot Nothing False)
  _ <- emit (IBr tPop)
  beginBlock tNilQ
  isNil <- emitV (ICmp ICmpEq i64 t (intConst i64 (imNil tags)))
  _ <- emit (ICondBr isNil tPop tBad)
  beginBlock tPop
  d3 <- emitV (ILoad i64 depthSlot Nothing False)
  empty <- emitV (ICmp ICmpEq i64 d3 (intConst i64 0))
  _ <- emit (ICondBr empty tDone tPopBody)
  beginBlock tPopBody
  d4 <- emitV (IBinop BSub [] i64 d3 (intConst i64 1))
  _ <- emit (IStore d4 depthSlot Nothing False)
  slot2 <- emitV (IGetElementPtr True TyPtr stack [d4])
  r2 <- emitV (ILoad TyPtr slot2 Nothing False)
  _ <- emit (IStore r2 curSlot Nothing False)
  _ <- emit (IBr tLoop)
  beginBlock tBad
  trapHere
  beginBlock tDone
  emitV (ILoad i64 accSlot Nothing False)

-- | @Data.IntMap.Strict.Internal.toAscList :: IntMap v -> [(Key, v)]@
-- (see Note [External Linked Callees]): in-order traversal of the
-- mask-free Patricia tree (@Bin prefix left right@ splits on
-- @zero k m@, left holds the zero branch). The traversal uses an
-- explicit stack of pending @(node)@ frames on the machine stack
-- (spine bound 1024, fail-closed on overflow). Tip yields a @(,)@
-- pair cell; Nil yields nothing. The scheduler case: every allocated
-- pair/cons cell goes through the shared atomic helpers, so the
-- list is built with the same shapes 'forceHeapArg'/'loadTag'
-- expect downstream.
intMapToAscListBuiltin
  :: Ctx -> AstIdent -> [AstArg] -> M (LlvmValue, LlvmType)
intMapToAscListBuiltin ctx _callee args = case args of
  [mArg] -> do
    tags <- resolveIntMapTags ctx
    stack <- emitV (IAlloca TyPtr (intConst i64 1024) (Just 8))
    mVal <- forceHeapArg mArg
    nilTag <- linkedCon ctx "GHC.Internal.Types" "[]" 0
    consTag <- linkedCon ctx "GHC.Internal.Types" ":" 2
    pairTag <- linkedCon ctx "GHC.Internal.Tuple" "(,)" 2
    (nilCon, _) <- allocObject (intConst i64 nilTag) []
    tLoop <- fresh "imap.toasc.loop"
    tPush <- fresh "imap.toasc.push"
    tPushBody <- fresh "imap.toasc.pushbody"
    tTipQ <- fresh "imap.toasc.tipq"
    tTipCell <- fresh "imap.toasc.tipcell"
    tNilQ <- fresh "imap.toasc.nilq"
    tFirst <- fresh "imap.toasc.first"
    tLater <- fresh "imap.toasc.later"
    tAfterTip <- fresh "imap.toasc.aftertip"
    tPop <- fresh "imap.toasc.pop"
    tPopBody <- fresh "imap.toasc.popbody"
    tBad <- fresh "imap.toasc.bad"
    tDone <- fresh "imap.toasc.done"
    depthSlot <- emitV (IAlloca i64 (intConst i64 1) (Just 8))
    curSlot <- emitV (IAlloca TyPtr (intConst i64 1) (Just 8))
    headSlot <- emitV (IAlloca TyPtr (intConst i64 1) (Just 8))
    tailSlot <- emitV (IAlloca TyPtr (intConst i64 1) (Just 8))
    _ <- emit (IStore (intConst i64 0) depthSlot Nothing False)
    _ <- emit (IStore mVal curSlot Nothing False)
    _ <- emit (IStore nilCon headSlot Nothing False)
    _ <- emit (IStore nilCon tailSlot Nothing False)
    _ <- emit (IBr tLoop)
    beginBlock tLoop
    cur <- emitV (ILoad TyPtr curSlot Nothing False)
    ocur <- forceObj cur
    t <- loadTag ocur
    isBin <- emitV (ICmp ICmpEq i64 t (intConst i64 (imBin tags)))
    _ <- emit (ICondBr isBin tPush tTipQ)
    beginBlock tPush
    l <- loadPtr ocur 1
    r <- loadPtr ocur 2
    d <- emitV (ILoad i64 depthSlot Nothing False)
    full <- emitV (ICmp ICmpSge i64 d (intConst i64 1024))
    _ <- emit (ICondBr full tBad tPushBody)
    beginBlock tPushBody
    slot <- emitV (IGetElementPtr True TyPtr stack [d])
    _ <- emit (IStore r slot Nothing False)
    d2 <- emitV (IBinop BAdd [] i64 d (intConst i64 1))
    _ <- emit (IStore d2 depthSlot Nothing False)
    _ <- emit (IStore l curSlot Nothing False)
    _ <- emit (IBr tLoop)
    beginBlock tTipQ
    isTip <- emitV (ICmp ICmpEq i64 t (intConst i64 (imTip tags)))
    _ <- emit (ICondBr isTip tTipCell tNilQ)
    beginBlock tNilQ
    isNil <- emitV (ICmp ICmpEq i64 t (intConst i64 (imNil tags)))
    _ <- emit (ICondBr isNil tPop tBad)
    beginBlock tTipCell
    kBox <- loadPtr ocur 0
    vBox <- loadPtr ocur 1
    v <- forceObj vBox
    (pairCell, _) <- allocObject (intConst i64 pairTag)
      [(kBox, TyPtr), (v, TyPtr)]
    (newCons, _) <- allocObject (intConst i64 consTag)
      [(pairCell, TyPtr), (nilCon, TyPtr)]
    oldHead <- emitV (ILoad TyPtr headSlot Nothing False)
    oheadF <- forceObj oldHead
    ht <- loadTag oheadF
    hIsNil <- emitV (ICmp ICmpEq i64 ht (intConst i64 nilTag))
    _ <- emit (ICondBr hIsNil tFirst tLater)
    beginBlock tFirst
    _ <- emit (IStore newCons headSlot Nothing False)
    _ <- emit (IStore newCons tailSlot Nothing False)
    _ <- emit (IBr tAfterTip)
    beginBlock tLater
    oldTail <- emitV (ILoad TyPtr tailSlot Nothing False)
    otail <- forceObj oldTail
    _ <- storePtrLane otail 1 newCons
    _ <- emit (IStore newCons tailSlot Nothing False)
    _ <- emit (IBr tAfterTip)
    beginBlock tAfterTip
    _ <- emit (IBr tPop)
    beginBlock tPop
    d3 <- emitV (ILoad i64 depthSlot Nothing False)
    empty <- emitV (ICmp ICmpEq i64 d3 (intConst i64 0))
    _ <- emit (ICondBr empty tDone tPopBody)
    beginBlock tPopBody
    d4 <- emitV (IBinop BSub [] i64 d3 (intConst i64 1))
    _ <- emit (IStore d4 depthSlot Nothing False)
    slot2 <- emitV (IGetElementPtr True TyPtr stack [d4])
    r2 <- emitV (ILoad TyPtr slot2 Nothing False)
    _ <- emit (IStore r2 curSlot Nothing False)
    _ <- emit (IBr tLoop)
    beginBlock tBad
    trapHere
    beginBlock tDone
    done <- emitV (ILoad TyPtr headSlot Nothing False)
    pure (done, TyPtr)
  _ -> lowerFail "MstgToLlvmBitcode: IntMap toAscList needs 1 arg"

-- | @GHC.Internal.Classes.eqInt :: Int -> Int -> Bool@ (see Note
-- [External Linked Callees]): the pinned @Eq Int@ method. Both
-- boxes are forced and unboxed, compared as words, and the verdict
-- selects the shared 'True'/'False' globals, exactly like
-- 'eqStringBuiltin' boxes its verdict.
eqIntBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
eqIntBuiltin ctx args = case args of
  [aArg, bArg] -> do
    aBox <- forceHeapArg aArg
    bBox <- forceHeapArg bArg
    a <- unboxTo i64 aBox
    b <- unboxTo i64 bBox
    verdict <- emitV (ICmp ICmpEq i64 a b)
    trueObj <- trueGlobal ctx
    falseObj <- falseGlobal ctx
    v <- branchVal TyPtr verdict
      (pure (trueObj, TyPtr))
      (pure (falseObj, TyPtr))
    pure (v, TyPtr)
  _ -> lowerFail "MstgToLlvmBitcode: eqInt needs 2 args"

-- | @GHC.Internal.List.$wlength :: [a] -> Int#@ (see Note [External
-- Linked Callees]): the pinned length worker. It forces the spine
-- and calls the shared 'mstg.lenAcc' counter (see 'lenAccBuiltin')
-- with a zero seed, so '$wlength' and '$wlenAcc' always agree.
lengthBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
lengthBuiltin ctx args = case args of
  [xsArg] -> do
    tags <- resolveRtTags ctx
    xs <- forceHeapArg xsArg
    checkListHead tags xs
    ensureHelper "mstg.lenAcc" (emitLenAccHelp tags)
    v <- emitV
      (ICall TailNone CCFast (TyFun i64 [TyPtr, i64] False)
        (ValGlobal "mstg.lenAcc") [xs, intConst i64 0] [])
    pure (v, i64)
  _ -> lowerFail "MstgToLlvmBitcode: $wlength needs 1 arg"

-- | @GHC.Internal.Classes.$fEqList_$s$c==1 :: [Char] -> [Char] ->
-- Bool@ (see Note [External Linked Callees]): the pinned
-- @Eq [Char]@ (String) equality worker. GHC specializes the @Eq
-- [a]@ method at @a := Char@ (STG evidence: the iat corpus applies
-- it to 'variant'/'lvl' strings and passes its dictionary sibling
-- '$fEqList_$s$fEqList1' to 'lookup' over 'String' keys), baking the
-- 'Char' element comparison in. The lowering transliterates the
-- pinned @eqList@: both spines forced, @[]@-vs-@[]@ is 'True',
-- @(:)@-vs-@(:)@ compares the unboxed 'Char#' payloads and recurses,
-- and every other shape (length mismatch included) is 'False' --
-- exactly the source catch-all, never a trap.
eqListBuiltin
  :: Ctx -> AstIdent -> [AstArg] -> M (LlvmValue, LlvmType)
eqListBuiltin ctx _callee args = case args of
  [xsArg, ysArg] -> do
    tags <- resolveRtTags ctx
    xs <- forceHeapArg xsArg
    checkListHead tags xs
    ys <- forceHeapArg ysArg
    checkListHead tags ys
    ensureHelper "mstg.eqCharList" (emitEqCharListHelp tags)
    verdict <- emitV
      (ICall TailNone CCFast (TyFun (TyInt 1) [TyPtr, TyPtr] False)
        (ValGlobal "mstg.eqCharList") [xs, ys] [])
    trueObj <- trueGlobal ctx
    falseObj <- falseGlobal ctx
    v <- branchVal TyPtr verdict
      (pure (trueObj, TyPtr))
      (pure (falseObj, TyPtr))
    pure (v, TyPtr)
  _ -> lowerFail "MstgToLlvmBitcode: $fEqList $s$c== needs 2 args"

-- | Emit the 'String' spine equality helper (see 'eqListBuiltin'):
-- the pinned @eqList@ recursion with 'Char' element comparison.
emitEqCharListHelp :: RtTags -> M ()
emitEqCharListHelp tags =
  emitIntHelper "mstg.eqCharList" (TyInt 1)
    [(TyPtr, []), (TyPtr, [])] $ do
    let false1 = ValConst (ConstInt (TyInt 1) 0)
        true1 = ValConst (ConstInt (TyInt 1) 1)
    oa <- forceObj (ValArg 0)
    ob <- forceObj (ValArg 1)
    ta <- loadTag oa
    tb <- loadTag ob
    aNil <- emitV (ICmp ICmpEq i64 ta (intConst i64 (rtNil tags)))
    bNil <- emitV (ICmp ICmpEq i64 tb (intConst i64 (rtNil tags)))
    tBothNil <- fresh "eqchar.bothnil"
    tConsQ <- fresh "eqchar.consq"
    tDoneFalse <- fresh "eqchar.donefalse"
    bothNil <- emitV (IBinop BAnd [] (TyInt 1) aNil bNil)
    _ <- emit (ICondBr bothNil tBothNil tConsQ)
    beginBlock tBothNil
    _ <- emit (IRet (Just (TyInt 1, true1)))
    beginBlock tConsQ
    aCons <- emitV (ICmp ICmpEq i64 ta (intConst i64 (rtCons tags)))
    bCons <- emitV (ICmp ICmpEq i64 tb (intConst i64 (rtCons tags)))
    tCons <- fresh "eqchar.cons"
    bothCons <- emitV (IBinop BAnd [] (TyInt 1) aCons bCons)
    _ <- emit (ICondBr bothCons tCons tDoneFalse)
    beginBlock tCons
    ha <- loadPtr oa 0
    hb <- loadPtr ob 0
    ca <- unboxTo i64 ha
    cb <- unboxTo i64 hb
    headsEq <- emitV (ICmp ICmpEq i64 ca cb)
    tHeadsEq <- fresh "eqchar.headseq"
    _ <- emit (ICondBr headsEq tHeadsEq tDoneFalse)
    beginBlock tHeadsEq
    tla <- loadPtr oa 1
    tlb <- loadPtr ob 1
    rest <- emitV
      (ICall TailNone CCFast (TyFun (TyInt 1) [TyPtr, TyPtr] False)
        (ValGlobal "mstg.eqCharList") [tla, tlb] [])
    _ <- emit (IRet (Just (TyInt 1, rest)))
    beginBlock tDoneFalse
    _ <- emit (IRet (Just (TyInt 1, false1)))
    pure ()

-- | @GHC.Internal.Classes.$fOrdList_$s$ccompare1 :: [Char] ->
-- [Char] -> Ordering@ (see Note [External Linked Callees]): the
-- pinned @Ord [Char]@ worker, specialized at @Char@ like its 'Eq'
-- sibling (STG evidence: the iat corpus applies it to 'Map String'
-- keys). The helper returns @0@/@1@/@2@ for 'LT'/'EQ'/'GT' and the
-- builtin boxes the code into a fresh constructor object, exactly
-- like 'lookupBuiltin' allocates its 'Maybe' results.
ordListCompareBuiltin
  :: Ctx -> AstIdent -> [AstArg] -> M (LlvmValue, LlvmType)
ordListCompareBuiltin ctx _callee args = case args of
  [xsArg, ysArg] -> do
    tags <- resolveRtTags ctx
    xs <- forceHeapArg xsArg
    checkListHead tags xs
    ys <- forceHeapArg ysArg
    checkListHead tags ys
    ensureHelper "mstg.cmpCharList" (emitCmpCharListHelp tags)
    code <- emitV
      (ICall TailNone CCFast (TyFun i64 [TyPtr, TyPtr] False)
        (ValGlobal "mstg.cmpCharList") [xs, ys] [])
    ltTag <- linkedCon ctx "GHC.Internal.Types" "LT" 0
    eqTag <- linkedCon ctx "GHC.Internal.Types" "EQ" 0
    gtTag <- linkedCon ctx "GHC.Internal.Types" "GT" 0
    isLt <- emitV (ICmp ICmpEq i64 code (intConst i64 0))
    isEq <- emitV (ICmp ICmpEq i64 code (intConst i64 1))
    (out, _) <- branchValP TyPtr isLt
      (do (ltObj, _) <- allocObject (intConst i64 ltTag) []
          pure (ltObj, TyPtr))
      (do (eqGt, _) <- branchValP TyPtr isEq
            (do (eqObj, _) <- allocObject (intConst i64 eqTag) []
                pure (eqObj, TyPtr))
            (do (gtObj, _) <- allocObject (intConst i64 gtTag) []
                pure (gtObj, TyPtr))
          pure (eqGt, TyPtr))
    pure (out, TyPtr)
  _ -> lowerFail "MstgToLlvmBitcode: $fOrdList $s$ccompare needs 2 args"

-- | @GHC.Internal.Data.OldList.unlines :: String -> String@ (see
-- Note [External Linked Callees]): the pinned @unlines@ -- @l ++
-- '\\n' : unlines ls@ per line, transliterated with the shared
-- 'mstg.append' (see 'appendBuiltin') and 'consCell'. The spine is
-- forced (the backend's strict-spine contract, matching every other
-- list builtin); a non-list spine refuses loudly via
-- 'checkListHead'.
unlinesBuiltin
  :: Ctx -> AstIdent -> [AstArg] -> M (LlvmValue, LlvmType)
unlinesBuiltin ctx _callee args = case args of
  [xsArg] -> do
    tags <- resolveRtTags ctx
    xs <- forceHeapArg xsArg
    checkListHead tags xs
    ensureHelper "mstg.append" (emitAppendHelp tags)
    ensureHelper "mstg.unlines" (emitUnlinesHelp tags)
    v <- emitV
      (ICall TailNone CCFast (TyFun TyPtr [TyPtr] False)
        (ValGlobal "mstg.unlines") [xs] [])
    pure (v, TyPtr)
  _ -> lowerFail "MstgToLlvmBitcode: unlines needs 1 arg"

-- | Emit the 'unlines' helper (see 'unlinesBuiltin').
emitUnlinesHelp :: RtTags -> M ()
emitUnlinesHelp tags =
  emitIntHelper "mstg.unlines" TyPtr [(TyPtr, [])] $ do
    o <- forceObj (ValArg 0)
    t <- loadTag o
    isNil <- emitV (ICmp ICmpEq i64 t (intConst i64 (rtNil tags)))
    tNil <- fresh "unlines.nil"
    tConsQ <- fresh "unlines.consq"
    tBad <- fresh "unlines.bad"
    tCons <- fresh "unlines.cons"
    _ <- emit (ICondBr isNil tNil tConsQ)
    beginBlock tNil
    (nil, _) <- allocObject (intConst i64 (rtNil tags)) []
    _ <- emit (IRet (Just (TyPtr, nil)))
    beginBlock tConsQ
    isCons <- emitV (ICmp ICmpEq i64 t (intConst i64 (rtCons tags)))
    _ <- emit (ICondBr isCons tCons tBad)
    beginBlock tBad
    trapHere
    beginBlock tCons
    l <- loadPtr o 0
    ls <- loadPtr o 1
    rest <- emitV
      (ICall TailNone CCFast (TyFun TyPtr [TyPtr] False)
        (ValGlobal "mstg.unlines") [ls] [])
    (nlBox, _) <- allocObject (intConst i64 (rtChar tags))
      [(intConst i64 10, i64)]
    nlCell <- consCell (rtCons tags) (nlBox, TyPtr) (rest, TyPtr)
    out <- emitV
      (ICall TailNone CCFast (TyFun TyPtr [TyPtr, TyPtr] False)
        (ValGlobal "mstg.append") [l, nlCell] [])
    _ <- emit (IRet (Just (TyPtr, out)))
    pure ()

-- | @GHC.Internal.Data.OldList.words :: String -> [String]@ (see
-- Note [External Linked Callees]): the pinned @words@ -- drop
-- leading 'isSpace', take the word, recurse on the remainder --
-- with the word built by owned-cell tail append (see
-- 'storePtrLane'; cells are traversal-owned, never shared). The
-- 'isSpace' test is 'mstg.isSpaceOrd' (see 'emitIsSpaceOrdHelp'),
-- pinned empirically against the host compiler.
wordsBuiltin
  :: Ctx -> AstIdent -> [AstArg] -> M (LlvmValue, LlvmType)
wordsBuiltin ctx _callee args = case args of
  [xsArg] -> do
    tags <- resolveRtTags ctx
    xs <- forceHeapArg xsArg
    checkListHead tags xs
    ensureHelper "mstg.isSpaceOrd" emitIsSpaceOrdHelp
    ensureHelper "mstg.words" (emitWordsHelp tags)
    v <- emitV
      (ICall TailNone CCFast (TyFun TyPtr [TyPtr] False)
        (ValGlobal "mstg.words") [xs] [])
    pure (v, TyPtr)
  _ -> lowerFail "MstgToLlvmBitcode: words needs 1 arg"

-- | Emit the 'isSpace' classifier (see 'wordsBuiltin'): @i64 -> i1@
-- over the 'Char#' code point. The admitted set is pinned by native
-- execution of the host compiler's 'Data.Char.isSpace': @09-0D@
-- (@\\t\\n\\v\\f\\r@), @20@, @A0@, @1680@, @2000-200A@, @202F@,
-- @205F@, @3000@. Notably @0085@ (NEL), @2028@ and @2029@ are out,
-- so a White_Space-table guess would be wrong here; the ranges
-- below reproduce the probed verdicts exactly.
emitIsSpaceOrdHelp :: M ()
emitIsSpaceOrdHelp =
  emitIntHelper "mstg.isSpaceOrd" (TyInt 1) [(i64, [])] $ do
    let c = ValArg 0
        is b v = emitV (ICmp b i64 c v)
    lo <- emitV (IBinop BSub [] i64 c (intConst i64 9))
    in09D <- emitV (ICmp ICmpUle i64 lo (intConst i64 4))
    sp20 <- is ICmpEq (intConst i64 0x20)
    nbsp <- is ICmpEq (intConst i64 0xA0)
    ogham <- is ICmpEq (intConst i64 0x1680)
    lo2 <- emitV (IBinop BSub [] i64 c (intConst i64 0x2000))
    inEn <- emitV (ICmp ICmpUle i64 lo2 (intConst i64 0xA))
    narrow <- is ICmpEq (intConst i64 0x202F)
    medium <- is ICmpEq (intConst i64 0x205F)
    ideographic <- is ICmpEq (intConst i64 0x3000)
    r1 <- emitV (IBinop BOr [] (TyInt 1) in09D sp20)
    r2 <- emitV (IBinop BOr [] (TyInt 1) r1 nbsp)
    r3 <- emitV (IBinop BOr [] (TyInt 1) r2 ogham)
    r4 <- emitV (IBinop BOr [] (TyInt 1) r3 inEn)
    r5 <- emitV (IBinop BOr [] (TyInt 1) r4 narrow)
    r6 <- emitV (IBinop BOr [] (TyInt 1) r5 medium)
    r7 <- emitV (IBinop BOr [] (TyInt 1) r6 ideographic)
    _ <- emit (IRet (Just (TyInt 1, r7)))
    pure ()

-- | Emit the 'words' helper (see 'wordsBuiltin'): the pinned
-- @words@ recursion. The drop loop skips 'isSpace' heads; the span
-- loop appends non-space heads to the owned word spine (see
-- 'storePtrLane') and emits @word : words rest@ on the space or
-- end. Every forced node must be @[]@/@(:)@ and every head must
-- unbox as 'Char#', or lowering refuses loudly.
emitWordsHelp :: RtTags -> M ()
emitWordsHelp tags =
  emitIntHelper "mstg.words" TyPtr [(TyPtr, [])] $ do
    let spaceSig = TyFun (TyInt 1) [i64] False
        selfSig = TyFun TyPtr [TyPtr] False
    curSlot <- emitV (IAlloca TyPtr (intConst i64 1) (Just 8))
    whSlot <- emitV (IAlloca TyPtr (intConst i64 1) (Just 8))
    wtSlot <- emitV (IAlloca TyPtr (intConst i64 1) (Just 8))
    restSlot <- emitV (IAlloca TyPtr (intConst i64 1) (Just 8))
    _ <- emit (IStore (ValArg 0) curSlot Nothing False)
    (nilW, _) <- allocObject (intConst i64 (rtNil tags)) []
    tDrop <- fresh "words.drop"
    tDropCons <- fresh "words.dropcons"
    tSpanInit <- fresh "words.spaninit"
    tSpan <- fresh "words.span"
    tSpanCons <- fresh "words.spancons"
    tTakeIt <- fresh "words.takeit"
    tWordFirst <- fresh "words.wordfirst"
    tWordLater <- fresh "words.wordlater"
    tEmit <- fresh "words.emit"
    tRetNil <- fresh "words.retnil"
    tBad <- fresh "words.bad"
    _ <- emit (IBr tDrop)
    beginBlock tDrop
    cur <- emitV (ILoad TyPtr curSlot Nothing False)
    ocur <- forceObj cur
    t <- loadTag ocur
    isNil <- emitV (ICmp ICmpEq i64 t (intConst i64 (rtNil tags)))
    _ <- emit (ICondBr isNil tRetNil tDropCons)
    beginBlock tRetNil
    _ <- emit (IRet (Just (TyPtr, nilW)))
    beginBlock tDropCons
    isCons <- emitV (ICmp ICmpEq i64 t (intConst i64 (rtCons tags)))
    _ <- emit (ICondBr isCons tSpanInit tBad)
    beginBlock tBad
    trapHere
    beginBlock tSpanInit
    h <- loadPtr ocur 0
    tl <- loadPtr ocur 1
    ch <- unboxTo i64 h
    sp <- emitV (ICall TailNone CCFast spaceSig
      (ValGlobal "mstg.isSpaceOrd") [ch] [])
    tSkipIt <- fresh "words.skipit"
    tBeginSpan <- fresh "words.beginspan"
    _ <- emit (ICondBr sp tSkipIt tBeginSpan)
    beginBlock tSkipIt
    _ <- emit (IStore tl curSlot Nothing False)
    _ <- emit (IBr tDrop)
    beginBlock tBeginSpan
    _ <- emit (IStore nilW whSlot Nothing False)
    _ <- emit (IStore nilW wtSlot Nothing False)
    _ <- emit (IBr tSpan)
    beginBlock tSpan
    cur2 <- emitV (ILoad TyPtr curSlot Nothing False)
    o2 <- forceObj cur2
    t2 <- loadTag o2
    sNil <- emitV (ICmp ICmpEq i64 t2 (intConst i64 (rtNil tags)))
    tSpanEnd <- fresh "words.spanend"
    _ <- emit (ICondBr sNil tSpanEnd tSpanCons)
    beginBlock tSpanEnd
    _ <- emit (IStore nilW restSlot Nothing False)
    _ <- emit (IBr tEmit)
    beginBlock tSpanCons
    sCons <- emitV (ICmp ICmpEq i64 t2 (intConst i64 (rtCons tags)))
    _ <- emit (ICondBr sCons tTakeIt tBad)
    beginBlock tTakeIt
    h2 <- loadPtr o2 0
    tl2 <- loadPtr o2 1
    ch2 <- unboxTo i64 h2
    sp2 <- emitV (ICall TailNone CCFast spaceSig
      (ValGlobal "mstg.isSpaceOrd") [ch2] [])
    tSpaceEnd <- fresh "words.spaceend"
    tAppendIt <- fresh "words.appendit"
    _ <- emit (ICondBr sp2 tSpaceEnd tAppendIt)
    beginBlock tSpaceEnd
    _ <- emit (IStore tl2 restSlot Nothing False)
    _ <- emit (IBr tEmit)
    beginBlock tAppendIt
    _ <- emit (IStore tl2 curSlot Nothing False)
    (chBox, _) <- allocObject (intConst i64 (rtChar tags))
      [(ch2, i64)]
    (cell, _) <- allocObject (intConst i64 (rtCons tags))
      [(chBox, TyPtr), (nilW, TyPtr)]
    wh <- emitV (ILoad TyPtr whSlot Nothing False)
    owh <- forceObj wh
    wht <- loadTag owh
    whNil <- emitV (ICmp ICmpEq i64 wht (intConst i64 (rtNil tags)))
    _ <- emit (ICondBr whNil tWordFirst tWordLater)
    beginBlock tWordFirst
    _ <- emit (IStore cell whSlot Nothing False)
    _ <- emit (IStore cell wtSlot Nothing False)
    _ <- emit (IBr tSpan)
    beginBlock tWordLater
    wt <- emitV (ILoad TyPtr wtSlot Nothing False)
    owt <- forceObj wt
    _ <- storePtrLane owt 1 cell
    _ <- emit (IStore cell wtSlot Nothing False)
    _ <- emit (IBr tSpan)
    beginBlock tEmit
    word <- emitV (ILoad TyPtr whSlot Nothing False)
    rest <- emitV (ILoad TyPtr restSlot Nothing False)
    tailWords <- emitV
      (ICall TailNone CCFast selfSig (ValGlobal "mstg.words") [rest] [])
    out <- consCell (rtCons tags) (word, TyPtr) (tailWords, TyPtr)
    _ <- emit (IRet (Just (TyPtr, out)))
    pure ()

-- | Emit the 'String' spine comparison helper (see
-- 'ordListCompareBuiltin'): the pinned @compareList@ recursion with
-- unsigned 'Char#' element comparison, returning @0@/@1@/@2@ for
-- 'LT'/'EQ'/'GT'. @[]@-vs-@[]@ is 'EQ'; a nil side against a cons
-- side is 'LT'/'GT'; cons-vs-cons compares heads unsigned and
-- recurses on 'EQ'.
emitCmpCharListHelp :: RtTags -> M ()
emitCmpCharListHelp tags =
  emitIntHelper "mstg.cmpCharList" i64
    [(TyPtr, []), (TyPtr, [])] $ do
    let ltCode = intConst i64 0
        eqCode = intConst i64 1
        gtCode = intConst i64 2
    oa <- forceObj (ValArg 0)
    ob <- forceObj (ValArg 1)
    ta <- loadTag oa
    tb <- loadTag ob
    aNil <- emitV (ICmp ICmpEq i64 ta (intConst i64 (rtNil tags)))
    bNil <- emitV (ICmp ICmpEq i64 tb (intConst i64 (rtNil tags)))
    tANil <- fresh "cmpchar.anil"
    tACons <- fresh "cmpchar.acons"
    tBothCons <- fresh "cmpchar.bothcons"
    tHeadGt <- fresh "cmpchar.headgt"
    _ <- emit (ICondBr aNil tANil tACons)
    beginBlock tANil
    bNilA <- emitV (ICmp ICmpEq i64 tb (intConst i64 (rtNil tags)))
    tBothNil <- fresh "cmpchar.bothnil"
    tBLt <- fresh "cmpchar.blt"
    _ <- emit (ICondBr bNilA tBothNil tBLt)
    beginBlock tBothNil
    _ <- emit (IRet (Just (i64, eqCode)))
    beginBlock tBLt
    _ <- emit (IRet (Just (i64, ltCode)))
    beginBlock tACons
    tBConsQ <- fresh "cmpchar.bconsq"
    tAGt <- fresh "cmpchar.agt"
    _ <- emit (ICondBr bNil tAGt tBConsQ)
    beginBlock tAGt
    _ <- emit (IRet (Just (i64, gtCode)))
    beginBlock tBConsQ
    bCons <- emitV (ICmp ICmpEq i64 tb (intConst i64 (rtCons tags)))
    tBad <- fresh "cmpchar.bad"
    _ <- emit (ICondBr bCons tBothCons tBad)
    beginBlock tBad
    trapHere
    beginBlock tBothCons
    ha <- loadPtr oa 0
    hb <- loadPtr ob 0
    ca <- unboxTo i64 ha
    cb <- unboxTo i64 hb
    headLt <- emitV (ICmp ICmpUlt i64 ca cb)
    headEq <- emitV (ICmp ICmpEq i64 ca cb)
    tHeadLt <- fresh "cmpchar.headlt"
    tHeadEqQ <- fresh "cmpchar.headeqq"
    tRecurse <- fresh "cmpchar.recurse"
    _ <- emit (ICondBr headLt tHeadLt tHeadEqQ)
    beginBlock tHeadLt
    _ <- emit (IRet (Just (i64, ltCode)))
    beginBlock tHeadEqQ
    _ <- emit (ICondBr headEq tRecurse tHeadGt)
    beginBlock tRecurse
    tla <- loadPtr oa 1
    tlb <- loadPtr ob 1
    rest <- emitV
      (ICall TailNone CCFast (TyFun i64 [TyPtr, TyPtr] False)
        (ValGlobal "mstg.cmpCharList") [tla, tlb] [])
    _ <- emit (IRet (Just (i64, rest)))
    beginBlock tHeadGt
    _ <- emit (IRet (Just (i64, gtCode)))
    pure ()
emitIntMapNomatch :: LlvmValue -> LlvmValue -> M LlvmValue
emitIntMapNomatch k p = do
  x <- emitV (IBinop BXor [] i64 k p)
  neg <- emitV (IBinop BSub [] i64 (intConst i64 0) p)
  lowbit <- emitV (IBinop BXor [] i64 p neg)
  masked <- emitV (IBinop BAnd [] i64 x lowbit)
  emitV (ICmp ICmpNe i64 masked (intConst i64 0))

-- | @left k p = i2w k < i2w p@: unsigned navigation (see the pinned
-- @IntTreeCommons@ sources). The bits are identical; only the
-- comparison is unsigned.
emitIntMapLeft :: LlvmValue -> LlvmValue -> M LlvmValue
emitIntMapLeft k p =
  emitV (ICmp ICmpUlt i64 k p)

-- | Strict @singleton@: force the value, then @Tip@ (see the pinned
-- @IntMap@ sources). The key is already unboxed by the caller.
emitIntMapSingleton :: IntMapTags -> LlvmValue -> LlvmValue -> M LlvmValue
emitIntMapSingleton tags kBox x = do
  xf <- forceObj x
  k <- unboxTo i64 kBox
  (t, _) <- allocObject (intConst i64 (imTip tags))
    [(k, i64), (xf, TyPtr)]
  pure t

-- | @link k1 t1 k2 t2@ with @branchMask@/@mask@ (see the pinned
-- @IntMap@ sources): the fresh prefix keeps the highest differing
-- bit, and the smaller key (unsigned) goes left.
emitIntMapLink
  :: IntMapTags -> LlvmValue -> LlvmValue -> LlvmValue -> LlvmValue
  -> M LlvmValue
emitIntMapLink tags k1 t1 k2 t2 = do
  diff <- emitV (IBinop BXor [] i64 k1 k2)
  cz <- emitV
    (ICall TailNone CCC (TyFun i64 [i64, i1] False)
      (ValGlobal "llvm.ctlz.i64") [diff, intConst i1 0] [])
  sh <- emitV (IBinop BSub [] i64 (intConst i64 63) cz)
  m <- emitV (IBinop BShl [] i64 (intConst i64 1) sh)
  negm <- emitV (IBinop BSub [] i64 (intConst i64 0) m)
  maskPart <- emitV (IBinop BXor [] i64 negm m)
  masked <- emitV (IBinop BAnd [] i64 k1 maskPart)
  p <- emitV (IBinop BOr [] i64 masked m)
  k1First <- emitV (ICmp ICmpUlt i64 k1 k2)
  (out, _) <- branchValP TyPtr k1First
    (do (bL, _) <- allocObject (intConst i64 (imBin tags))
          [(p, i64), (t1, TyPtr), (t2, TyPtr)]
        pure (bL, TyPtr))
    (do (bR, _) <- allocObject (intConst i64 (imBin tags))
          [(p, i64), (t2, TyPtr), (t1, TyPtr)]
        pure (bR, TyPtr))
  pure out

-- | Lower the address argument of a CString unpack builtin: any
-- 'TyPtr' (an interned string global or any other 'Addr#') is a byte
-- pointer; anything else is a loud refusal (never an invented address).
-- See Note [CString Unpacking].
unpackAddr :: AstArg -> M LlvmValue
unpackAddr arg = do
  (val, ty) <- lowerArg arg
  case ty of
    TyPtr -> pure val
    _ -> lowerFail
      "MstgToLlvmBitcode: CString unpack needs an address argument"

-- | Call one unpack-append runtime helper. See Note [CString Unpacking].
callUnpackAppend :: String -> LlvmValue -> LlvmValue -> M LlvmValue
callUnpackAppend helper addr rest =
  emitV
    (ICall TailNone CCFast (TyFun TyPtr [TyPtr, TyPtr] False)
      (ValGlobal helper) [addr, rest] [])

-- | @unpackCString# addr@ (and the 'Utf8' variant): unpack a
-- NUL-terminated C string (See Note [CString Unpacking]).
unpackCStringBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
unpackCStringBuiltin ctx args = case args of
  [addrArg] -> do
    addr <- unpackAddr addrArg
    nil <- nilGlobal ctx
    v <- callUnpackAppend "mstg.unpackAppendCString" addr nil
    pure (v, TyPtr)
  _ -> lowerFail "MstgToLlvmBitcode: unpackCString# needs 1 arg"

-- | @unpackCStringUtf8# addr@: UTF-8 decoding variant
-- (See Note [CString Unpacking]).
unpackCStringUtf8Builtin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
unpackCStringUtf8Builtin ctx args = case args of
  [addrArg] -> do
    addr <- unpackAddr addrArg
    nil <- nilGlobal ctx
    v <- callUnpackAppend "mstg.unpackAppendCStringUtf8" addr nil
    pure (v, TyPtr)
  _ -> lowerFail "MstgToLlvmBitcode: unpackCStringUtf8# needs 1 arg"

-- | @unpackAppendCString# addr rest@: Latin-1 appending variant
-- (See Note [CString Unpacking]).
unpackAppendCStringBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
unpackAppendCStringBuiltin ctx args = case args of
  [addrArg, restArg] -> do
    addr <- unpackAddr addrArg
    rest <- forceHeapArg restArg
    tags <- resolveRtTags ctx
    checkListHead tags rest
    v <- callUnpackAppend "mstg.unpackAppendCString" addr rest
    pure (v, TyPtr)
  _ -> lowerFail "MstgToLlvmBitcode: unpackAppendCString# needs 2 args"

-- | @unpackAppendCStringUtf8# addr rest@: UTF-8 appending variant
-- (See Note [CString Unpacking]).
unpackAppendCStringUtf8Builtin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
unpackAppendCStringUtf8Builtin ctx args = case args of
  [addrArg, restArg] -> do
    addr <- unpackAddr addrArg
    rest <- forceHeapArg restArg
    tags <- resolveRtTags ctx
    checkListHead tags rest
    v <- callUnpackAppend "mstg.unpackAppendCStringUtf8" addr rest
    pure (v, TyPtr)
  _ -> lowerFail "MstgToLlvmBitcode: unpackAppendCStringUtf8# needs 2 args"

-- | @hPutStr2 h str True s@: write a @[Char]@ spine, appending
-- @\'\\n\'@ for the 'True' flag. The handle selects the sink by
-- identity (See Note [Standard Handles]): 'stdout' writes to file
-- descriptor 1 via 'mstg.putStr', 'stderr' to file descriptor 2 via
-- 'mstg.putErr'. Any other handle must be a 'withFile1' file object
-- (See Note [Harness File Writes]): its tag is checked against
-- 'fileHandleTag' and the bytes sink through 'mstg.putFile' with the
-- @FILE*@ from payload 0; any other tag traps loudly.
-- See Note [Standard Handles] and See Note [Harness File Writes].
hPutStr2Builtin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
hPutStr2Builtin ctx args = case args of
  [hArg, sArg, nlArg, stArg] -> do
    isStd <- case hArg of
      AstVar h
        | h == stdoutIdent -> pure (Just (ValGlobal "mstg.putStr"))
        | h == stderrIdent -> pure (Just (ValGlobal "mstg.putErr"))
      _ -> pure Nothing
    fileSink <- case isStd of
      Just _ -> pure Nothing
      Nothing -> do
        hObj <- forceHeapArg hArg
        hTag <- loadTag hObj
        isFile <- emitV
          (ICmp ICmpEq i64 hTag (intConst i64 fileHandleTag))
        tFileBad <- fresh "put.notfile"
        tFileOk <- fresh "put.file"
        _ <- emit (ICondBr isFile tFileOk tFileBad)
        beginBlock tFileBad
        trapHere
        beginBlock tFileOk
        Just <$> loadPtr hObj 0
    tags <- resolveRtTags ctx
    sObj <- forceHeapArg sArg
    checkListHead tags sObj
    nlObj <- forceHeapArg nlArg
    nlTag <- loadTag nlObj
    isTrue <- emitV (ICmp ICmpEq i64 nlTag (intConst i64 (rtTrue tags)))
    _ <- findCon ctx boolTrueIdent
    falseTag <- falseConTag ctx
    isFalse <- emitV (ICmp ICmpEq i64 nlTag (intConst i64 falseTag))
    tTrue <- fresh "put.t"
    tCheck <- fresh "put.check"
    tFalse <- fresh "put.f"
    tBad <- fresh "put.badnl"
    tJoin <- fresh "put.join"
    _ <- emit (ICondBr isTrue tTrue tCheck)
    beginBlock tTrue
    _ <- emit (IBr tJoin)
    beginBlock tCheck
    _ <- emit (ICondBr isFalse tFalse tBad)
    beginBlock tBad
    trapHere
    beginBlock tFalse
    _ <- emit (IBr tJoin)
    beginBlock tJoin
    nlFlag <- emitV
      (IPhi (TyInt 1) [(ValConst (ConstInt (TyInt 1) 1), tTrue),
                       (ValConst (ConstInt (TyInt 1) 0), tFalse)])
    _ <- lowerArg stArg
    case (isStd, fileSink) of
      (Just sink, _) -> do
        v <- emitV
          (ICall TailNone CCFast (TyFun (TyStruct False [TyPtr]) [TyPtr, TyInt 1] False)
            sink [sObj, nlFlag] [])
        pure (v, TyStruct False [TyPtr])
      (_, Just file) -> do
        ensureHelper "mstg.putFile" (emitPutFileHelp tags)
        v <- emitV
          (ICall TailNone CCFast (TyFun (TyStruct False [TyPtr]) [TyPtr, TyPtr, TyInt 1] False)
            (ValGlobal "mstg.putFile") [file, sObj, nlFlag] [])
        pure (v, TyStruct False [TyPtr])
      _ -> lowerFail "MstgToLlvmBitcode: internal: hPutStr2 sink missing"
  _ -> lowerFail "MstgToLlvmBitcode: hPutStr2 needs 4 args"

-- | @error cs msg@: print the forced message prefix to file
-- descriptor 2 and abort (See Note [Diagnostic Bottoms]). The
-- 'CallStack' argument is never inspected (it is pure data whose
-- construction cannot diverge), so it is not lowered. Any other
-- argument shape refuses loudly.
-- See Note [Diagnostic Bottoms].
errorBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
errorBuiltin ctx args = case args of
  [_csArg, msgArg] -> do
    msgObj <- forceHeapArg msgArg
    tags <- resolveRtTags ctx
    checkListHead tags msgObj
    _ <- emitV
      (ICall TailNone CCFast (TyFun (TyStruct False [TyPtr]) [TyPtr, TyInt 1] False)
        (ValGlobal "mstg.putErr") [msgObj, ValConst (ConstInt (TyInt 1) 1)] [])
    _ <- emit
      (ICall TailNone CCFast (TyFun TyVoid [] False)
        (ValGlobal "mstg.abort") [] [])
    _ <- emit IUnreachable
    cont <- fresh "error.cont"
    beginBlock cont
    pure (ValConstTy TyPtr ConstUndef, TyPtr)
  _ -> lowerFail
    ("MstgToLlvmBitcode: error needs a CallStack and a message, got: "
       ++ show (length args) ++ " args")

-- | @fail msg [s]@: the 'MonadFail IO' method (see Note [Diagnostic
-- Bottoms]): semantically 'ioError' of 'userError', so force the
-- message, print it to file descriptor 2 and abort exactly like
-- 'errorBuiltin'. The call may or may not carry the state token as
-- an explicit second argument (depending on saturation: 'fail msg'
-- returns an 'IO' closure the state reaches through the generic
-- apply path); an explicit state argument is accepted but never
-- threaded, since the abort never returns and no successor observes
-- it -- the same treatment 'ioErrorBuiltin' gives its state.
-- See Note [Diagnostic Bottoms].
failBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
failBuiltin ctx args = case args of
  [msgArg] -> failAbort msgArg
  [msgArg, _stArg] -> failAbort msgArg
  _ -> lowerFail
    ("MstgToLlvmBitcode: fail needs a message and optional state, got: "
       ++ show (length args) ++ " args")
  where
    failAbort msgArg = do
      msgObj <- forceHeapArg msgArg
      tags <- resolveRtTags ctx
      checkListHead tags msgObj
      _ <- emitV
        (ICall TailNone CCFast (TyFun (TyStruct False [TyPtr]) [TyPtr, TyInt 1] False)
          (ValGlobal "mstg.putErr") [msgObj, ValConst (ConstInt (TyInt 1) 1)] [])
      _ <- emit
        (ICall TailNone CCFast (TyFun TyVoid [] False)
          (ValGlobal "mstg.abort") [] [])
      _ <- emit IUnreachable
      cont <- fresh "fail.cont"
      beginBlock cont
      pure (ValConstTy TyPtr ConstUndef, TyPtr)

-- Note [Frozen Call Stacks and IO Errors]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Pinned base wraps every 'ioError' raise in 'withFrozenCallStack'
-- (see the 'ioError' unfolding: @noinline withFrozenCallStack ip
-- (ioError1 exc)@): operationally 'withFrozenCallStack' is the
-- identity (verified on the pinned oracle: @withFrozenCallStack f =
-- f@ optimizes to @f@), and its purpose is to supply the frozen
-- call stack as the body's own 'HasCallStack' evidence. The backend
-- never materializes call stacks (consistent with the 'cycle1'\/
-- 'head1'\/'lvl' bottoms, which ignore the evidence), so a general
-- lowering supplies the frozen evidence to the body unchanged:
-- @withFrozenCallStack ev f rest...@ lowers as the application @f
-- ev rest...@ through the normal pipeline.
--
-- Only 'ioError' bodies lower today: 'ioError', its worker
-- 'ioError1' and the underlying 'ioException' raiser (which the
-- workers unfold to, carrying the frozen-evidence dictionary past
-- the match) raise the given 'IOException', and the supported
-- fragment has no exception handlers ('catch', STM, concurrency live
-- in an unimplemented RTS subsystem and refuse elsewhere), so a
-- taken raise traps through 'mstg.abort' instead of continuing with
-- a fabricated value, exactly like 'error'. The evidence, exception
-- and state arguments are never lowered: the payload may name an
-- unmaterializable external CAF (like the allocation-site strings
-- behind 'mallocBytes', or the 'PushCallStack' 'ioException3'\/
-- 'ioError5' metadata behind the frozen evidence), and
-- 'errorWithoutStackTrace' sets the precedent of ignoring the
-- payload (See Note [Diagnostic Bottoms]). Any other body shape
-- refuses loudly: a body that must observe the frozen stack
-- (notably 'getCallStack') cannot be served without a call-stack
-- representation, and guessing one would be silent miscompilation.
-- See Note [Frozen Call Stacks and IO Errors] at 'ioErrorBuiltin',
-- 'withFrozenCallStackBuiltin', 'isIoErrorFn' and 'isWfcErrorTail'.

-- | @ioError ev exc s@\/@ioError1 ev exc s@\/@ioException ev exc s@:
-- abort (See Note [Frozen Call Stacks and IO Errors]). The
-- evidence, exception and state arguments are never lowered: the
-- exception payload may name an unmaterializable external CAF (like
-- the allocation-site strings behind 'mallocBytes'), so forcing it
-- would refuse programs whose abort path is perfectly servable;
-- 'errorWithoutStackTrace' sets the precedent of ignoring the
-- payload (See Note [Diagnostic Bottoms]). Any other arity refuses
-- loudly.
ioErrorBuiltin :: [AstArg] -> M (LlvmValue, LlvmType)
ioErrorBuiltin args = case args of
  [_evArg, _excArg, _stArg] -> do
    _ <- emit
      (ICall TailNone CCFast (TyFun TyVoid [] False)
        (ValGlobal "mstg.abort") [] [])
    _ <- emit IUnreachable
    cont <- fresh "ioerror.cont"
    beginBlock cont
    pure (ValConstTy TyPtr ConstUndef, TyPtr)
  _ -> lowerFail
    ("MstgToLlvmBitcode: ioError needs evidence, exception and state, got: "
       ++ show (length args) ++ " args")

-- | @throwIO dict... exc s@: abort (see Note [Exceptions Are
-- Uncatchable]). The dictionaries, exception value and state are
-- never lowered: the payload routinely names unmaterializable
-- external workers (like 'bracket6'\/'bracket2' behind
-- 'modifyMVar_'), so forcing it would refuse programs whose abort
-- path is perfectly servable; 'ioError' sets the precedent of
-- ignoring the payload (see Note [Frozen Call Stacks and IO
-- Errors]). Any empty argument list refuses loudly (a throw with
-- no exception is ill-typed upstream).
throwIOBuiltin :: [AstArg] -> M (LlvmValue, LlvmType)
throwIOBuiltin args = case args of
  (_ : _) -> do
    _ <- emit
      (ICall TailNone CCFast (TyFun TyVoid [] False)
        (ValGlobal "mstg.abort") [] [])
    _ <- emit IUnreachable
    cont <- fresh "throwio.cont"
    beginBlock cont
    pure (ValConstTy TyPtr ConstUndef, TyPtr)
  _ -> lowerFail "MstgToLlvmBitcode: throwIO needs its arguments"

-- | @withFrozenCallStack ev f rest...@: the frozen evidence supplies
-- the body's own evidence argument, so an 'ioError' body aborts
-- exactly like the 'ioError' bottom itself (see Note [Frozen Call
-- Stacks and IO Errors]). The evidence, exception and state
-- arguments are never lowered: 'ioErrorBuiltin' ignores them all,
-- so unmaterializable external CAFs in the payload (like the
-- allocation-site strings behind 'mallocBytes', or 'ioException3'
-- behind 'userError') can never block a servable abort path. Only
-- 'ioError' bodies lower; anything else (including a bare
-- 'withFrozenCallStack' applied to itself) refuses loudly.
-- See Note [Frozen Call Stacks and IO Errors].
withFrozenCallStackBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
withFrozenCallStackBuiltin _ctx args = case args of
  (evArg : AstVar f : restArgs)
    | isIoErrorFn f -> ioErrorBuiltin (evArg : restArgs)
  _ -> lowerFail
    ("MstgToLlvmBitcode: withFrozenCallStack needs an ioError body, got "
       ++ show (length args) ++ " args")

-- | @exitFailure s@: exit the process with status 1
-- (See Note [Diagnostic Bottoms]).
-- See Note [Diagnostic Bottoms].
exitFailureBuiltin :: [AstArg] -> M (LlvmValue, LlvmType)
exitFailureBuiltin args = case args of
  [stArg] -> do
    _ <- emit
      (ICall TailNone CCC (TyFun TyVoid [i32] False)
        (ValGlobal "exit") [intConst i32 1] [])
    _ <- emit IUnreachable
    cont <- fresh "exitfailure.cont"
    beginBlock cont
    (stVal, stTy) <- lowerArg stArg
    stPtr <- coerceTo (stVal, stTy) TyPtr
    buildStruct [TyPtr] [(stPtr, TyPtr)]
  _ -> lowerFail "MstgToLlvmBitcode: exitFailure needs the state token"

-- | @moduleError ev dict msg@: the bytestring bounds-error bottom
-- (See Note [Diagnostic Bottoms]). Same fail-loudly contract as
-- 'error': force the message to WHNF, write it to descriptor 2, and
-- trap. The call-stack evidence and implicit-parameter dictionary
-- are ignored (never materialized, like every other bottom). Any
-- other arity refuses loudly.
-- See Note [Diagnostic Bottoms].
moduleErrorBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
moduleErrorBuiltin ctx args = case args of
  [_evArg, _dictArg, msgArg] -> do
    msgObj <- forceHeapArg msgArg
    tags <- resolveRtTags ctx
    checkListHead tags msgObj
    _ <- emitV
      (ICall TailNone CCFast (TyFun (TyStruct False [TyPtr]) [TyPtr, TyInt 1] False)
        (ValGlobal "mstg.putErr") [msgObj, ValConst (ConstInt (TyInt 1) 1)] [])
    _ <- emit
      (ICall TailNone CCFast (TyFun TyVoid [] False)
        (ValGlobal "mstg.abort") [] [])
    _ <- emit IUnreachable
    cont <- fresh "moduleerror.cont"
    beginBlock cont
    pure (ValConstTy TyPtr ConstUndef, TyPtr)
  _ -> lowerFail
    ("MstgToLlvmBitcode: moduleError needs evidence, dictionary and message, got: "
       ++ show (length args) ++ " args")

-- | @patError msg@: the incomplete-pattern bottom (see Note
-- [Diagnostic Bottoms]). The message arrives unboxed ('Addr#') and
-- names no materializable value, so it aborts exactly like
-- 'errorWithoutStackTrace'. Any other arity refuses loudly.
-- See Note [Diagnostic Bottoms].
patErrorBuiltin :: [AstArg] -> M (LlvmValue, LlvmType)
patErrorBuiltin args = case args of
  [_msgArg] -> do
    _ <- emit
      (ICall TailNone CCFast (TyFun TyVoid [] False)
        (ValGlobal "mstg.abort") [] [])
    _ <- emit IUnreachable
    cont <- fresh "paterror.cont"
    beginBlock cont
    pure (ValConstTy TyPtr ConstUndef, TyPtr)
  _ -> lowerFail "MstgToLlvmBitcode: patError needs one message"

-- | @hSetBuffering1 h mode s@: write-through no-op returning the state
-- (See Note [Buffering Is Write-Through]). The handle must be a
-- variable naming a standard handle; the mode must lower to a
-- 'Buffering' constructor (any of the three modes is accepted, as all
-- are byte-identical under write-through). Anything else refuses
-- loudly.
-- See Note [Buffering Is Write-Through].
hSetBufferingBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
hSetBufferingBuiltin _ctx args = case args of
  [hArg, modeArg, stArg] -> do
    case hArg of
      AstVar h
        | h == stdoutIdent || h == stderrIdent -> pure ()
        | otherwise -> lowerFail
            ("MstgToLlvmBitcode: hSetBuffering1 needs a standard handle, got: "
               ++ show h)
      _ -> lowerFail "MstgToLlvmBitcode: hSetBuffering1 needs a handle variable"
    _ <- forceHeapArg modeArg
    (stVal, stTy) <- lowerArg stArg
    stPtr <- coerceTo (stVal, stTy) TyPtr
    buildStruct [TyPtr] [(stPtr, TyPtr)]
  _ -> lowerFail "MstgToLlvmBitcode: hSetBuffering1 needs 3 args"

-- | The 'False' constructor tag from the document table.
falseConTag :: Ctx -> M Integer
falseConTag ctx = fst <$> findCon ctx (conIdent "GHC.Internal.Types" "False")

-- Note [Program Arguments]
-- ~~~~~~~~~~~~~~~~~~~~~~~~
-- The @C@ entry point of an @IO@ program is @main(i32 %argc, ptr
-- %argv)@ (see 'stashArgvBlocks'); the count and vector are stashed
-- in the @mstg.argc@\/@mstg.argv@ globals before the Haskell action
-- runs. Base's @getArgs@ reaches this backend inlined to the
-- @allocaBytesAligned#@ worker applied to the @getArgs2@ worker
-- (@$wallocaBytesAligned [size, align, getArgs2, state]@ returning an
-- unboxed single @(# [String] #)@): the walloca builtin matches that
-- combination by callee identity and materializes the argument
-- vector as a @[String]@ spine, skipping @argv[0]@ exactly like
-- base (the program name is never part of @getArgs@). The buffer
-- size\/alignment are base's private protocol detail and are never
-- observed (the address flows only to @getArgs2@, whose code is
-- never invoked); any other @allocaBytesAligned#@ action, or a
-- @getArgs2@ reference anywhere else, refuses loudly. Each vector
-- entry is unpacked with the Latin-1 'mstg.unpackAppendCString'
-- helper, so non-ASCII bytes decode exactly as string literals do.
-- See Note [Program Arguments] at 'wallocaGetArgsBuiltin',
-- 'emitGetArgsHelp' and 'stashArgvBlocks'.
--
-- | @$wallocaBytesAligned#@ applied to @getArgs2@: materialize the
-- program argument vector as a @[String]@ spine (see Note [Program
-- Arguments]).
-- See Note [Program Arguments].
wallocaGetArgsBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
wallocaGetArgsBuiltin ctx args = case args of
  [_sizeArg, _alignArg, actArg, _stArg] -> case actArg of
    AstVar f
      | isBaseFn f "GHC.Internal.System.Environment" "getArgs2" -> do
          tags <- resolveRtTags ctx
          ensureHelper "mstg.getArgs" (emitGetArgsHelp ctx tags)
          v <- emitV
            (ICall TailNone CCFast (TyFun TyPtr [] False)
              (ValGlobal "mstg.getArgs") [] [])
          buildStruct [TyPtr] [(v, TyPtr)]
      | otherwise -> lowerFail
          ("MstgToLlvmBitcode: allocaBytesAligned# needs the getArgs2 action, got: "
            ++ show f)
    _ -> lowerFail
      "MstgToLlvmBitcode: allocaBytesAligned# needs a worker action"
  _ -> lowerFail "MstgToLlvmBitcode: allocaBytesAligned# needs 4 args"

-- Note [Harness File Writes]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'withFile1' opens a file, runs the action on the handle, closes
-- the file, and returns the action's result: @withFile1 [path,
-- mode, action, state]@. The path is a @[Char]@ spine packed to a
-- NUL-terminated buffer ('mstg.packCString'); the mode maps
-- 'WriteMode'\/'AppendMode'\/'ReadMode' to @\"w\"@\/@\"a\"@\/@\"r\"@
-- ('ReadWriteMode' refuses loudly); the action must be a known
-- function taking the handle plus the trailing state slot (exactly
-- like 'runMainIO1' actions plus the handle, checked the same way);
-- the file is closed before returning, so the result never observes
-- an open descriptor. A null 'fopen' result traps loudly instead of
-- running the action without a file.
--
-- File handles are heap objects tagged 'fileHandleTag' (@-2@) with
-- the @FILE*@ in payload 0's pointer lane. Data tags are positive
-- (@1..@, see the constructor table), @0@ is the thunk tag and @-1@
-- the indirection tag, so @-2@ is disjoint from every object tag
-- the backend produces; 'mstg.forceThunk' passes it through
-- untouched (it acts only on @0@\/@-1@). 'hPutStr2' recognizes the
-- tag after the 'stdout'\/'stderr' identity checks and sinks bytes
-- through 'mstg.putFile'; any other tag there still refuses
-- loudly. Handles never escape to code that could forge the tag:
-- the only producer is 'withFile1'.
-- See Note [Harness File Writes] at 'withFile1Builtin',
-- 'emitPackCStringHelp', 'emitPutFileHelp' and 'hPutStr2Builtin'.
--
-- | A 'withFile1' file-handle object tag. Disjoint from every tag
-- the backend produces (See Note [Harness File Writes]).
fileHandleTag :: Integer
fileHandleTag = -2

-- | 'IOMode' constructor identities (See Note [Harness File Writes]).
writeModeIdent, appendModeIdent, readModeIdent :: AstIdent
writeModeIdent = conIdent "GHC.Internal.IO.IOMode" "WriteMode"
appendModeIdent = conIdent "GHC.Internal.IO.IOMode" "AppendMode"
readModeIdent = conIdent "GHC.Internal.IO.IOMode" "ReadMode"

-- | @withFile1 [path, mode, action, state]@: open, bracket, and
-- close (See Note [Harness File Writes]).
-- See Note [Harness File Writes].
withFile1Builtin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
withFile1Builtin ctx args = case args of
  [pathArg, modeArg, actArg, _stArg] -> do
    tags <- resolveRtTags ctx
    pathObj <- forceHeapArg pathArg
    checkListHead tags pathObj
    ensureHelper "mstg.packCString" (emitPackCStringHelp tags)
    cpath <- emitV
      (ICall TailNone CCFast (TyFun TyPtr [TyPtr] False)
        (ValGlobal "mstg.packCString") [pathObj] [])
    modeStr <- case modeArg of
      AstVar m
        -- Nullary mode constructors in value position carry the 'v'
        -- twin of the declared 'd' identity; normalize with 'conTwin'
        -- before comparing (see Note [Prune Keeps Twin-Spelled
        -- Constructor Uses]).
        | conTwin m == writeModeIdent -> fst <$> internString "77"
        | conTwin m == appendModeIdent -> fst <$> internString "61"
        | conTwin m == readModeIdent -> fst <$> internString "72"
        | otherwise -> lowerFail
            ("MstgToLlvmBitcode: withFile1 needs a write/append/read mode, got: "
              ++ show m)
      _ -> lowerFail "MstgToLlvmBitcode: withFile1 needs a mode constructor"
    file <- emitV
      (ICall TailNone CCC (TyFun TyPtr [TyPtr, TyPtr] False)
        (ValGlobal "fopen") [cpath, modeStr] [])
    _ <- emit
      (ICall TailNone CCC (TyFun TyVoid [TyPtr] False)
        (ValGlobal "free") [cpath] [])
    isNull <- emitV
      (ICmp ICmpEq TyPtr file (ValConstTy TyPtr ConstNull))
    tNull <- fresh "withfile.null"
    tOpen <- fresh "withfile.open"
    _ <- emit (ICondBr isNull tNull tOpen)
    beginBlock tNull
    trapHere
    beginBlock tOpen
    (handle, _) <- allocObject (intConst i64 fileHandleTag) [(file, TyPtr)]
    (code, sig, frees) <- case actArg of
      AstVar f -> do
        found <- lookupEnv f
        mine <- case found of
          Just (EVFun funCode funSig freevals) ->
            pure (funCode, funSig, freevals)
          _ -> case lookup f (ctxTops ctx) of
            Just (EVFun funCode funSig freevals) ->
              pure (funCode, funSig, freevals)
            _ -> lowerFail
              ("MstgToLlvmBitcode: withFile1 needs a known function action, got: "
                ++ show f)
        case mine of
          (funCode, funSig, freevals)
            | not (sigCap funSig)
            , null (sigOverflow funSig)
            , sigCallParams funSig == map snd freevals ++ [TyPtr, i64] ->
                pure (funCode, funSig, freevals)
            | otherwise -> lowerFail
                ("MstgToLlvmBitcode: withFile1 action must take the handle "
                  ++ "plus the state slot, got: " ++ show f)
      _ -> lowerFail "MstgToLlvmBitcode: withFile1 needs a function action"
    ensureHelper "mstg.putFile" (emitPutFileHelp tags)
    (result, resultTy) <- callWith TailNone ctx code sig
      (frees ++ [(handle, TyPtr), (voidDummy, i64)])
    _ <- emitV
      (ICall TailNone CCC (TyFun i32 [TyPtr] False)
        (ValGlobal "fclose") [file] [])
    pure (result, resultTy)
  _ -> lowerFail "MstgToLlvmBitcode: withFile1 needs 4 args"

-- Note [Foreign Text Encoding]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'CString' IO in base ('withCString', the worker
-- '@$wwithCString@') runs through a 'TextEncoding' obtained from
-- 'getForeignEncoding': the caller applies the encoding's
-- 'mkTextEncoder' field to the state token and passes the resulting
-- encoder action to the worker, which brackets an encoder buffer.
-- The supported fragment needs only the packing half: the foreign
-- encoding on the pinned darwin profile is UTF-8, so
-- 'getForeignEncodingBuiltin' materializes a synthetic
-- 'TextEncoding' object (name spine @"UTF-8"@, a trapping decoder
-- maker, and a maker closure whose application returns a dummy
-- encoder object), and the 'withCString' builtins pack the string
-- themselves with 'mstg.packCStringUtf8', apply the action to the
-- packed pointer, and free it -- the encoder argument is never
-- lowered. Programs that actually decode through the foreign
-- decoder fail loudly at the trapping maker instead of silently
-- misdecoding. See 'getForeignEncodingBuiltin',
-- 'withCStringWorkerBuiltin' and 'emitPackCStringUtf8Help'.

-- | Signature of the synthetic 'mkTextEncoder' maker closure.
foreignTextEncoderSig :: Sig
foreignTextEncoderSig = Sig [i64] (TyStruct False [TyPtr]) False []

-- | @mstg.mkForeignTextEncoder(state) -> {# encoder #}@: return a
-- dummy encoder object in a 'MkSolo#' box (See Note [Foreign Text
-- Encoding]). The object is never inspected by the 'withCString'
-- builtins, which pack the string directly.
emitForeignTextEncoderHelp :: M ()
emitForeignTextEncoderHelp = do
  let name = "mstg.mkForeignTextEncoder"
  ((), blocks, _) <- withFuncBody (name ++ ".entry") [] $ do
    (obj, _) <- allocObject (intConst i64 0)
      [(ValConstTy TyPtr ConstNull, TyPtr)]
    (v, _) <- buildStruct [TyPtr] [(obj, TyPtr)]
    _ <- emit (IRet (Just (TyStruct False [TyPtr], v)))
    pure ()
  checkBlocks blocks
  addFunc
    (mkFunc name LInternal CCFast (TyStruct False [TyPtr])
      [(i64, [])] [] [] blocks)

-- | @mstg.trapTextDecoder(state)@ (See Note [Foreign Text
-- Encoding]): decoding through the synthetic foreign encoding is
-- unsupported and traps loudly.
emitTrapTextDecoderHelp :: M ()
emitTrapTextDecoderHelp = do
  let name = "mstg.trapTextDecoder"
  ((), blocks, _) <- withFuncBody (name ++ ".entry") [] $ do
    trapHere
    pure ()
  checkBlocks blocks
  addFunc
    (mkFunc name LInternal CCFast (TyStruct False [TyPtr])
      [(i64, [])] [] [] blocks)

-- | @getForeignEncoding state@: the synthetic foreign
-- 'TextEncoding' in a 'MkSolo#' box (See Note [Foreign Text
-- Encoding]).
getForeignEncodingBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
getForeignEncodingBuiltin ctx args = case args of
  [stArg] -> do
    _ <- lowerArg stArg
    (_, tag, _) <- findExtCon ctx
      "GHC.Internal.IO.Encoding.Types" "TextEncoding"
    registerClosure "mstg.mkForeignTextEncoder"
      foreignTextEncoderSig []
    registerClosure "mstg.trapTextDecoder"
      foreignTextEncoderSig []
    ensureHelper "mstg.mkForeignTextEncoder" emitForeignTextEncoderHelp
    ensureHelper "mstg.trapTextDecoder" emitTrapTextDecoderHelp
    tags <- resolveRtTags ctx
    ensureHelper "mstg.unpackAppendCString"
      (emitUnpackAppendCStringHelp (rtCons tags) (rtChar tags))
    (encPtr, _) <- internString "5554462d38"
    nil <- nilGlobal ctx
    nameSpine <- callUnpackAppend "mstg.unpackAppendCString" encPtr nil
    mkDec <- materializeClosure "mstg.trapTextDecoder" []
    mkEnc <- materializeClosure "mstg.mkForeignTextEncoder" []
    (encObj, _) <- allocObject (intConst i64 tag)
      [ (nameSpine, TyPtr), mkDec, mkEnc ]
    buildStruct [TyPtr] [(encObj, TyPtr)]
  _ -> lowerFail
    "MstgToLlvmBitcode: getForeignEncoding needs 1 arg"

-- | Shared 'CString' bracket behind '@$wwithCString@' and
-- 'withCString' (See Note [Foreign Text Encoding]): UTF-8 pack the
-- string, apply the known action to the packed pointer plus the
-- state slot, free the buffer, and return the action result.
withCStringCore :: Ctx -> AstArg -> AstArg -> M (LlvmValue, LlvmType)
withCStringCore ctx strArg actArg = do
  tags <- resolveRtTags ctx
  sObj <- forceHeapArg strArg
  checkListHead tags sObj
  ensureHelper "mstg.packCStringUtf8" (emitPackCStringUtf8Help tags)
  cs <- emitV
    (ICall TailNone CCFast (TyFun TyPtr [TyPtr] False)
      (ValGlobal "mstg.packCStringUtf8") [sObj] [])
  -- A 'CString' value is a 'Ptr' constructor object around the
  -- packed buffer: actions destructure the constructor to reach
  -- the address lane.
  (_, ptrTag, _) <- findExtCon ctx "GHC.Internal.Ptr" "Ptr"
  (csObj, _) <- allocObject (intConst i64 ptrTag) [(cs, TyPtr)]
  (code, sig, frees) <- case actArg of
    AstVar f -> do
      found <- lookupEnv f
      mine <- case found of
        Just (EVFun funCode funSig freevals) ->
          pure (funCode, funSig, freevals)
        _ -> case lookup f (ctxTops ctx) of
          Just (EVFun funCode funSig freevals) ->
            pure (funCode, funSig, freevals)
          _ -> lowerFail
            ("MstgToLlvmBitcode: withCString needs a known function "
              ++ "action, got: " ++ show f)
      case mine of
        (funCode, funSig, freevals)
          | sigUserRegs funSig ++ sigOverflow funSig
              == map snd freevals ++ [TyPtr, i64] ->
              pure (funCode, funSig, freevals)
          | otherwise -> lowerFail
              ("MstgToLlvmBitcode: withCString action must take the "
                ++ "CString plus the state slot, got: " ++ show f)
    _ -> lowerFail "MstgToLlvmBitcode: withCString needs a function action"
  (result, resultTy) <- callWith TailNone ctx code sig
    (frees ++ [(csObj, TyPtr), (voidDummy, i64)])
  _ <- emit
    (ICall TailNone CCC (TyFun TyVoid [TyPtr] False)
      (ValGlobal "free") [cs] [])
  pure (result, resultTy)

-- | @$wwithCString encIO str act state@ (See Note [Foreign Text
-- Encoding]): the encoder argument is not lowered; the bracket
-- packs UTF-8 directly.
withCStringWorkerBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
withCStringWorkerBuiltin ctx args = case args of
  [_encArg, strArg, actArg, _stArg] -> withCStringCore ctx strArg actArg
  _ -> lowerFail "MstgToLlvmBitcode: $wwithCString needs 4 args"

-- | @withCString str act state@ (See Note [Foreign Text Encoding]).
withCStringBuiltin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
withCStringBuiltin ctx args = case args of
  [strArg, actArg, _stArg] -> withCStringCore ctx strArg actArg
  _ -> lowerFail "MstgToLlvmBitcode: withCString needs 3 args"

-- | @runMainIO1 act s@: run the action on the state token, returning
-- the resulting state. The action must be a known function taking the
-- state as its final argument.
runMainIO1Builtin :: Ctx -> [AstArg] -> M (LlvmValue, LlvmType)
runMainIO1Builtin ctx args = case args of
  [actArg, sArg] -> do
    (name, sig, freevals) <- case actArg of
      AstVar f -> do
        found <- lookupEnv f
        case found of
          Just (EVFun code funSig frees) -> pure (code, funSig, frees)
          _ -> lowerFail
            "MstgToLlvmBitcode: runMainIO1 needs a known function action"
      _ -> lowerFail
        "MstgToLlvmBitcode: runMainIO1 needs a known function action"
    let params = sigParams sig
    (sVal, sTy) <- lowerArg sArg
    -- See Note [Total Indexing] in 'LlvmBitcodeAst': the state rides
    -- the last slot, so a non-empty parameter list splits totally.
    actuals <- case snocView params of
      Nothing -> lowerFail
        "MstgToLlvmBitcode: runMainIO1 action takes no state"
      Just (_, wantTy)
        | length params == length freevals + 1 -> do
            sActual <- coerceTo (sVal, sTy) wantTy
            pure (freevals ++ [(sActual, wantTy)])
        | otherwise -> lowerFail
            "MstgToLlvmBitcode: runMainIO1 action shape unsupported"
    (v, t) <- callWith TailNone ctx name sig actuals
    case t of
      TyStruct False [st] -> do
        comp <- emitV (IExtractValue v [0])
        out <- coerceTo (comp, st) TyPtr
        pure (out, TyPtr)
      TyPtr -> pure (v, TyPtr)
      _ -> lowerFail
        "MstgToLlvmBitcode: runMainIO1 action result shape unsupported"
  _ -> lowerFail "MstgToLlvmBitcode: runMainIO1 needs 2 args"

-- | Emit one zero-initialized @i64@ stack slot holding the given value.
stackSlot :: (LlvmValue, LlvmType) -> M LlvmValue
stackSlot (val, ty) = do
  slot <- emitV (IAlloca ty (intConst i64 1) Nothing)
  _ <- emit (IStore val slot Nothing False)
  pure slot

-- | @mstg.itos(n, rest)@: exact decimal rendering of any 'Int#'
-- (unsigned negate is exact for 'minBound'), appended to @rest@.
emitItosHelp :: M ()
emitItosHelp = do
  let name = "mstg.itos"
      sig = TyFun TyPtr [i64, TyPtr] False
  ((), blocks, _) <- withFuncBody (name ++ ".entry") [] $ do
    let n = ValArg 0
        rest = ValArg 1
        call v r =
          emitV (ICall TailNone CCFast sig (ValGlobal name) [v, r] [])
        digit v =
          emitV (IBinop BAdd [] i64 v (intConst i64 48))
    neg <- emitV (ICmp ICmpSlt i64 n (intConst i64 0))
    out <- branchVal TyPtr neg
      (do mag <- emitV (IBinop BSub [] i64 (intConst i64 0) n)
          r <- call mag rest
          d <- consCharCell (intConst i64 45) r
          pure (d, TyPtr))
      (do small <- emitV (ICmp ICmpUlt i64 n (intConst i64 10))
          vSmall <- branchVal TyPtr small
            (do ch <- digit n
                d <- consCharCell ch rest
                pure (d, TyPtr))
            (do q <- emitV (IBinop BUDiv [] i64 n (intConst i64 10))
                r <- emitV (IBinop BURem [] i64 n (intConst i64 10))
                ch <- digit r
                inner <- consCharCell ch rest
                v <- call q inner
                pure (v, TyPtr))
          pure (vSmall, TyPtr))
    _ <- emit (IRet (Just (TyPtr, out)))
    pure ()
  checkBlocks blocks
  addFunc (mkFunc name LInternal CCFast TyPtr [(i64, []), (TyPtr, [])] [] [] blocks)

-- | @mstg.showWord(w, rest)@: exact decimal rendering of any 'Word#'.
emitShowWordHelp :: M ()
emitShowWordHelp = do
  let name = "mstg.showWord"
      sig = TyFun TyPtr [i64, TyPtr] False
  ((), blocks, _) <- withFuncBody (name ++ ".entry") [] $ do
    let w = ValArg 0
        rest = ValArg 1
        call v r =
          emitV (ICall TailNone CCFast sig (ValGlobal name) [v, r] [])
        digit v =
          emitV (IBinop BAdd [] i64 v (intConst i64 48))
    small <- emitV (ICmp ICmpUlt i64 w (intConst i64 10))
    out <- branchVal TyPtr small
      (do ch <- digit w
          d <- consCharCell ch rest
          pure (d, TyPtr))
      (do q <- emitV (IBinop BUDiv [] i64 w (intConst i64 10))
          r <- emitV (IBinop BURem [] i64 w (intConst i64 10))
          ch <- digit r
          inner <- consCharCell ch rest
          v <- call q inner
          pure (v, TyPtr))
    _ <- emit (IRet (Just (TyPtr, out)))
    pure ()
  checkBlocks blocks
  addFunc (mkFunc name LInternal CCFast TyPtr [(i64, []), (TyPtr, [])] [] [] blocks)

-- | @mstg.consChars(dig, idx, nd, rest)@: cons-chain of bytes
-- @dig[idx..nd)@ ahead of @rest@.
emitConsCharsHelp :: M ()
emitConsCharsHelp = do
  let name = "mstg.consChars"
      sig = TyFun TyPtr [TyPtr, i64, i64, TyPtr] False
  ((), blocks, _) <- withFuncBody (name ++ ".entry") [] $ do
    let dig = ValArg 0
        idx = ValArg 1
        nd = ValArg 2
        rest = ValArg 3
        call i =
          emitV
            (ICall TailNone CCFast sig (ValGlobal name) [dig, i, nd, rest] [])
    more <- emitV (ICmp ICmpSlt i64 idx nd)
    out <- branchVal TyPtr more
      (do addr <- emitV (IGetElementPtr True (TyInt 8) dig [idx])
          ch <- emitV (ILoad (TyInt 8) addr Nothing False)
          next <- emitV (IBinop BAdd [] i64 idx (intConst i64 1))
          r <- call next
          ch64 <- emitV (ICast CZExt ch i64)
          d <- consCharCell ch64 r
          pure (d, TyPtr))
      (pure (rest, TyPtr))
    _ <- emit (IRet (Just (TyPtr, out)))
    pure ()
  checkBlocks blocks
  addFunc
    (mkFunc name LInternal CCFast TyPtr
      [(TyPtr, []), (i64, []), (i64, []), (TyPtr, [])] [] [] blocks)

-- | @mstg.intPartPad(e, dig, idx, nd, rest)@: @e@ integer digits from
-- @dig[idx..]@ (zero-padded) ahead of @rest@.
emitIntPartPadHelp :: M ()
emitIntPartPadHelp = do
  let name = "mstg.intPartPad"
      sig = TyFun TyPtr [i64, TyPtr, i64, i64, TyPtr] False
  ((), blocks, _) <- withFuncBody (name ++ ".entry") [] $ do
    let e = ValArg 0
        dig = ValArg 1
        idx = ValArg 2
        nd = ValArg 3
        rest = ValArg 4
        call ne ni =
          emitV
            (ICall TailNone CCFast sig (ValGlobal name) [ne, dig, ni, nd, rest]
              [])
    done <- emitV (ICmp ICmpEq i64 e (intConst i64 0))
    out <- branchVal TyPtr done
      (pure (rest, TyPtr))
      (do have <- emitV (ICmp ICmpSlt i64 idx nd)
          addr <- emitV (IGetElementPtr True (TyInt 8) dig [idx])
          byte <- emitV (ILoad (TyInt 8) addr Nothing False)
          ch <- emitV
            (ISelect (TyInt 8) have byte (ValConst (ConstInt (TyInt 8) 48)))
          e1 <- emitV (IBinop BSub [] i64 e (intConst i64 1))
          iNext <- emitV (IBinop BAdd [] i64 idx (intConst i64 1))
          r <- call e1 iNext
          ch64 <- emitV (ICast CZExt ch i64)
          d <- consCharCell ch64 r
          pure (d, TyPtr))
    _ <- emit (IRet (Just (TyPtr, out)))
    pure ()
  checkBlocks blocks
  addFunc
    (mkFunc name LInternal CCFast TyPtr
      [(i64, []), (TyPtr, []), (i64, []), (i64, []), (TyPtr, [])] [] [] blocks)

-- | @mstg.countDigits(r) -> i64@: decimal digit count of @r@
-- (See Note [Integer ShowsPrec Worker]). Every call site passes
-- @r < 10^18@, so the self-recursion depth is bounded by 18
-- (native stack frames, like 'mstg.append').
emitCountDigitsHelp :: M ()
emitCountDigitsHelp = do
  let name = "mstg.countDigits"
      sig = TyFun i64 [i64] False
  ((), blocks, _) <- withFuncBody (name ++ ".entry") [] $ do
    let r = ValArg 0
        call v =
          emitV (ICall TailNone CCFast sig (ValGlobal name) [v] [])
    small <- emitV (ICmp ICmpUlt i64 r (intConst i64 10))
    out <- branchVal i64 small
      (pure (intConst i64 1, i64))
      (do q <- emitV (IBinop BUDiv [] i64 r (intConst i64 10))
          k <- call q
          v <- emitV (IBinop BAdd [] i64 k (intConst i64 1))
          pure (v, i64))
    _ <- emit (IRet (Just (i64, out)))
    pure ()
  checkBlocks blocks
  addFunc (mkFunc name LInternal CCFast i64 [(i64, [])] [] [] blocks)

-- | @mstg.showsPad18(r, tail) -> ptr@: @r@ (@< 10^18@) zero-padded
-- to exactly 18 decimal digits ahead of @tail@ (see Note [Integer
-- ShowsPrec Worker]): the digit count plus 'mstg.zerosFill' ahead
-- of the 'mstg.itos' rendering, since 'itos' emits no leading zeros.
emitShowsPad18Help :: M ()
emitShowsPad18Help = do
  let name = "mstg.showsPad18"
      itosSig = TyFun TyPtr [i64, TyPtr] False
      zerosSig = TyFun TyPtr [i64, TyPtr] False
      countSig = TyFun i64 [i64] False
  ((), blocks, _) <- withFuncBody (name ++ ".entry") [] $ do
    let r = ValArg 0
        rest = ValArg 1
    nd <- emitV
      (ICall TailNone CCFast countSig (ValGlobal "mstg.countDigits") [r] [])
    z <- emitV (IBinop BSub [] i64 (intConst i64 18) nd)
    d <- emitV
      (ICall TailNone CCFast itosSig (ValGlobal "mstg.itos") [r, rest] [])
    out <- emitV
      (ICall TailNone CCFast zerosSig (ValGlobal "mstg.zerosFill") [z, d] [])
    _ <- emit (IRet (Just (TyPtr, out)))
    pure ()
  checkBlocks blocks
  addFunc (mkFunc name LInternal CCFast TyPtr [(i64, []), (TyPtr, [])] [] [] blocks)

-- | @mstg.showsGroups(q, ten18, tail) -> ptr@: decimal digits of the
-- nonnegative heap 'Integer' @q@ ahead of @tail@ (see Note [Integer
-- ShowsPrec Worker]). Most-significant group first via the shared
-- truncating 'mstg.integerDivModQR' core; every following group is
-- zero-padded to 18 digits ('mstg.showsPad18'). The quotient only
-- shrinks, so the self-recursion terminates (native stack frames,
-- like 'mstg.append').
emitShowsGroupsHelp :: IntTags -> M ()
emitShowsGroupsHelp tags = do
  let name = "mstg.showsGroups"
      sig = TyFun TyPtr [TyPtr, TyPtr, TyPtr] False
      qrTy = TyStruct False [TyPtr, TyPtr]
      divmodSig = TyFun qrTy [TyPtr, TyPtr, TyInt 1] False
      toIntSig = TyFun i64 [TyPtr] False
      itosSig = TyFun TyPtr [i64, TyPtr] False
      padSig = TyFun TyPtr [i64, TyPtr] False
  ((), blocks, _) <- withFuncBody (name ++ ".entry") [] $ do
    let q = ValArg 0
        ten18 = ValArg 1
        rest = ValArg 2
    both <- emitV
      (ICall TailNone CCFast divmodSig (ValGlobal "mstg.integerDivModQR")
        [q, ten18, ValConst (ConstInt (TyInt 1) 0)] [])
    (qq, _) <- extractComponent both qrTy 0
    (rr, _) <- extractComponent both qrTy 1
    r64 <- emitV
      (ICall TailNone CCFast toIntSig (ValGlobal "mstg.integerToInt") [rr] [])
    (sq, _, _) <- intDecode tags qq
    qZero <- emitV (ICmp ICmpEq i64 sq (intConst i64 0))
    out <- branchVal TyPtr qZero
      (do v <- emitV
            (ICall TailNone CCFast itosSig (ValGlobal "mstg.itos")
              [r64, rest] [])
          pure (v, TyPtr))
      (do p <- emitV
            (ICall TailNone CCFast padSig (ValGlobal "mstg.showsPad18")
              [r64, rest] [])
          v <- emitV
            (ICall TailNone CCFast sig (ValGlobal name) [qq, ten18, p] [])
          pure (v, TyPtr))
    _ <- emit (IRet (Just (TyPtr, out)))
    pure ()
  checkBlocks blocks
  addFunc
    (mkFunc name LInternal CCFast TyPtr
      [(TyPtr, []), (TyPtr, []), (TyPtr, [])] [] [] blocks)

-- | @mstg.showsInteger(prec, int, tail) -> ptr@: exact decimal
-- rendering per the pinned worker rules (see Note [Integer
-- ShowsPrec Worker]): zero renders @0@; single-limb values go
-- through the exact 'mstg.itos' core (including 'minBound');
-- multi-limb magnitudes render via 'mstg.showsGroups'; a negative
-- value gains @-@, parenthesized when the precedence exceeds 6.
emitShowsIntegerHelp :: IntTags -> M ()
emitShowsIntegerHelp tags = do
  let name = "mstg.showsInteger"
      itosSig = TyFun TyPtr [i64, TyPtr] False
      groupsSig = TyFun TyPtr [TyPtr, TyPtr, TyPtr] False
      consSig = TyFun TyPtr [i64, TyPtr] False
      consCh c r =
        emitV
          (ICall TailNone CCFast consSig (ValGlobal "mstg.consChar") [c, r] [])
      one1 = ValConst (ConstInt (TyInt 1) 1)
  ((), blocks, _) <- withFuncBody (name ++ ".entry") [] $ do
    let prec = ValArg 0
        obj = ValArg 1
        rest = ValArg 2
    (s, n, p) <- intDecode tags obj
    sZero <- emitV (ICmp ICmpEq i64 s (intConst i64 0))
    out <- branchVal TyPtr sZero
      (do v <- emitV
            (ICall TailNone CCFast itosSig (ValGlobal "mstg.itos")
              [intConst i64 0, rest] [])
          pure (v, TyPtr))
      (do neg <- emitV (ICmp ICmpSlt i64 s (intConst i64 0))
          hiPrec <- emitV (ICmp ICmpSgt i64 prec (intConst i64 6))
          useParens <- emitV (IBinop BAnd [] (TyInt 1) neg hiPrec)
          closeInner <- branchVal TyPtr useParens
            (do c <- consCh (intConst i64 41) rest
                pure (c, TyPtr))
            (pure (rest, TyPtr))
          single <- emitV (ICmp ICmpEq i64 n (intConst i64 1))
          lo <- limbLoad p (intConst i64 0)
          loNeg <- emitV (ICmp ICmpSlt i64 lo (intConst i64 0))
          notNeg <- emitV (IBinop BXor [] (TyInt 1) neg one1)
          posBig <- emitV (IBinop BAnd [] (TyInt 1) notNeg loNeg)
          notPosBig <- emitV (IBinop BXor [] (TyInt 1) posBig one1)
          useFast <- emitV (IBinop BAnd [] (TyInt 1) single notPosBig)
          digits <- branchVal TyPtr useFast
            (do negLo <- emitV
                  (IBinop BSub [] i64 (intConst i64 0) lo)
                signed <- emitV (ISelect i64 neg negLo lo)
                v <- emitV
                  (ICall TailNone CCFast itosSig (ValGlobal "mstg.itos")
                    [signed, closeInner] [])
                pure (v, TyPtr))
            (do magObj <- intEncode tags (intConst i64 1) n p
                ten18 <- intBoxIS tags (intConst i64 1000000000000000000)
                v <- emitV
                  (ICall TailNone CCFast groupsSig
                    (ValGlobal "mstg.showsGroups")
                    [magObj, ten18, closeInner] [])
                pure (v, TyPtr))
          -- The single-limb fast path renders through 'mstg.itos',
          -- which already emits the minus sign, so only the
          -- multi-limb digits gain one here.
          notFast <- emitV (IBinop BXor [] (TyInt 1) useFast one1)
          needMinus <- emitV (IBinop BAnd [] (TyInt 1) neg notFast)
          negDigits <- branchVal TyPtr needMinus
            (do d <- consCh (intConst i64 45) digits
                pure (d, TyPtr))
            (pure (digits, TyPtr))
          body <- branchVal TyPtr useParens
            (do o <- consCh (intConst i64 40) negDigits
                pure (o, TyPtr))
            (pure (negDigits, TyPtr))
          pure (body, TyPtr))
    _ <- emit (IRet (Just (TyPtr, out)))
    pure ()
  checkBlocks blocks
  addFunc (mkFunc name LInternal CCFast TyPtr [(i64, []), (TyPtr, []), (TyPtr, [])] [] [] blocks)

-- | @mstg.zerosFill(k, rest)@: @k@ @\'0\'@ bytes ahead of @rest@.
emitZerosFillHelp :: M ()
emitZerosFillHelp = do
  let name = "mstg.zerosFill"
      sig = TyFun TyPtr [i64, TyPtr] False
  ((), blocks, _) <- withFuncBody (name ++ ".entry") [] $ do
    let k = ValArg 0
        rest = ValArg 1
        call nk =
          emitV (ICall TailNone CCFast sig (ValGlobal name) [nk, rest] [])
    done <- emitV (ICmp ICmpEq i64 k (intConst i64 0))
    out <- branchVal TyPtr done
      (pure (rest, TyPtr))
      (do k1 <- emitV (IBinop BSub [] i64 k (intConst i64 1))
          r <- call k1
          d <- consCharCell (intConst i64 48) r
          pure (d, TyPtr))
    _ <- emit (IRet (Just (TyPtr, out)))
    pure ()
  checkBlocks blocks
  addFunc (mkFunc name LInternal CCFast TyPtr [(i64, []), (TyPtr, [])] [] [] blocks)

-- | @mstg.showDouble(bits, rest)@: shortest round-trip decimal for the
-- 'Double' with the given bits, formatted exactly per 'formatRealFloat'
-- 'FFGeneric' and appended to @rest@. The digit loop asks libc 'ecvt'
-- for correctly-rounded @p@-digit mantissas (@p@ from 1 up) plus the
-- decimal exponent, keeps the first @p@ whose @"0.digits e exp"@
-- candidate survives an 'strtod' round-trip bit comparison, strips
-- insignificant zeros, then lays out plain (@0.1@ to @9999999.x@) or
-- scientific notation exactly as base does. NaN and infinities render
-- as @\"NaN\"@, @\"Infinity\"@, @\"-Infinity\"@. Failure to find a
-- round-trip (impossible for binary64) traps loudly.
emitShowDoubleHelp :: Ctx -> RtTags -> M ()
emitShowDoubleHelp ctx tags = do
  let name = "mstg.showDouble"
      itosSig = TyFun TyPtr [i64, TyPtr] False
      itos n r =
        emitV (ICall TailNone CCFast itosSig (ValGlobal "mstg.itos") [n, r] [])
      consCharsSig = TyFun TyPtr [TyPtr, i64, i64, TyPtr] False
      consChars d i n r =
        emitV
          (ICall TailNone CCFast consCharsSig (ValGlobal "mstg.consChars")
            [d, i, n, r] [])
      intPartSig = TyFun TyPtr [i64, TyPtr, i64, i64, TyPtr] False
      intPart e d i n r =
        emitV
          (ICall TailNone CCFast intPartSig (ValGlobal "mstg.intPartPad")
            [e, d, i, n, r] [])
      zerosSig = TyFun TyPtr [i64, TyPtr] False
      zeros k r =
        emitV
          (ICall TailNone CCFast zerosSig (ValGlobal "mstg.zerosFill") [k, r]
            [])
      ecvtSig = TyFun TyPtr [TyDouble, i32, TyPtr, TyPtr] False
      strtodSig = TyFun TyDouble [TyPtr, TyPtr] False
      nullPtr = ValConstTy TyPtr ConstNull
      byteAddr base idx =
        emitV (IGetElementPtr True (TyInt 8) base [idx])
      storeByte :: LlvmValue -> LlvmValue -> Integer -> M ()
      storeByte base idx c = do
        addr <- byteAddr base idx
        _ <- emit
          (IStore (ValConst (ConstInt (TyInt 8) c)) addr
            Nothing False)
        pure ()
      chars cs tailPtr = go cs
        where
          go [] = pure tailPtr
          go (c : restCs) = do
            inner <- go restCs
            consCharCell (intConst i64 (fromIntegral c)) inner
  nil <- nilGlobal ctx
  ((), blocks, _) <- withFuncBody (name ++ ".entry") [] $ do
    let bits = ValArg 0
        rest0 = ValArg 1
        -- Copy @n@ bytes from @src[srcOff..]@ to @dst@ at the position
        -- in @posSlot@ (advanced past the copy).
        copyFrom src srcOff n posSlot dst = do
          jSlot <- stackSlot (intConst i64 0, i64)
          lLoop <- fresh "showdbl.cp"
          lBody <- fresh "showdbl.cpb"
          lDone <- fresh "showdbl.cpd"
          _ <- emit (IBr lLoop)
          beginBlock lLoop
          j <- emitV (ILoad i64 jSlot Nothing False)
          jc <- emitV (ICmp ICmpSlt i64 j n)
          _ <- emit (ICondBr jc lBody lDone)
          beginBlock lBody
          ji <- emitV (IBinop BAdd [] i64 j srcOff)
          srcAddr <- byteAddr src ji
          ch <- emitV (ILoad (TyInt 8) srcAddr Nothing False)
          pos <- emitV (ILoad i64 posSlot Nothing False)
          dstAddr <- byteAddr dst pos
          _ <- emit (IStore ch dstAddr Nothing False)
          pos1 <- emitV (IBinop BAdd [] i64 pos (intConst i64 1))
          _ <- emit (IStore pos1 posSlot Nothing False)
          j1 <- emitV (IBinop BAdd [] i64 j (intConst i64 1))
          _ <- emit (IStore j1 jSlot Nothing False)
          _ <- emit (IBr lLoop)
          beginBlock lDone
        -- Copy one heap @[Char]@ spine (nil-terminated) as bytes into
        -- @dst@ at the position in @posSlot@.
        copyChars str posSlot dst = do
          curSlot <- stackSlot (str, TyPtr)
          lLoop <- fresh "showdbl.cc"
          lBody <- fresh "showdbl.ccb"
          lCons <- fresh "showdbl.ccc"
          lDone <- fresh "showdbl.ccd"
          _ <- emit (IBr lLoop)
          beginBlock lLoop
          cur <- emitV (ILoad TyPtr curSlot Nothing False)
          obj <- forceObj cur
          tag <- loadTag obj
          isNil <- emitV (ICmp ICmpEq i64 tag (intConst i64 (rtNil tags)))
          _ <- emit (ICondBr isNil lDone lBody)
          beginBlock lBody
          isCons <- emitV (ICmp ICmpEq i64 tag (intConst i64 (rtCons tags)))
          _ <- emit (ICondBr isCons lCons lDone)
          beginBlock lCons
          headBox <- loadPtr obj 0
          headForced <- forceObj headBox
          headTag <- loadTag headForced
          isChar <- emitV (ICmp ICmpEq i64 headTag (intConst i64 (rtChar tags)))
          tCharBad <- fresh "showdbl.charbad"
          tCharOk <- fresh "showdbl.charok"
          _ <- emit (ICondBr isChar tCharOk tCharBad)
          beginBlock tCharBad
          trapHere
          beginBlock tCharOk
          headW <- loadWord headForced 0
          ch <- emitV (ICast CTrunc headW i32)
          ch8 <- emitV (ICast CTrunc ch (TyInt 8))
          pos <- emitV (ILoad i64 posSlot Nothing False)
          dstAddr <- byteAddr dst pos
          _ <- emit (IStore ch8 dstAddr Nothing False)
          pos1 <- emitV (IBinop BAdd [] i64 pos (intConst i64 1))
          _ <- emit (IStore pos1 posSlot Nothing False)
          tailObj <- loadPtr obj 1
          tailForced <- forceObj tailObj
          _ <- emit (IStore tailForced curSlot Nothing False)
          _ <- emit (IBr lLoop)
          beginBlock lDone
        -- Strip insignificant zeros, normalize @0@, and lay out the
        -- 'FFGeneric' rendering of @(digits[0..nd), e)@ ahead of @rest0@.
        formatDigits dig nd decptSlot sign = do
          ndSlot <- stackSlot (nd, i64)
          lStrip <- fresh "showdbl.st"
          lCheck <- fresh "showdbl.stc"
          lDec <- fresh "showdbl.std"
          lStripDone <- fresh "showdbl.stde"
          _ <- emit (IBr lStrip)
          beginBlock lStrip
          ndCur <- emitV (ILoad i64 ndSlot Nothing False)
          gt1 <- emitV (ICmp ICmpSgt i64 ndCur (intConst i64 1))
          _ <- emit (ICondBr gt1 lCheck lStripDone)
          beginBlock lCheck
          lm1 <- emitV (IBinop BSub [] i64 ndCur (intConst i64 1))
          lastAddr <- byteAddr dig lm1
          lastCh <- emitV (ILoad (TyInt 8) lastAddr Nothing False)
          isZero <-
            emitV
              (ICmp ICmpEq (TyInt 8) lastCh (ValConst (ConstInt (TyInt 8) 48)))
          _ <- emit (ICondBr isZero lDec lStripDone)
          beginBlock lDec
          _ <- emit (IStore lm1 ndSlot Nothing False)
          _ <- emit (IBr lStrip)
          beginBlock lStripDone
          firstAddr <- byteAddr dig (intConst i64 0)
          firstCh <- emitV (ILoad (TyInt 8) firstAddr Nothing False)
          allZero <-
            emitV
              (ICmp ICmpEq (TyInt 8) firstCh (ValConst (ConstInt (TyInt 8) 48)))
          eVal <- branchVal i64 allZero
            (do _ <- emit (IStore (intConst i64 1) ndSlot Nothing False)
                pure (intConst i64 0, i64))
            (do dec <- emitV (ILoad i32 decptSlot Nothing False)
                e64 <- emitV (ICast CSExt dec i64)
                pure (e64, i64))
          ndUse <- emitV (ILoad i64 ndSlot Nothing False)
          expForm1 <- emitV (ICmp ICmpSlt i64 eVal (intConst i64 0))
          expForm2 <- emitV (ICmp ICmpSgt i64 eVal (intConst i64 7))
          expForm <- emitV (IBinop BOr [] (TyInt 1) expForm1 expForm2)
          plain <- branchVal TyPtr expForm
            (do em1 <- emitV (IBinop BSub [] i64 eVal (intConst i64 1))
                eshow <- itos em1 rest0
                eCons <- consCharCell (intConst i64 101) eshow
                single <- emitV (ICmp ICmpEq i64 ndUse (intConst i64 1))
                vSingle <- branchVal TyPtr single
                  (do d0Addr <- byteAddr dig (intConst i64 0)
                      d0 <- emitV (ILoad (TyInt 8) d0Addr Nothing False)
                      d0w <- emitV (ICast CZExt d0 i64)
                      zeroShow <- itos (intConst i64 0) eCons
                      dotZero <- consCharCell (intConst i64 46) zeroShow
                      d <- consCharCell d0w dotZero
                      pure (d, TyPtr))
                  (do d0Addr <- byteAddr dig (intConst i64 0)
                      d0 <- emitV (ILoad (TyInt 8) d0Addr Nothing False)
                      d0w <- emitV (ICast CZExt d0 i64)
                      mantTail <- consChars dig (intConst i64 1) ndUse eCons
                      dotted <- consCharCell (intConst i64 46) mantTail
                      d <- consCharCell d0w dotted
                      pure (d, TyPtr))
                pure (vSingle, TyPtr))
            (do nonpos <- emitV (ICmp ICmpSle i64 eVal (intConst i64 0))
                vNonpos <- branchVal TyPtr nonpos
                  (do neg <- emitV (IBinop BSub [] i64 (intConst i64 0) eVal)
                      frac <- consChars dig (intConst i64 0) ndUse rest0
                      z <- zeros neg frac
                      dotted <- consCharCell (intConst i64 46) z
                      d <- consCharCell (intConst i64 48) dotted
                      pure (d, TyPtr))
                  (do hasFrac <- emitV (ICmp ICmpSlt i64 eVal ndUse)
                      frac <- branchVal TyPtr hasFrac
                        (do c <- consChars dig eVal ndUse rest0
                            pure (c, TyPtr))
                        (do z <- consCharCell (intConst i64 48) rest0
                            pure (z, TyPtr))
                      dotted <- consCharCell (intConst i64 46) frac
                      vInt <- intPart eVal dig (intConst i64 0) ndUse dotted
                      pure (vInt, TyPtr))
                pure (vNonpos, TyPtr))
          branchVal TyPtr sign
            (do d <- consCharCell (intConst i64 45) plain
                pure (d, TyPtr))
            (pure (plain, TyPtr))
    sign <- emitV (ICmp ICmpSlt i64 bits (intConst i64 0))
    expShift <- emitV (IBinop BLShr [] i64 bits (intConst i64 52))
    expb <- emitV (IBinop BAnd [] i64 expShift (intConst i64 0x7FF))
    mant <-
      emitV (IBinop BAnd [] i64 bits (intConst i64 0xFFFFFFFFFFFFF))
    special <- emitV (ICmp ICmpEq i64 expb (intConst i64 0x7FF))
    out <- branchVal TyPtr special
      (do mz <- emitV (ICmp ICmpEq i64 mant (intConst i64 0))
          vMz <- branchVal TyPtr mz
            (do istr <- chars ([73, 110, 102, 105, 110, 105, 116, 121] :: [Integer]) rest0
                vSign <- branchVal TyPtr sign
                  (do d <- consCharCell (intConst i64 45) istr
                      pure (d, TyPtr))
                  (pure (istr, TyPtr))
                pure (vSign, TyPtr))
            (do nstr <- chars ([78, 97, 78] :: [Integer]) rest0
                pure (nstr, TyPtr))
          pure (vMz, TyPtr))
      (do mag <-
            emitV (IBinop BAnd [] i64 bits (intConst i64 0x7FFFFFFFFFFFFFFF))
          magd <- emitV (ICast CBitCast mag TyDouble)
          dig <- emitV (IAlloca (TyInt 8) (intConst i64 32) Nothing)
          cb <- emitV (IAlloca (TyInt 8) (intConst i64 64) Nothing)
          decptSlot <- emitV (IAlloca i32 (intConst i64 1) Nothing)
          signSlot <- emitV (IAlloca i32 (intConst i64 1) Nothing)
          pSlot <- stackSlot (intConst i64 1, i64)
          lRetry <- fresh "showdbl.retry"
          lBody <- fresh "showdbl.body"
          lFound <- fresh "showdbl.found"
          lAbort <- fresh "showdbl.abort"
          lNext <- fresh "showdbl.next"
          lCopy <- fresh "showdbl.copy"
          lCopyBody <- fresh "showdbl.copybody"
          lCopyDone <- fresh "showdbl.copydone"
          lBuild <- fresh "showdbl.build"
          _ <- emit (IBr lRetry)
          -- Shortest-round-trip loop: first @p@ in 1..17 whose
          -- @"0.digits e decpt"@ candidate survives 'strtod'.
          beginBlock lRetry
          p <- emitV (ILoad i64 pSlot Nothing False)
          over <- emitV (ICmp ICmpSgt i64 p (intConst i64 17))
          _ <- emit (ICondBr over lAbort lBody)
          beginBlock lAbort
          trapHere
          beginBlock lBody
          p32 <- emitV (ICast CTrunc p i32)
          dptr <- emitV
            (ICall TailNone CCC ecvtSig (ValGlobal "ecvt")
              [magd, p32, decptSlot, signSlot] [])
          jSlot <- stackSlot (intConst i64 0, i64)
          _ <- emit (IBr lCopy)
          beginBlock lCopy
          j <- emitV (ILoad i64 jSlot Nothing False)
          jc <- emitV (ICmp ICmpSlt i64 j p)
          _ <- emit (ICondBr jc lCopyBody lCopyDone)
          beginBlock lCopyBody
          src <- byteAddr dptr j
          ch <- emitV (ILoad (TyInt 8) src Nothing False)
          dst <- byteAddr dig j
          _ <- emit (IStore ch dst Nothing False)
          j1 <- emitV (IBinop BAdd [] i64 j (intConst i64 1))
          _ <- emit (IStore j1 jSlot Nothing False)
          _ <- emit (IBr lCopy)
          beginBlock lCopyDone
          -- Candidate "@0.<p digits>e<decpt>@".
          _ <- emit (IBr lBuild)
          beginBlock lBuild
          storeByte cb (intConst i64 0) 48
          storeByte cb (intConst i64 1) 46
          posSlot <- stackSlot (intConst i64 2, i64)
          copyFrom dig (intConst i64 0) p posSlot cb
          pos2 <- emitV (ILoad i64 posSlot Nothing False)
          storeByte cb pos2 101
          pos3 <- emitV (IBinop BAdd [] i64 pos2 (intConst i64 1))
          _ <- emit (IStore pos3 posSlot Nothing False)
          decpt32 <- emitV (ILoad i32 decptSlot Nothing False)
          decpt64 <- emitV (ICast CSExt decpt32 i64)
          dstr <- itos decpt64 nil
          copyChars dstr posSlot cb
          pos4 <- emitV (ILoad i64 posSlot Nothing False)
          storeByte cb pos4 0
          s <- emitV
            (ICall TailNone CCC strtodSig (ValGlobal "strtod") [cb, nullPtr]
              [])
          sb <- emitV (ICast CBitCast s i64)
          match <- emitV (ICmp ICmpEq i64 sb mag)
          _ <- emit (ICondBr match lFound lNext)
          beginBlock lNext
          p1 <- emitV (IBinop BAdd [] i64 p (intConst i64 1))
          _ <- emit (IStore p1 pSlot Nothing False)
          _ <- emit (IBr lRetry)
          -- Parse-free formatting from the matched (digits, exponent).
          beginBlock lFound
          formatted <- formatDigits dig p decptSlot sign
          pure (formatted, TyPtr))
    _ <- emit (IRet (Just (TyPtr, out)))
    pure ()
  checkBlocks blocks
  addFunc (mkFunc name LInternal CCFast TyPtr [(i64, []), (TyPtr, [])] [] [] blocks)

-- | Abort: trap the program (partial cases, impossible paths).
mstgAbort :: LlvmFunc
mstgAbort = mkFunc "mstg.abort" LInternal CCFast TyVoid [] [] [ANoreturn] blocks
  where
    blocks =
      [ LlvmBlock "entry"
          [ ICall TailNone CCC (TyFun TyVoid [] False) (ValGlobal "llvm.trap") [] []
          , IUnreachable
          ]
      ]

-- | Bump-pointer nursery inline fast path (@alwaysinline@, @noalias@
-- return): align the request up to 8 bytes with pure @i64@ arithmetic,
-- refuse the @null@ nursery without ever forming a @null@-based GEP,
-- then bump @mstg.hp@ toward @mstg.hp_lim@ with 100% opaque-@ptr@
-- operations (zero @ptrtoint@\/@inttoptr@\/pointer-@bitcast@). The
-- slow path delegates to the @noinline@ cold refiller
-- '@mstg.allocSlow@, which LLVM's inliner + @SROA@ + @GVN@ + @LICM@
-- inline directly into recursive and loop bodies.
-- The only call sites carrying @noalias@ in generated code are this
-- fast path's return and the slow path's return (fresh objects).
--
-- The bump itself is an atomic compare-exchange loop (see Note
-- [Threads and Blocking MVars]): every thread shares one nursery,
-- so the winning compare-exchange owns its slice and losers retry
-- from a fresh load. The bounds check stays ahead of the
-- compare-exchange; a thread that no longer fits delegates to the
-- locked slow path. Ordering is sequentially consistent on both
-- the success and failure edges with system scope, so the
-- allocated slice is fully fenced for the owning thread on every
-- target.
mstgAlloc :: LlvmFunc
mstgAlloc =
  mkFunc "mstg.alloc" LInternal CCFast TyPtr [(i64, [])] [ANoAlias]
    [AAlwaysInline] blocks
  where
    nullPtr = ValConstTy TyPtr ConstNull
    slowTy = TyFun TyPtr [i64] False
    blocks =
      [ LlvmBlock "entry"
          [ IBinop BAdd [] i64 (ValArg 0) (intConst i64 7)
          , IBinop BAnd [] i64 (ValTmp 0) (intConst i64 (-8))
          , ILoad TyPtr (ValGlobal "mstg.hp") (Just 8) False
          , ILoad TyPtr (ValGlobal "mstg.hp_lim") (Just 8) False
          , ICmp ICmpEq TyPtr (ValTmp 2) nullPtr
          , ICondBr (ValTmp 4) "slow" "notnull"
          ]
      , LlvmBlock "notnull"
          [ -- Non-inbounds GEP: %next = %hp + %aligned is formed before the
            -- %next >u %hp_lim bounds check; when a bump overflows the 8 MiB
            -- slab, stepping past one-past-the-end with @inbounds@ would yield
            -- LLVM @poison@ in @icmp ugt@.
            IGetElementPtr False (TyInt 8) (ValTmp 2)
              [ValTmp 1]
          , ICmp ICmpUgt TyPtr (ValTmp 5) (ValTmp 3)
          , ICondBr (ValTmp 6) "slow" "try"
          ]
      , LlvmBlock "try"
          [ ILoad TyPtr (ValGlobal "mstg.hp") (Just 8) False
          , IGetElementPtr False (TyInt 8) (ValTmp 7)
              [ValTmp 1]
          , ILoad TyPtr (ValGlobal "mstg.hp_lim") (Just 8) False
          , ICmp ICmpUgt TyPtr (ValTmp 8) (ValTmp 9)
          , ICondBr (ValTmp 10) "slow" "attempt"
          ]
      , LlvmBlock "attempt"
          [ ICmpXchg False (ValGlobal "mstg.hp") (ValTmp 7) (ValTmp 8)
              AOSeqCst AOSeqCst SyncSystem (Just 8)
          , IExtractValue (ValTmp 11) [1]
          , ICondBr (ValTmp 12) "fast" "try"
          ]
      , LlvmBlock "fast"
          [ IRet (Just (TyPtr, ValTmp 7))
          ]
      , LlvmBlock "slow"
          [ ICall TailNone CCFast slowTy (ValGlobal "mstg.allocSlow")
              [ValTmp 1] []
          , IRet (Just (TyPtr, ValTmp 13))
          ]
      ]

-- | Nursery slab size (8 MiB, zeroed via @calloc@) and large-object
-- cutoff (1 MiB, allocated directly without disturbing the slab).
nurserySlabBytes, nurseryLargeCutoff :: Integer
nurserySlabBytes = 8388608
nurseryLargeCutoff = 1048576

-- | Module-internal bump-nursery cursor and limit (@dso_local global
-- ptr null, align 8@). Mutable globals holding opaque pointers with
-- @null@ initializers: zero casts, zero prefix data.
nurseryHp, nurseryHpLim :: LlvmGlobal
nurseryHp = LlvmGlobal
  { globName = "mstg.hp"
  , globLinkage = LInternal
  , globVisibility = VDefault
  , globIsConst = False
  , globType = TyPtr
  , globInit = Just ConstNull
  , globSection = Nothing
  , globAlign = Just 8
  , globUnnamedAddr = UANone
  , globAttrs = []
  }
nurseryHpLim = LlvmGlobal
  { globName = "mstg.hp_lim"
  , globLinkage = LInternal
  , globVisibility = VDefault
  , globIsConst = False
  , globType = TyPtr
  , globInit = Just ConstNull
  , globSection = Nothing
  , globAlign = Just 8
  , globUnnamedAddr = UANone
  , globAttrs = []
  }

-- | Slow-path refill lock (see Note [Threads and Blocking MVars]):
-- @0@ free, @1@ held. Only the cold '@mstg.allocSlow@' refill path
-- touches it, so uncontended programs never pay for it. Zero
-- initializer, plain @i64@ loads/stores and compare-exchange only.
slowLockGlobal :: LlvmGlobal
slowLockGlobal = LlvmGlobal
  { globName = "mstg.slowLock"
  , globLinkage = LInternal
  , globVisibility = VDefault
  , globIsConst = False
  , globType = i64
  , globInit = Just (ConstInt i64 0)
  , globSection = Nothing
  , globAlign = Just 8
  , globUnnamedAddr = UANone
  , globAttrs = []
  }

-- | The root capability object (@Capability { directDepth :: i64 }@)
-- and the explicit Fiber root-spill slot, shared by every function
-- in the link unit (ADR 0033 mitigations 1 and 3).
capGlobal, fiberRootGlobal :: LlvmGlobal
capGlobal = LlvmGlobal
  { globName = capGlobalName
  , globLinkage = LInternal
  , globVisibility = VDefault
  , globIsConst = False
  , globType = TyStruct False [i64]
  , globInit = Just (ConstStruct [ConstInt i64 capDirectDepthInit])
  , globSection = Nothing
  , globAlign = Just 8
  , globUnnamedAddr = UANone
  , globAttrs = []
  }
fiberRootGlobal = LlvmGlobal
  { globName = fiberRootName
  , globLinkage = LInternal
  , globVisibility = VDefault
  , globIsConst = False
  , globType = TyPtr
  , globInit = Just ConstNull
  , globSection = Nothing
  , globAlign = Just 8
  , globUnnamedAddr = UANone
  , globAttrs = []
  }

-- | The explicit stack bound words (See Note [W280 Explicit
-- Safe-Point Stack Bounds] in 'MstgToLlvm'): the depth counter
-- starts at zero and the limit is pinned to 'defaultStackLimit';
-- 'auditStackBounds' refuses any other initializer.
stackDepthGlobal, stackLimitGlobal :: LlvmGlobal
stackDepthGlobal = LlvmGlobal
  { globName = stackDepthGlobalName
  , globLinkage = LInternal
  , globVisibility = VDefault
  , globIsConst = False
  , globType = i64
  , globInit = Just (ConstInt i64 0)
  , globSection = Nothing
  , globAlign = Just 8
  , globUnnamedAddr = UANone
  , globAttrs = []
  }
stackLimitGlobal = LlvmGlobal
  { globName = stackLimitGlobalName
  , globLinkage = LInternal
  , globVisibility = VDefault
  , globIsConst = False
  , globType = i64
  , globInit = Just (ConstInt i64 defaultStackLimit)
  , globSection = Nothing
  , globAlign = Just 8
  , globUnnamedAddr = UANone
  , globAttrs = []
  }

-- | In-flight exception payload slot and enclosing-handler depth
-- counter (See Note [Status-Return Exception Lowering]): plain
-- mutable globals, null\/zero initialized, zero casts.
exceptionGlobal, exceptionDepthGlobal, exceptionFrameHeadGlobal :: LlvmGlobal
exceptionGlobal = LlvmGlobal
  { globName = exceptionGlobalName
  , globLinkage = LInternal
  , globVisibility = VDefault
  , globIsConst = False
  , globType = TyPtr
  , globInit = Just ConstNull
  , globSection = Nothing
  , globAlign = Just 8
  , globUnnamedAddr = UANone
  , globAttrs = []
  }
exceptionDepthGlobal = LlvmGlobal
  { globName = exceptionDepthName
  , globLinkage = LInternal
  , globVisibility = VDefault
  , globIsConst = False
  , globType = i64
  , globInit = Just (ConstInt i64 0)
  , globSection = Nothing
  , globAlign = Just 8
  , globUnnamedAddr = UANone
  , globAttrs = []
  }

-- | Head of the explicit handler-frame linked list (See Note
-- [Explicit Handler Frames]): 'null' when no @catch#@ frame is
-- live.
exceptionFrameHeadGlobal = LlvmGlobal
  { globName = exceptionFrameHeadName
  , globLinkage = LInternal
  , globVisibility = VDefault
  , globIsConst = False
  , globType = TyPtr
  , globInit = Just ConstNull
  , globSection = Nothing
  , globAlign = Just 8
  , globUnnamedAddr = UANone
  , globAttrs = []
  }

-- | Program argument vector stashed by the @C@ entry point (see Note
-- [Program Arguments]): @mstg.argc@ holds the argument count,
-- @mstg.argv@ the @char **@ vector. Both are plain mutable globals;
-- the 'getArgs' builtin reads them to materialize the @[String]@
-- spine. Non-IO entries never take arguments, so a program that
-- reaches 'getArgs' always passed through an argument-taking entry.
argvCountGlobal, argvVecGlobal :: LlvmGlobal
argvCountGlobal = LlvmGlobal
  { globName = "mstg.argc"
  , globLinkage = LInternal
  , globVisibility = VDefault
  , globIsConst = False
  , globType = i64
  , globInit = Just (ConstInt i64 0)
  , globSection = Nothing
  , globAlign = Just 8
  , globUnnamedAddr = UANone
  , globAttrs = []
  }
argvVecGlobal = LlvmGlobal
  { globName = "mstg.argv"
  , globLinkage = LInternal
  , globVisibility = VDefault
  , globIsConst = False
  , globType = TyPtr
  , globInit = Just ConstNull
  , globSection = Nothing
  , globAlign = Just 8
  , globUnnamedAddr = UANone
  , globAttrs = []
  }

-- | Declaration for one used @llvm.bswap.iN@ intrinsic (ADR 0033
-- big-endian audit: explicit-endian byte swaps, never byte-lane
-- assumptions).
bswapDecl :: Int -> LlvmFunc
bswapDecl w =
  mkDecl ("llvm.bswap.i" ++ show w) LExternal CCC (TyInt w)
    [(TyInt w, [])] [] []

-- | Declaration for one used bit-manipulation intrinsic (see Note
-- [Canonical Bit-Manipulation Lowering]). The name determines the
-- prototype: @llvm.ctpop.iN@ takes one @iN@; @llvm.bitreverse.iN@
-- takes one @iN@; @llvm.ctlz.iN@ and
-- @llvm.cttz.iN@ take @iN@ plus the @i1 is_zero_undef@ flag (always
-- @false@ at use sites, matching GHC's defined zero behavior);
-- @llvm.[us][usub/add].with.overflow.iN@ take two @iN@ and return
-- the @(result, overflow)@ pair; the float transcendental family
-- (@llvm.sqrt\/sin\/cos\/exp\/log\/fabs.f64\/f32@ take one float,
-- @llvm.pow.f64\/f32@ takes two, @llvm.fma.f64\/f32@ takes three)
-- matches the exact libm prototype, as does @llvm.ldexp.f64\/f32@
-- (float, @i32@ exponent; see Note [IEEE Encode Lowering]).
-- Anything else is a loud internal error, never a guessed prototype.
bitIntrinDecl :: String -> LlvmFunc
bitIntrinDecl name = case splitDots name of
  ["llvm", "ctpop", 'i' : w] | [(n, "")] <- reads w ->
    mkDecl name LExternal CCC (TyInt n) [(TyInt n, [])] [] []
  ["llvm", "ctlz", 'i' : w] | [(n, "")] <- reads w ->
    mkDecl name LExternal CCC (TyInt n) [(TyInt n, []), (i1, [])] [] []
  ["llvm", "cttz", 'i' : w] | [(n, "")] <- reads w ->
    mkDecl name LExternal CCC (TyInt n) [(TyInt n, []), (i1, [])] [] []
  ["llvm", "bitreverse", 'i' : w] | [(n, "")] <- reads w ->
    mkDecl name LExternal CCC (TyInt n) [(TyInt n, [])] [] []
  ["llvm", op, "with", "overflow", 'i' : w]
    | op `elem` ["uadd", "usub", "sadd", "ssub"]
    , [(n, "")] <- reads w ->
      mkDecl name LExternal CCC (TyStruct False [TyInt n, TyInt 1])
        [(TyInt n, []), (TyInt n, [])] [] []
  ["llvm", "rint", 'f' : w]
    | [(n, "")] <- reads w
    , n == (32 :: Int) || n == 64 ->
      let t = if n == 64 then TyDouble else TyFloat
       in mkDecl name LExternal CCC t [(t, [])] [] []
  ["llvm", op, 'f' : w]
    | [(n, "")] <- reads w
    , n == (32 :: Int) || n == 64
    , op `elem` ["sqrt", "sin", "cos", "exp", "log", "fabs"] ->
      let t = if n == 64 then TyDouble else TyFloat
       in mkDecl name LExternal CCC t [(t, [])] [] []
  ["llvm", "pow", 'f' : w]
    | [(n, "")] <- reads w
    , n == (32 :: Int) || n == 64 ->
      let t = if n == 64 then TyDouble else TyFloat
       in mkDecl name LExternal CCC t [(t, []), (t, [])] [] []
  ["llvm", "fma", 'f' : w]
    | [(n, "")] <- reads w
    , n == (32 :: Int) || n == 64 ->
      let t = if n == 64 then TyDouble else TyFloat
       in mkDecl name LExternal CCC t [(t, []), (t, []), (t, [])] [] []
  ["llvm", "ldexp", 'f' : w]
    | [(n, "")] <- reads w
    , n == (32 :: Int) || n == 64 ->
      let t = if n == 64 then TyDouble else TyFloat
       in mkDecl name LExternal CCC t [(t, []), (i32, [])] [] []
  _ -> error ("MstgToLlvmBitcode: unknown bit intrinsic: " ++ name)
  where
    splitDots s = case break (== '.') s of
      (h, '.' : t) -> h : splitDots t
      (h, _) -> [h]

-- | Declaration for one used boxed-dictionary count intrinsic
-- ('bitsWord64Builtin', pinned GHC 9.14 'Bits Word64' methods): the
-- count intrinsics are width-exact @i64@ with the
-- @is_zero_undef=false@ lane pinned at the call site. 'IBswap' shares
-- 'bswapDecl' but is never recorded (see the emission site), so that
-- branch only documents the constructor's canonical spelling.
intrinsicDecl :: UsedIntrinsic -> LlvmFunc
intrinsicDecl intr = case intr of
  IBswap w -> bswapDecl w
  ICtpop ->
    mkDecl "llvm.ctpop.i64" LExternal CCC i64 [(i64, [])] [] []
  ICtlz ->
    mkDecl "llvm.ctlz.i64" LExternal CCC i64
      [(i64, []), (TyInt 1, [])] [] []
  ICttz ->
    mkDecl "llvm.cttz.i64" LExternal CCC i64
      [(i64, []), (TyInt 1, [])] [] []

-- | Heap-check coalescing (ADR 0033 mitigation 2, basic-block tier).
-- Within one basic block, maximal runs of adjacent @call
-- @mstg.alloc@ slab requests separated only by slab-initializing
-- instructions ('IGetElementPtr', 'IStore', 'ICast') merge into a
-- single slab allocation: the first call grows to the summed size
-- and every later call in the run becomes an @i8@ 'getelementptr'
-- rebase off the merged base at its accumulated byte offset, in the
-- same result slot (no SSA renumbering, no instruction motion).
-- Runs stop at any load, non-alloc call, or other effect (a use
-- could observe the heap state), so allocation order is preserved
-- and every initialization store lands at the same address it would
-- have without merging.
coalesceAllocSlabsFunc :: LlvmFunc -> LlvmFunc
coalesceAllocSlabsFunc func = case funBody func of
  Nothing -> func
  Just blocks -> func { funBody = Just (go 0 blocks) }
  where
    -- 'ValTmp' indices count producing instructions function-wide
    -- (see 'emit'), so the running index threads across blocks in
    -- emission order (which is list order: 'withFuncBody' appends the
    -- current block last, and no later pass reorders blocks).
    go _ [] = []
    go k (blk : rest) =
      let insts = blockInsts blk
          blk' = blk { blockInsts = merge (numbered k insts) }
          k' = k + length (filter produces insts)
       in blk' : go k' rest
    numbered _ [] = []
    numbered k (inst : rest)
      | produces inst = (Just k, inst) : numbered (k + 1) rest
      | otherwise = (Nothing, inst) : numbered k rest
    merge [] = []
    merge ((midx, inst) : rest) = case (midx, matchAlloc inst) of
      (Just baseIdx, Just n) ->
        let (sizes, gaps, trailing, after) = collect (n :) id rest
        in if length sizes == 1
          then inst : merge rest
          else
            let total = sum sizes
                offs = drop 1 (scanl (+) 0 sizes)
                rebase off =
                  IGetElementPtr True (TyInt 8) (ValTmp baseIdx)
                    [intConst i64 off]
                spliced =
                  concat
                    (zipWith (\gap off -> gap ++ [rebase off]) gaps offs)
            in grow inst total : spliced ++ trailing ++ merge after
      _ -> inst : merge rest
    grow (ICall tk cc ft callee _ attrs) total =
      ICall tk cc ft callee [intConst i64 total] attrs
    grow inst _ = inst
    matchAlloc (ICall _ _ _ (ValGlobal "mstg.alloc") [size] _) =
      constInt size
    matchAlloc _ = Nothing
    constInt (ValConst (ConstInt _ n)) = Just n
    constInt _ = Nothing
    isInitOnly (_, IGetElementPtr {}) = True
    isInitOnly (_, IStore {}) = True
    isInitOnly (_, ICast {}) = True
    isInitOnly _ = False
    -- Difference-list runs (see Note [B3 LLVM Emit Perf]): each
    -- step composes O(1) instead of copying the accumulated runs,
    -- and the lists materialize once at the end.
    collect sizesD gapsD insts =
      let (inits, rest') = span isInitOnly insts
          here = map snd inits
      in case rest' of
        ((_, next) : rest'')
          | Just m <- matchAlloc next ->
              collect (sizesD . (m :)) (gapsD . (here :)) rest''
        _ -> (sizesD [], gapsD [], here, rest')

-- | Cold block refiller (@noinline@, @noalias@ return): large objects
-- (> 1 MiB) allocate directly via @calloc@ without disturbing the
-- current slab; otherwise a fresh zeroed 8 MiB slab is installed as
-- the new nursery and its base returned. Every pointer stays opaque
-- (@getelementptr i8@ + @load@\/@store ptr@ only); exhaustion traps
-- via '@mstg.abort@. Zeroed slabs preserve the module's existing
-- zero-init invariant (uninitialized memory is never observable).
-- | Cold refiller for '@mstg.alloc@' (see Note [Threads and
-- Blocking MVars]): large requests bypass the nursery with a direct
-- zeroed allocation (no shared state, thread-safe as written), while
-- slab refills serialize on '@mstg.slowLock@'. The lock holder
-- rechecks the nursery first -- a sibling may have refilled while
-- this thread waited -- and otherwise installs a fresh zeroed slab
-- before releasing. Locking uses sequentially-consistent
-- compare-exchange with system scope; unlocking is a plain 8-byte
-- aligned store (the holder is exclusive, and the next holder's
-- compare-exchange fences acquisition). A thread that loses the
-- lock yields its timeslice ('sched_yield') instead of spinning hot.
-- Allocation failure aborts loudly (large path directly, refill path
-- after releasing the lock), never a null object.
mstgAllocSlow :: LlvmFunc
mstgAllocSlow =
  mkFunc "mstg.allocSlow" LInternal CCFast TyPtr [(i64, [])] [ANoAlias]
    [ANoInline] blocks
  where
    nullPtr = ValConstTy TyPtr ConstNull
    callocTy = TyFun TyPtr [i64, i64] False
    abortTy = TyFun TyVoid [] False
    yieldTy = TyFun i32 [] False
    blocks =
      [ LlvmBlock "entry"
          [ ICmp ICmpUgt i64 (ValArg 0) (intConst i64 nurseryLargeCutoff)
          , ICondBr (ValTmp 0) "large" "refill.lock"
          ]
      , LlvmBlock "large"
          [ ICall TailNone CCC callocTy (ValGlobal "calloc")
              [intConst i64 1, ValArg 0] []
          , ICmp ICmpEq TyPtr (ValTmp 1) nullPtr
          , ICondBr (ValTmp 2) "large.abort" "large.ok"
          ]
      , LlvmBlock "large.ok"
          [ IRet (Just (TyPtr, ValTmp 1)) ]
      , LlvmBlock "refill.lock"
          [ ICmpXchg False (ValGlobal "mstg.slowLock")
              (intConst i64 0) (intConst i64 1)
              AOSeqCst AOSeqCst SyncSystem (Just 8)
          , IExtractValue (ValTmp 3) [1]
          , ICondBr (ValTmp 4) "refill.check" "refill.spin"
          ]
      , LlvmBlock "refill.spin"
          [ ICall TailNone CCC yieldTy (ValGlobal "sched_yield") [] []
          , IBr "refill.lock"
          ]
      , LlvmBlock "refill.check"
          [ ILoad TyPtr (ValGlobal "mstg.hp") (Just 8) False
          , IGetElementPtr False (TyInt 8) (ValTmp 6)
              [ValArg 0]
          , ILoad TyPtr (ValGlobal "mstg.hp_lim") (Just 8) False
          , ICmp ICmpUgt TyPtr (ValTmp 7) (ValTmp 8)
          , ICondBr (ValTmp 9) "refill.alloc" "refill.fit"
          ]
      , LlvmBlock "refill.fit"
          [ IStore (ValTmp 7) (ValGlobal "mstg.hp") (Just 8) False
          , IStore (intConst i64 0) (ValGlobal "mstg.slowLock") (Just 8) False
          , IRet (Just (TyPtr, ValTmp 6))
          ]
      , LlvmBlock "refill.alloc"
          [ ICall TailNone CCC callocTy (ValGlobal "calloc")
              [intConst i64 1, intConst i64 nurserySlabBytes] []
          , ICmp ICmpEq TyPtr (ValTmp 10) nullPtr
          , ICondBr (ValTmp 11) "refill.abort" "refill.ok"
          ]
      , LlvmBlock "refill.ok"
          [ IGetElementPtr True (TyInt 8) (ValTmp 10) [ValArg 0]
          , IGetElementPtr True (TyInt 8) (ValTmp 10)
              [intConst i64 nurserySlabBytes]
          , IStore (ValTmp 12) (ValGlobal "mstg.hp") (Just 8) False
          , IStore (ValTmp 13) (ValGlobal "mstg.hp_lim") (Just 8) False
          , IStore (intConst i64 0) (ValGlobal "mstg.slowLock") (Just 8) False
          , IRet (Just (TyPtr, ValTmp 10))
          ]
      , LlvmBlock "large.abort"
          [ ICall TailNone CCFast abortTy (ValGlobal "mstg.abort") [] []
          , IUnreachable
          ]
      , LlvmBlock "refill.abort"
          [ IStore (intConst i64 0) (ValGlobal "mstg.slowLock") (Just 8) False
          , ICall TailNone CCFast abortTy (ValGlobal "mstg.abort") [] []
          , IUnreachable
          ]
      ]

-- Note [Thunk Blackholing and Update Frames]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The reference evaluator ('MstgEval.forceAddr', the MSTG 3.0
-- semantics) blackholes every thunk before evaluating it
-- (@Unevaluated -> Evaluating@), updates it on completion
-- (@Evaluating -> Evaluated@), and fails a re-entrant force closed
-- with @"blackhole: infinite loop in thunk"@. 'mstgForce' implements
-- exactly that protocol with the object header: entering a thunk
-- stores the black-hole tag ('bhTag', @-4@) before calling its code,
-- completing it overwrites the header with the indirection tag and
-- the result lanes (the update frame), and forcing a blackholed
-- object aborts the program (the backend's '@<<loop>>@', matching
-- the 'raise#' convention). A self-referential thunk (@let x = x in
-- x@) therefore fails closed and fast instead of overflowing the
-- native stack. The tag is disjoint from every produced tag, and
-- single-threaded evaluation re-enters an under-evaluation thunk
-- only through genuine loops, so the abort is faithful, never a
-- false positive.
-- See Note [Thunk Blackholing and Update Frames] at 'bhTag' and
-- 'mstgForce'.
--
-- | Single-threaded memoizing thunk forcing with update-on-first-force
-- and blackholing (See Note [Thunk Blackholing and Update Frames]).
-- The argument and result are opaque 'TyPtr', and the result is
-- always the object holding the value: a thunk is blackholed, then
-- entered, updated to indirection, and its result object returned; a
-- black hole aborts; an indirection is chased to its result object;
-- anything else is already a value.
-- Thunk code returns WHNF ('thunkResult') and updates always store
-- WHNF results, so chasing a single indirection edge always lands on
-- a value (scalar results have a null link and stay in the updated
-- object itself). Re-forcing a memoized object re-chases to the same
-- result, so sharing is observationally single evaluation. The header
-- is touched through the fixed @objType 1@ prefix view (tag plus the
-- first lane pair): every heap object with a payload shares that
-- prefix layout, and nullary objects only ever read field 0, so the
-- view is always sound. Plain typed loads only; no
-- @invariant.load@ metadata anywhere.
--
-- 'ValTmp' numbers below are function-wide positional ids (see
-- 'LlvmBitcodeWriter.buildFuncEnv'): inserting an instruction shifts
-- every later id, so the sequence is threaded by hand.
mstgForce :: LlvmFunc
mstgForce = mkFunc "mstg.forceThunk" LInternal CCFast TyPtr [(TyPtr, []), (TyPtr, [ANoAlias, ANonNull])] [] [] blocks
  where
    view = objType 1
    nullLink = ValConstTy TyPtr ConstNull
    abortTy = TyFun TyVoid [] False
    tagAddr obj = IGetElementPtr True view obj [intConst i64 0, intConst i32 0]
    wordLaneAddr obj = IGetElementPtr True view obj [intConst i64 0, intConst i32 1]
    linkAddr obj = IGetElementPtr True view obj [intConst i64 0, intConst i32 2]
    blocks =
      [ LlvmBlock "entry"
          [ tagAddr (ValArg 0)
          , ILoad i64 (ValTmp 0) Nothing False
          , ICmp ICmpEq i64 (ValTmp 1) (intConst i64 thunkTag)
          , ICondBr (ValTmp 2) "thunk" "check"
          ]
      , LlvmBlock "check"
          [ ICmp ICmpEq i64 (ValTmp 1) (intConst i64 indTag)
          , ICondBr (ValTmp 3) "ind" "checkbh"
          ]
      , LlvmBlock "checkbh"
          [ ICmp ICmpEq i64 (ValTmp 1) (intConst i64 bhTag)
          , ICondBr (ValTmp 4) "abortbh" "done"
          ]
      , LlvmBlock "abortbh"
          [ ICall TailNone CCFast abortTy (ValGlobal "mstg.abort") [] []
          , IUnreachable
          ]
      , LlvmBlock "thunk"
          [ tagAddr (ValArg 0)
          , IStore (intConst i64 bhTag) (ValTmp 5) Nothing False
          , linkAddr (ValArg 0)
          , ILoad TyPtr (ValTmp 6) Nothing False
          , ICall TailNone CCFast thunkCodeTy (ValTmp 7) [ValArg 0, ValArg 1] []
          , IExtractValue (ValTmp 8) [0]
          , IExtractValue (ValTmp 8) [1]
          , tagAddr (ValArg 0)
          , IStore (intConst i64 indTag) (ValTmp 11) Nothing False
          , wordLaneAddr (ValArg 0)
          , IStore (ValTmp 9) (ValTmp 12) Nothing False
          , linkAddr (ValArg 0)
          , IStore (ValTmp 10) (ValTmp 13) Nothing False
          , IBr "ind"
          ]
      , LlvmBlock "ind"
          -- The updated object is an indirection by construction, and
          -- so is any revisited memoized object: chase its link to
          -- the result, which is WHNF by the update invariant. A null
          -- link is a scalar result held by this object itself.
          [ linkAddr (ValArg 0)
          , ILoad TyPtr (ValTmp 14) Nothing False
          , ICmp ICmpEq TyPtr (ValTmp 15) nullLink
          , ICondBr (ValTmp 16) "done" "retLink"
          ]
      , LlvmBlock "retLink"
          [ IRet (Just (TyPtr, ValTmp 15)) ]
      , LlvmBlock "done"
          [ IRet (Just (TyPtr, ValArg 0)) ]
      ]

-- | Print an unsigned 64-bit integer digit by digit (recursive).
printU64 :: LlvmFunc
printU64 = mkFunc "mstg.printU64" LInternal CCFast TyVoid [(i64, [])] [] [] blocks
  where
    putcharTy = TyFun i32 [i32] False
    printTy = TyFun TyVoid [i64] False
    blocks =
      [ LlvmBlock "entry"
          [ ICmp ICmpUge i64 (ValArg 0) (intConst i64 10)
          , ICondBr (ValTmp 0) "rec" "digit"
          ]
      , LlvmBlock "rec"
          [ IBinop BUDiv [] i64 (ValArg 0) (intConst i64 10)
          , ICall TailNone CCFast printTy (ValGlobal "mstg.printU64") [ValTmp 1] []
          , IBr "digit"
          ]
      , LlvmBlock "digit"
          [ IBinop BURem [] i64 (ValArg 0) (intConst i64 10)
          , IBinop BAdd [] i64 (ValTmp 2) (intConst i64 48)
          , ICast CTrunc (ValTmp 3) i32
          , ICall TailNone CCC putcharTy (ValGlobal "putchar") [ValTmp 4] []
          , IRet Nothing
          ]
      ]

-- | Print a signed 64-bit integer followed by a newline.
printI64 :: LlvmFunc
printI64 = mkFunc "mstg.printI64" LInternal CCFast TyVoid [(i64, [])] [] [] blocks
  where
    putcharTy = TyFun i32 [i32] False
    printTy = TyFun TyVoid [i64] False
    blocks =
      [ LlvmBlock "entry"
          [ ICmp ICmpSlt i64 (ValArg 0) (intConst i64 0)
          , ICondBr (ValTmp 0) "neg" "pos"
          ]
      , LlvmBlock "neg"
          [ ICall TailNone CCC putcharTy (ValGlobal "putchar") [intConst i32 45] []
          , IBinop BSub [] i64 (intConst i64 0) (ValArg 0)
          , ICall TailNone CCFast printTy (ValGlobal "mstg.printU64") [ValTmp 2] []
          , IBr "nl"
          ]
      , LlvmBlock "pos"
          [ ICall TailNone CCFast printTy (ValGlobal "mstg.printU64") [ValArg 0] []
          , IBr "nl"
          ]
      , LlvmBlock "nl"
          [ ICall TailNone CCC putcharTy (ValGlobal "putchar") [intConst i32 10] []
          , IRet Nothing
          ]
      ]

-- | The @C@ entry point calling a zero-argument @main@ binding
-- (void formals receive 'voidDummy';
-- See Note [C Entry Overflow Actuals]). An integer result is printed
-- and becomes the truncated exit code; anything else just exits
-- zero.
mkMain :: String -> Sig -> [LlvmValue] -> LlvmFunc
mkMain funName sig actuals = mkFunc "main" LExternal CCC i32 [] [] [] blocks
  where
    callTy = TyFun (sigRet sig) (sigParams sig) False
    printTy = TyFun TyVoid [i64] False
    blocks
      | sigRet sig == i64 =
          [ LlvmBlock "entry"
              [ ICall TailNone CCFast callTy (ValGlobal funName) actuals []
              , ICall TailNone CCFast printTy (ValGlobal "mstg.printI64") [ValTmp 0] []
              , ICast CTrunc (ValTmp 0) i32
              , IRet (Just (i32, ValTmp 1))
              ]
          ]
      | otherwise =
          [ LlvmBlock "entry"
              [ ICall TailNone CCFast callTy (ValGlobal funName) actuals []
              , IRet (Just (i32, intConst i32 0))
              ]
          ]

-- | The @C@ entry point forcing a zero-argument @main@ thunk: prints
-- the integer result (payload-0 word lane of the forced object) and
-- exits with its truncated code.
mkMainThunk :: String -> LlvmFunc
mkMainThunk objName = mkFunc "main" LExternal CCC i32 [] [] [] blocks
  where
    printTy = TyFun TyVoid [i64] False
    forceTy = TyFun TyPtr [TyPtr, TyPtr] False
    view = objType 1
    blocks =
      [ LlvmBlock "entry"
          [ ICall TailNone CCFast forceTy (ValGlobal "mstg.forceThunk") [ValGlobal objName, ValGlobal capGlobalName] []
          , IGetElementPtr True view (ValTmp 0) [intConst i64 0, intConst i32 1]
          , ILoad i64 (ValTmp 1) Nothing False
          , ICall TailNone CCFast printTy (ValGlobal "mstg.printI64") [ValTmp 2] []
          , ICast CTrunc (ValTmp 2) i32
          , IRet (Just (i32, ValTmp 3))
          ]
      ]

-- ---------------------------------------------------------------------------
-- * Assembly
-- ---------------------------------------------------------------------------

-- | Accept the current frontend's @2.3-draft@ documents under the
-- Revision-4 V-opt rule. The 2.3 delta is stamp-only plus the
-- advisory @binds[]@ fact keys (@tag_sig@, @cpr@, @one_shot@,
-- @strictness@; see @Note [OptFacts WHNF soundness]@ in the
-- frontend), which this lowering does not consume, so exactly those
-- keys are dropped and the stamp is rewritten to the @2.2-draft@
-- contract 'Jstg.Ast.readAstDoc' enforces. @2.2-draft@ passes through
-- unchanged. Any other version, a missing version, or a non-object
-- document is refused; every other unknown key still fails loudly
-- inside 'readAstDoc'.
normalizeDocVersion :: JVal -> Either String JVal
normalizeDocVersion (JObj fields) =
  case (lookup "format" fields, lookup "version" fields) of
    (Just (JStr "jstg"), Just (JStr "2.2-draft")) -> Right (JObj fields)
    (Just (JStr "jstg"), Just (JStr "2.3-draft")) ->
      Right (JObj (map rewriteTop fields))
    (Just (JStr "jstg"), Just (JStr other)) ->
      Left ("MstgToLlvmBitcode: unsupported JSTG version: " ++ other)
    _ -> Left "MstgToLlvmBitcode: document needs string 'format' and 'version'"
  where
    -- | The four flat advisory fact keys the 2.3 frontend adds to
    -- @binds[]@ entries (top-level and let-nested alike).
    factKeys :: [String]
    factKeys = ["tag_sig", "cpr", "one_shot", "strictness"]
    rewriteTop ("version", _) = ("version", JStr "2.2-draft")
    rewriteTop (key, value) = (key, stripFacts value)
    stripFacts (JObj pairs) =
      JObj [(key, stripFacts value) | (key, value) <- pairs, key `notElem` factKeys]
    stripFacts (JArr values) = JArr (map stripFacts values)
    stripFacts value = value
normalizeDocVersion _ =
  Left "MstgToLlvmBitcode: document must be a JSON object"

-- | Decode one JSTG JSON document from raw bytes (the stdin pipe
-- path: @--from-jstg -@ / @--from-mstg@ after the MSTG bridge).
-- 'parseJson' with the same bounds as the file path, then
-- 'normalizeDocVersion', then 'readAstDoc'; empty or garbage bytes
-- are refused, never lowered. Bytes map to chars one-to-one (the
-- JSTG JSON subset is ASCII with @\\u@ escapes, so no locale
-- decoding can corrupt a string literal).
readAstDocBytes :: BS.ByteString -> Either String AstDoc
readAstDocBytes bs
  | BS.null bs = Left "MstgToLlvmBitcode: empty JSTG stream refused"
  | otherwise = do
      value <- parseJson (map byteChar (BS.unpack bs))
      normalized <- normalizeDocVersion value
      readAstDoc normalized
  where
    byteChar w = toEnum (fromEnum w)

-- | Drop unreferenced @Data.Typeable@ and levity-polymorphism
-- representation metadata bindings (@$tc*@\/@$trModule*@
-- plus @$krep@\/@krep$*@) across a whole link unit. Library members
-- have no @main@ root, so 'pruneUnreachable' keeps every binding
-- including GHC 9.14's auto-generated 'Typeable' metadata, whose
-- external @krep$*@\/@TyCon@ references the backend loudly refuses.
-- Metadata referenced from kept code (a genuine 'typeRep' use) stays
-- and still fails loudly as before; genuinely unused exports stay.
-- Single-module lowering is untouched ('pruneUnreachable' already
-- drops unreachable metadata from the @main@ closure).
stripDeadMetadataBinds :: [AstDoc] -> [AstDoc]
stripDeadMetadataBinds docs = map strip docs
  where
    allBinds =
      [bind | doc <- docs, AstBindGroup _ bs <- astItems doc, bind <- bs]
    -- 'AstIdent' has no 'Ord' instance; the derived 'Show' rendering
    -- is a stable deterministic key for the closure.
    identKey (AstBind binder _) = show (binderIdent binder)
    refMap = Map.fromListWith (++)
      [(identKey bind, map show (refsInBind bind)) | bind <- allBinds]
    -- Roots: references out of non-metadata code. Metadata reachable
    -- from here (a genuine 'typeRep' use) stays and still fails loudly
    -- as before; the rest (including metadata-only cycles) is dead.
    roots = Set.unions
      [ Set.fromList (map show (refsInBind bind))
      | bind@(AstBind binder _) <- allBinds
      , not (isMetadataBind binder)
      ]
    live = close roots Set.empty
    close fringe seen
      | Set.null fringe = seen
      | otherwise =
          let (want, rest) = Set.deleteFindMin fringe
          in if want `Set.member` seen
            then close rest seen
            else close (rest `Set.union` Set.fromList
                          (Map.findWithDefault [] want refMap))
                        (Set.insert want seen)
    strip doc = doc { astItems = map stripItem (astItems doc) }
    stripItem (AstBindGroup rec bs) =
      AstBindGroup rec (filter keep bs)
    stripItem item = item
    keep bind@(AstBind binder _)
      | isMetadataBind binder = identKey bind `Set.member` live
      | otherwise = True
    isMetadataBind binder =
      let name = identName (binderIdent binder)
      in "$tc" `isPrefixOf` name
        || "$trModule" `isPrefixOf` name
        -- Levity-polymorphism representation metadata ('$krep',
        -- 'krep$*' shapes): compiler-generated, never user code
        -- ('$' is not a valid Haskell identifier character).
        || "$krep" `isPrefixOf` name
        || "krep$" `isPrefixOf` name

-- | Prune top-level bindings to the transitive reachability closure
-- from the @main@ binding. GHC 9.14 emits unused @Data.Typeable@
-- metadata bindings (@$tc*@, @$trModule@) for every @data@ declaration,
-- referencing external @GHC.Internal.*@ identifiers (@$tcInt@, @TrNameS@,
-- @TyCon@) that have no definition in the module. Lowering every binding
-- would chase those dangling references into a loud @unknown identifier@
-- refusal; unreachable @Typeable@ metadata is dead, so dropping it is
-- sound. Library documents without a @main@ binding keep every binding.
pruneUnreachable :: String -> Maybe String -> [AstBind] -> [AstBind]
pruneUnreachable mainName prefModule binds = case roots of
  [] -> binds
  _ -> filter reachable binds
  where
    named =
      [ bind
      | bind@(AstBind binder _) <- binds
      , identName (binderIdent binder) == mainName
      ]
    preferred = case prefModule of
      Nothing -> named
      Just modName ->
        let mine =
              [ b
              | b@(AstBind binder _) <- named
              , identModule (binderIdent binder) == Just modName
              ]
        in if null mine then named else mine
    roots = [binderIdent binder | AstBind binder _ <- preferred]
    -- Indexed fixpoint (see Note [B3 LLVM Emit Perf]): the binder
    -- map and the visited set are indexed once by 'show' key, so the
    -- whole reachability closure is linear instead of quadratic in
    -- the number of top-level bindings. First-wins on duplicate
    -- binders, matching the old association-list 'lookup'.
    byName :: Map.Map String AstBind
    byName = Map.fromListWith (\_ old -> old)
      [(show (binderIdent binder), bind) | bind@(AstBind binder _) <- binds]
    reachableSet = go Set.empty roots
    go :: Set.Set String -> [AstIdent] -> Set.Set String
    go visited [] = visited
    go visited (want : rest) = case Map.lookup (show want) byName of
      Nothing -> go visited rest
      Just bind
        | Set.member (show want) visited -> go visited rest
        | otherwise ->
            go (Set.insert (show want) visited) (refsInBind bind ++ rest)
    reachable (AstBind binder _) =
      Set.member (show (binderIdent binder)) reachableSet

-- | Identifiers referenced by one top-level binding body.
refsInBind :: AstBind -> [AstIdent]
refsInBind (AstBind _ rhs) = case rhs of
  AstClosure _ _ free _ body _ _ -> free ++ refsInExpr body
  AstConRhs _ con args _ -> con : concatMap refsInArg args

-- | Identifiers referenced by an expression, including applied functions,
-- constructor and type-constructor positions.
refsInExpr :: AstExpr -> [AstIdent]
refsInExpr (AstApp callee args)
  -- A bottom call whose arguments the lowering never materializes
  -- keeps no binding alive (see Note [Frozen Call Stacks and IO
  -- Errors]): the frozen evidence (notably the 'PushCallStack'
  -- allocation-site metadata behind 'withFrozenCallStack') and the
  -- exception payload are ignored by the abort, so the floated
  -- dictionaries and payload closures they mention are dead. Only
  -- these argument-ignoring bottoms prune: 'error'\/'moduleError'
  -- payloads are written out by the lowering, so their references
  -- stay live.
  | isWfcErrorTail callee args || isIoErrorFn callee = [callee]
  | otherwise = callee : concatMap refsInArg args
refsInExpr (AstLit _) = []
refsInExpr (AstCon con args _) = con : concatMap refsInArg args
refsInExpr (AstOp _ args _ tycon) =
  concatMap refsInArg args ++ maybe [] (: []) tycon
refsInExpr (AstCase scrut _ altTy alts) =
  refsInExpr scrut ++ altTyRefs altTy ++ concatMap refsInAlt alts
refsInExpr (AstLet _ binds body) =
  concatMap refsInBind binds ++ refsInExpr body
refsInExpr (AstLetNoEscape _ binds body) =
  concatMap refsInBind binds ++ refsInExpr body
refsInExpr (AstTick _ body) = refsInExpr body

-- | Identifiers referenced by one case alternative.
refsInAlt :: AstAlt -> [AstIdent]
refsInAlt (AstAlt altCon _ body) = altConRefs altCon ++ refsInExpr body

-- | Constructor referenced by an alternative head, if any.
altConRefs :: AstAltCon -> [AstIdent]
altConRefs (DataAlt con) = [con]
altConRefs _ = []

-- | Type constructor referenced by an alternative type, if any.
altTyRefs :: AstAltType -> [AstIdent]
altTyRefs (AlgAlt tycon) = [tycon]
altTyRefs _ = []

-- | Identifier referenced by an argument, if any.
refsInArg :: AstArg -> [AstIdent]
refsInArg (AstVar ident) = [ident]
refsInArg _ = []

-- | Native target this backend emits for: 64-bit ARM macOS, matching the
-- pinned clang host target (and the NEON evidence the check requires).
-- The triple lets @opt@ pick the AArch64 cost model so LoopVectorize
-- fires on the buffer loops; the layout gives integer loads and stores
-- their natural alignment instead of the empty-layout default.
mstgTriple :: String
mstgTriple = "arm64-apple-macosx"

-- | Canonical @arm64-apple-macosx@ data layout as emitted by the pinned
-- clang 21 (matches @clang -target arm64-apple-macosx -emit-llvm@).
-- Identical to 'hostDataLayout' by construction (both verified
-- against the same clang query).
mstgDataLayout :: String
mstgDataLayout = hostDataLayout

-- | See Note [GEP/PHI Shape Gate] in 'MstgToLlvm': refuse ill-typed
-- GEP\/PHI shapes (indexless GEPs, non-first-class PHI types,
-- refused GEP source element types) at lowering time as a
-- 'lowerFail'-shaped @Left@, naming the first offending function,
-- instead of leaving them for the writer to reject at encode time.
-- The writer enforces the same gate plus per-index typing and
-- constant-GEP typing on every module it serializes.
auditGepPhiShapes :: LlvmModule -> Maybe String
auditGepPhiShapes m = goFuncs (modFuncs m)
  where
    goFuncs [] = Nothing
    goFuncs (f : fs) = case funBody f of
      Nothing -> goFuncs fs
      Just blocks -> case firstBad (concatMap blockInsts blocks) of
        Just e -> Just ("GEP/PHI shape refused in " ++ funName f ++ ": " ++ e)
        Nothing -> goFuncs fs
    firstBad [] = Nothing
    firstBad (i : is) = case auditGepPhiInst i of
      Just e -> Just e
      Nothing -> firstBad is

-- | Lower a whole document.
lowerDoc :: AstDoc -> Either String LlvmModule
lowerDoc = lowerDocWith Nothing

-- | Lower a whole document, calling the @mainOverride@ (or @"main"@)
-- binding as the @C@ entry point when present. The default info
-- layout is the fat-slot heap model ('InfoFatSlot').
lowerDocWith :: Maybe String -> AstDoc -> Either String LlvmModule
lowerDocWith = lowerDocWithLayout InfoFatSlot

-- | Post-@TNTC@ info-table layout selector (see
-- @docs\/architecture\/LLVM-BITCODE-AND-POST-STG-BACKEND-PLAN.md@ §4).
--
-- * 'InfoFatSlot': every heap object carries its tag inline as field 0
--   of the fat-slot struct. No auxiliary tables are emitted.
-- * 'InfoGot': indirect closure entry dispatches through a dense
--   @__ghc_entry_got[infoId]@ table while GC\/arity\/tag metadata lives
--   in split @.rodata@ @__ghc_info_table[infoId]@ rows. The heap object
--   encoding is unchanged (the GOT supplements, never replaces, the
--   fat-slot tag, so every @case@ fast path is identical); lowering
--   additionally emits the two tables as typed opaque-@ptr@ globals
--   with zero casts and zero LLVM @prefix@ data, keeping @.text@ 100%
--   pure instructions.
data InfoLayout
  = InfoFatSlot
  | InfoGot
  deriving (Eq, Show)

-- | Parse @--info-layout=got|fat-slot@ (also accepting @fat_slot@,
-- @fatslot@, @tntc-free@ is refused: TNTC prefix data is never
-- emitted by this backend).
parseInfoLayout :: String -> Either String InfoLayout
parseInfoLayout text = case text of
  "fat-slot" -> Right InfoFatSlot
  "fat_slot" -> Right InfoFatSlot
  "fatslot" -> Right InfoFatSlot
  "got" -> Right InfoGot
  _ -> Left ("MstgToLlvmBitcode: unknown info layout: " ++ text
    ++ " (want fat-slot|got)")

-- | Post-@TNTC@ split info-table globals for one link unit.
--
-- Under 'InfoFatSlot' this is empty. Under 'InfoGot' every top-level
-- function entry receives a dense 'InfoId' slot (document order):
--
-- * @__ghc_entry_got = constant [N x ptr]@ (external linkage, so
--   @opt -O2@ GlobalDCE and @-Wl,-dead_strip@ keep the link-unit ABI)
--   in @__DATA,__got@: direct 'ConstGlobalAddr' elements, so indirect
--   closure entry is one GOT load plus an indirect @fastcc@ call with
--   zero casts and zero @prefix@ data;
-- * @__ghc_info_table = constant [N x { i64, i64 }]@ (likewise
--   external) in @.rodata@: cold @(packedHeader, arityAndKind)@ rows, where
--   @packedHeader = (infoId << 32) | kind@ uses the 'GotInfoLayout'
--   codes (@KindFun = 3@; @conTag = 0@ for functions) and the second
--   word carries the entry arity. Thunk tops are data, not code:
--   they are forced through the uniform @mstg.forceThunk@ entry and
--   need no GOT slot.
--
-- Both globals use only 'ConstGlobalAddr'\/'ConstInt' leaves, so the
-- whole-module 'auditModuleQualityWith' zero-cast gate still passes, and
-- every 'LlvmFunc' keeps @funPrefixData = Nothing@ ('mkFunc' never
-- sets it), so @.text@ stays 100% pure instructions.
gotTables :: InfoLayout -> [(AstIdent, EnvVal)] -> [LlvmGlobal]
gotTables InfoFatSlot _ = []
gotTables InfoGot tops = case entries of
  [] -> []
  _ -> [gotGlobal (fromIntegral (length entries)), infoGlobal (fromIntegral (length entries))]
  where
    entries :: [(String, Int)]
    entries = [(code, length (sigParams sig)) | (_, EVFun code sig _) <- tops]
    gotGlobal n = LlvmGlobal
      { globName = "__ghc_entry_got"
      , globLinkage = LExternal
      , globVisibility = VDefault
      , globIsConst = True
      , globType = TyArray n TyPtr
      , globInit = Just (ConstArray (map (ConstGlobalAddr . fst) entries))
      , globSection = Just "__DATA,__got"
      , globAlign = Just 8
      , globUnnamedAddr = UANone
      , globAttrs = []
      }
    infoRow :: Int -> Int -> LlvmConst
    infoRow infoId arity = ConstStruct
      [ ConstInt i64 (fromIntegral infoId * 4294967296 + 3)
      , ConstInt i64 (fromIntegral arity)
      ]
    infoGlobal n = LlvmGlobal
      { globName = "__ghc_info_table"
      , globLinkage = LExternal
      , globVisibility = VDefault
      , globIsConst = True
      , globType = TyArray n (TyStruct False [i64, i64])
      , globInit = Just (ConstArray (zipWith infoRow [0 :: Int ..] (map snd entries)))
      , globSection = Nothing
      , globAlign = Just 8
      , globUnnamedAddr = UANone
      , globAttrs = []
      }

-- | Lower a whole document under an explicit 'InfoLayout'.
lowerDocWithLayout :: InfoLayout -> Maybe String -> AstDoc -> Either String LlvmModule
lowerDocWithLayout layout mainOverride =
  lowerDocWithLayoutAndProtos layout mainOverride Map.empty

-- | Lower one link-unit member under an explicit 'InfoLayout',
-- seeding the whole-module prototype table with the other members'
-- interfaces ('docInterfaceProtos' union) so cross-module direct
-- calls assert against their authoritative 'TyFun' at lowering time
-- (any arity\/representation drift is a loud refusal, never an
-- invented placeholder declaration).
lowerDocWithLayoutAndProtos
  :: InfoLayout -> Maybe String -> InterfaceProtoMap -> AstDoc
  -> Either String LlvmModule
lowerDocWithLayoutAndProtos layout mainOverride extraProtos doc =
  lowerDocWithLayoutTarget layout mainOverride (mstgTriple, mstgDataLayout)
    extraProtos Map.empty doc

-- | Full capability/overflow-aware interfaces of one link-unit
-- member, keyed by mangled code name. The driver unions these
-- across members so cross-module callers forward '%cap' and pack
-- overflow arguments exactly as the owner lowers them.
docSigMap :: AstDoc -> Either String (Map.Map String Sig)
docSigMap = docSigMapFor (mstgTriple, mstgDataLayout)

-- | 'docSigMap' under an explicit @(triple, datalayout)@: packing
-- budgets change signatures, so cross-module callers must use the
-- interface computed under the same target.
docSigMapFor
  :: (String, String) -> AstDoc -> Either String (Map.Map String Sig)
docSigMapFor (triple, _) doc = case unM collect initSt of
  Left err -> Left err
  Right (sigmap, _) -> Right sigmap
  where
    binds = [bind | AstBindGroup _ bs <- astItems doc, bind <- bs]
    initSt = St
      { stNext = 0
      , stDone = []
      , stCur = ""
      , stRev = []
      , stEnv = []
      , stLoop = Nothing
      , stBack = []
      , stFresh = 0
      , stCode = 0
      , stFuncs = []
      , stGlobals = []
      , stStrs = []
      , stTriple = triple
      , stCap = Nothing
      , stBswap = []
      , stBitIntrin = []
      , stIntrins = []
      , stClosures = []
      , stForeign = []
      , stIntrinSet = Set.empty
      , stBswapSet = Set.empty
      , stBitIntrinSet = Set.empty
      , stForeignMap = Map.empty
      , stConMap = Map.empty
      , stBoxMap = Map.empty
      }
    collect = do
      topTypes <- eitherFail
        (fixResultTypes [] [(binderIdent b, r) | AstBind b r <- binds])
      tops <- mapM (declareTop topTypes) binds
      pure
        (Map.fromList
          [(code, sig) | (_, EVFun code sig _) <- tops])

-- | Lower one link-unit member under an explicit 'InfoLayout',
-- target triple, full cross-member signatures, and the other
-- members' lossy interfaces. Unknown explicit triples fail closed
-- in 'resolveTargetLayout' before any code is emitted; the resolved
-- triple and datalayout land in the module header verbatim.
lowerDocWithLayoutTarget
  :: InfoLayout -> Maybe String -> (String, String) -> InterfaceProtoMap
  -> Map.Map String Sig -> AstDoc -> Either String LlvmModule
lowerDocWithLayoutTarget layout mainOverride (triple, datalayout) extraProtos sigmap doc =
  case unM assemble initSt of
    Left err -> Left err
    Right (modul, _) -> Right modul
  where
    initSt = St
      { stNext = 0
      , stDone = []
      , stCur = ""
      , stRev = []
      , stEnv = []
      , stLoop = Nothing
      , stBack = []
      , stFresh = 0
      , stCode = 0
      , stFuncs = []
      , stGlobals = []
      , stStrs = []
      , stTriple = triple
      , stCap = Nothing
      , stBswap = []
      , stBitIntrin = []
      , stIntrins = []
      , stClosures = []
      , stForeign = []
      , stIntrinSet = Set.empty
      , stBswapSet = Set.empty
      , stBitIntrinSet = Set.empty
      , stForeignMap = Map.empty
      , stConMap = conTableMap consoles
      , stBoxMap = conNameTagTableMap consoles
      }
    items = astItems doc
    binds = [bind | AstBindGroup _ bs <- items, bind <- bs]
    consoles =
      astConstructors doc ++ runtimeConFallbacks (astConstructors doc) (astTycons doc)
    strings = [(binder, bytes) | AstString binder bytes <- items]
    mainName = case mainOverride of
      Just name -> name
      Nothing -> "main"
    keptBinds = pruneUnreachable mainName (Just (astModule doc)) binds
    assemble = do
      topTypes <- eitherFail
        (fixResultTypes [] [(binderIdent b, r) | AstBind b r <- keptBinds])
      strTops <- mapM (uncurry declareString) (zip [0 :: Int ..] strings)
      bindTops <- mapM (declareTop topTypes) keptBinds
      conTops <- declareNullaries consoles
      let tops = strTops ++ conTops ++ bindTops
          -- Whole-module prototype table, computed BEFORE any body
          -- is lowered: top-level functions (forward and mutual
          -- references included), the other link-unit members'
          -- interfaces in multi-module mode, plus every
          -- runtime\/external symbol. Direct calls assert against
          -- it; the post-pass below pins the remainder.
          protos =
            Map.union (topProtos bindTops)
              (Map.union (sigmapProtos sigmap)
                (Map.union extraProtos rtsInterface))
          ctx = Ctx tops topTypes consoles (astTycons doc) protos extraProtos sigmap
            (conLayoutTableMap consoles) (tyconConTableMap consoles)
      -- See Note [Closure Registry Pre-Pass]: seed the generic-apply
      -- registry with every outlined function before any body lowers,
      -- so dispatch sites see later-outlined closures too. The
      -- scratch replay starts from this exact state (helpers
      -- included), so fresh labels coincide with the real pass.
      fullRegistry <- collectClosureRegistry ctx keptBinds
      M $ \st -> Right ((), st {stClosures = fullRegistry})
      emitRtHelpers ctx
      mapM_ (lowerTopBind ctx) keptBinds
      mainFunc <- lowerMain ctx (Just (astModule doc)) mainName keptBinds
      st <- M $ \s -> Right (s, s)
      let funcs =
            [mallocDecl, trapDecl, putcharDecl, writeDecl, exitDecl, callocDecl, clockGettimeDecl, ecvtDecl, strtodDecl, fopenDecl, fcloseDecl, fwriteDecl, fputcDecl, strlenDecl, freeDecl, memcmpDecl, memmoveDecl, memsetDecl, schedYieldDecl]
              ++ [mstgAbort, mstgAlloc, mstgAllocSlow, mstgForce, printU64, printI64]
              -- Accumulators below are newest-first (see Note
              -- [B3 LLVM Emit Perf]): one reversal each restores
              -- first-use emission order bit-identically.
              ++ map bswapDecl (reverse (stBswap st))
              ++ map bitIntrinDecl (reverse (stBitIntrin st))
              -- Boxed-dictionary count intrinsics ('bitsWord64Builtin').
              -- 'noteBswap' records only 'stBswap', so 'stIntrins' never
              -- holds 'IBswap' and this list cannot duplicate the
              -- 'bswapDecl' declarations above.
              ++ map intrinsicDecl (reverse (stIntrins st))
              ++ map foreignDecl (reverse (stForeign st))
              ++ map coalesceAllocSlabsFunc (reverse (stFuncs st))
              ++ [func | Just func <- [mainFunc]]
          raw =
            LlvmModule triple datalayout (astUnit doc ++ "." ++ astModule doc) ([nurseryHp, nurseryHpLim, slowLockGlobal, capGlobal, fiberRootGlobal, stackDepthGlobal, stackLimitGlobal, exceptionGlobal, exceptionDepthGlobal, exceptionFrameHeadGlobal, argvCountGlobal, argvVecGlobal] ++ reverse (stGlobals st) ++ gotTables layout bindTops) [] funcs False
      -- Whole-module IR quality seal: eliminate residual cast soup,
      -- canonicalize every declaration and direct call to the
      -- authoritative generalized prototype, then enforce the
      -- mandatory contract (zero pointer\/integer laundering,
      -- prototype agreement). Any violation fails lowering loudly.
      let cleaned = eliminateCastSoup raw
          (canon, conflicts) = canonicalizeModule rtsInterface cleaned
      case conflicts of
        (conflict : _) ->
          lowerFail
            ("MstgToLlvmBitcode: prototype conflict: " ++ show conflict)
        -- See Note [Address Escape Lowering]: the gate exempts exactly
        -- the three outlined address-escape helpers; every other
        -- function must stay cast-free.
        [] -> case auditModuleQualityWith
                   (exemptNames ["mstg.addr2Int", "mstg.int2Addr", "mstg.minusAddr"])
                   canon of
          Left issues ->
            lowerFail
              ("MstgToLlvmBitcode: IR quality gate: " ++ show issues)
          Right () -> case auditFloatHeapClosureCc canon of
            Just e -> lowerFail ("MstgToLlvmBitcode: " ++ e)
            Nothing -> case auditGepPhiShapes canon of
              Just e -> lowerFail ("MstgToLlvmBitcode: " ++ e)
              -- W296 symbol seal (See Note [W296 Symbol Uniqueness]
              -- in 'MstgToLlvm'): canonicalization merges duplicate
              -- declarations, but two same-named definitions the
              -- lowering emitted (a binding and a foreign/RTS
              -- declaration) must refuse here rather than reach
              -- the writer as a duplicate symbol table entry.
              Nothing -> case auditSymbolUniqueness canon of
                Just e -> lowerFail ("MstgToLlvmBitcode: " ++ e)
                Nothing -> pure canon
-- | Emit one shared global per field-less constructor (@[]@, 'True',
-- 'False', ...), so uses lower as ordinary global references. The
-- object is a zero-payload 'objType' (@{ i64 tag }@); sharing is
-- sound because nullary constructors are immutable values.
declareNullaries :: [AstConstructor] -> M [(AstIdent, EnvVal)]
declareNullaries cons = mapM declare (nullaryCons cons)
  where
    declare (AstConstructor con _ tag _ _) = do
      let name = mangleTop con ++ ".null." ++ show tag
      addGlobal
        (LlvmGlobal name LInternal VDefault True (objType 0)
          (Just (ConstStruct [ConstInt i64 tag])) Nothing Nothing UANone [])
      pure (con, EVVal (ValGlobal name) TyPtr)
    nullaryCons cs =
      [c | c@(AstConstructor _ _ _ _ (FieldReps [])) <- cs]
-- | Eagerly declare one top-level string literal global.
declareString :: Int -> (AstBinder, String) -> M (AstIdent, EnvVal)
declareString idx (binder, bytes) = do
  let name = "mstg.str.top." ++ show idx
  decoded <- eitherFail (hexDecode bytes)
  if any (== 0) decoded
    then lowerFail "MstgToLlvmBitcode: string literal with NUL byte"
    else do
      let len = length decoded
          arrTy = TyArray (fromIntegral (len + 1)) (TyInt 8)
      addGlobal
        (LlvmGlobal name LInternal VDefault True arrTy
          (Just (ConstCString (BS.pack (map fromIntegral decoded))))
          Nothing
          Nothing
          UANone
          [])
      pure (binderIdent binder, EVStr name len)

-- | Top-level environment entry for one binding (functions, thunks
-- and pre-declared strings; the code and objects are emitted later).
declareTop
  :: [(AstIdent, [LlvmType])] -> AstBind -> M (AstIdent, EnvVal)
declareTop topTypes (AstBind binder rhs) = case rhs of
  AstClosure _ _ _ args _ _ _ -> do
    resultTys <- case lookup (binderIdent binder) topTypes of
      Just tys -> pure tys
      Nothing -> lowerFail "MstgToLlvmBitcode: internal: result type lost"
    if null args
      then pure (binderIdent binder, EVVal (ValGlobal (mangleTop (binderIdent binder))) TyPtr)
      else do
        paramTys <- mapM argRepType args
        triple <- getTriple
        let sig = mkSig triple (rhsNeedsCap rhs) paramTys (tupleOf resultTys)
        registerClosure (mangleTop (binderIdent binder)) sig []
        pure (binderIdent binder, EVFun (mangleTop (binderIdent binder)) sig [])
  AstConRhs {} ->
    pure (binderIdent binder, EVVal (ValGlobal (mangleTop (binderIdent binder))) TyPtr)

-- | The @C@ entry point for a zero-argument integer @main@ binding, or
-- 'Nothing' for library modules. Anything else is a loud refusal.
--
-- A void-formal @main@ (every formal has empty reps, matching the
-- lowered signature slot for slot) is morally zero-argument and
-- receives 'voidDummy' actuals; any real formal is refused.
allVoidFormals :: AstRhs -> [LlvmType] -> Bool
allVoidFormals (AstClosure _ _ _ args _ _ _) params =
  length args == length params && all (null . binderReps) args
allVoidFormals _ params = null params
lowerMain :: Ctx -> Maybe String -> String -> [AstBind] -> M (Maybe LlvmFunc)
lowerMain ctx prefModule mainName binds =
  case prefer named of
    [] -> pure Nothing
    (AstBind binder rhs : _) -> case lookup (binderIdent binder) (ctxTops ctx) of
      Just (EVFun name sig [])
        | allVoidFormals rhs (sigUserRegs sig ++ sigOverflow sig) ->
            case sigRet sig of
              TyInt _ -> do
                actuals <- mainActuals sig
                pure (Just (mkMain name sig actuals))
              TyPtr -> do
                actuals <- mainActuals sig
                pure (Just (mkMainIO name sig actuals))
              _ ->
                lowerFail "MstgToLlvmBitcode: main must return an integer or IO"
      Just (EVFun _ _ _) ->
        lowerFail "MstgToLlvmBitcode: main takes arguments"
      Just (EVVal (ValGlobal obj) _) ->
        case lookup (binderIdent binder) (ctxTopTypes ctx) of
          Just [TyInt _] -> pure (Just (mkMainThunk obj))
          Just [TyPtr] -> pure (Just (mkMainThunkIO obj))
          _ -> lowerFail "MstgToLlvmBitcode: main must return an integer or IO"
      _ -> lowerFail "MstgToLlvmBitcode: main binding has unexpected shape"
  where
    named = [bind | bind@(AstBind binder _) <- binds, identName (binderIdent binder) == mainName]
    prefer bs = case prefModule of
      Nothing -> bs
      Just modName ->
        let mine = [b | b@(AstBind binder _) <- bs, identModule (binderIdent binder) == Just modName]
        in if null mine then bs else mine

-- Note [C Entry Overflow Actuals]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'mainActuals' builds the call into the worker for a void-formal
-- @main@: one dummy word per register-kept user parameter
-- ('sigUserRegs', the root capability first when the worker takes
-- '%cap'), plus the packed overflow struct itself when void formals
-- spill past the target @fastcc@ GPR budget. 'sigCallParams' must
-- not be counted here: it includes the trailing packed @%overflow@
-- register slot when spilling, so counting it hands the worker one
-- dummy too many (the slot dummy plus the struct), and the LLVM
-- verifier rejects the module as a bad-signature call
-- (@opt -passes=verify@ fails). Real mains carry a single void
-- formal today, so only a 9+ void-formal @main@ reaches the spill
-- branch on the 8-register targets; the contract holds for every
-- arity regardless.
-- See Note [C Entry Overflow Actuals] at 'mkMain' and 'mkMainIO'.
--
-- | Entry-point actuals for a void-formal @main@: dummy words for
-- every register-kept user parameter (the root capability when the
-- worker takes '%cap'), plus a packed overflow struct when void
-- formals spill past the target GPR budget
-- (See Note [C Entry Overflow Actuals]).
mainActuals :: Sig -> M [LlvmValue]
mainActuals sig = do
  capVs <- if sigCap sig then (: []) <$> capActual else pure []
  ovfPtr <- case sigOverflow sig of
    [] -> pure []
    ov -> (: []) <$> buildOverflowStruct sig (replicate (length ov) voidDummy)
  pure (capVs ++ replicate (length (sigUserRegs sig)) voidDummy ++ ovfPtr)

-- | Prefix an @IO@ entry body with the argument-vector stash (See Note [Program Arguments]): @main(i32 %argc, ptr %argv)@ stores
-- the count (sign-extended to @i64@) and the vector into
-- @mstg.argc@ and @mstg.argv@, then enters the body at
-- @entry.cont@.
stashArgvBlocks :: [LlvmBlock] -> [LlvmBlock]
stashArgvBlocks rest =
  LlvmBlock "entry"
    [ ICast CSExt (ValArg 0) i64
    , IStore (ValTmp 0) (ValGlobal "mstg.argc") Nothing False
    , IStore (ValArg 1) (ValGlobal "mstg.argv") Nothing False
    , IBr "entry.cont"
    ] : rest

-- | The @C@ entry point for a void-formal @IO@ @main@: stash
-- @argc@ and @argv@, run the action, discard the (state) result,
-- and exit 0 (actuals built by 'mainActuals';
-- See Note [C Entry Overflow Actuals]).
mkMainIO :: String -> Sig -> [LlvmValue] -> LlvmFunc
mkMainIO funName sig actuals =
  mkFunc "main" LExternal CCC i32 [(i32, []), (TyPtr, [])] [] []
    (stashArgvBlocks restBlocks)
  where
    callTy = TyFun (sigRet sig) (sigParams sig) False
    restBlocks =
      [ LlvmBlock "entry.cont"
        [ ICall TailNone CCFast callTy (ValGlobal funName) actuals []
        , IRet (Just (i32, intConst i32 0))
        ]
      ]

-- | The @C@ entry point for a thunk @main@ returning lifted 'IO':
-- stash @argc@ and @argv@, force the thunk, discard the result,
-- and exit 0.
mkMainThunkIO :: String -> LlvmFunc
mkMainThunkIO objName =
  mkFunc "main" LExternal CCC i32 [(i32, []), (TyPtr, [])] [] []
    (stashArgvBlocks restBlocks)
  where
    forceTy = TyFun TyPtr [TyPtr, TyPtr] False
    restBlocks =
      [ LlvmBlock "entry.cont"
        [ ICall TailNone CCFast forceTy (ValGlobal "mstg.forceThunk")
            [ValGlobal objName, ValGlobal capGlobalName] []
        , IRet (Just (i32, intConst i32 0))
        ]
      ]
