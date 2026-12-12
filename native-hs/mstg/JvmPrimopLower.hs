-- SPDX-License-Identifier: Apache-2.0
-- | Primitive-operation lane classification for the JVM backend bridge.
--
-- Lane selection is by result representation spelling: @int@ (and the
-- narrow @int8@\/@int16@\/@int32@ machine spellings), @word@
-- (and @word8@\/@word16@\/@word32@\/@word64@\/@int64@), @double@\/
-- @float@, and @char@ share mnemonic names across lanes (GHC reuses
-- @+#@ for @Int#@, @Word#@, @Double#@ and @Float#@), so the caller
-- resolves the lane first and dispatches on the name within it.
-- Unsigned @Word#@ division and comparison lower to
-- @java\/lang\/Long.divideUnsigned@\/@remainderUnsigned@\/
-- @compareUnsigned@; state-token spellings erase to a null reference.
-- Every other spelling (@lifted@, @unlifted@, @boxed@, @addr@, @vec:@)
-- rides the reference lane.
module JvmPrimopLower
  ( PrimLane (..)
  , laneOfRep
  , isWordOp
  , isDoubleOp
  , isCharOp
  , isTagOp
  , isSeqOp
  , isExceptionOp
  , isStateRep
  , isStdoutOp
  , isUnsignedWordOp
  , isUnsignedDivRemOp
  , unsignedDivRemOps
  , unsignedDivRemCall
  , isShiftWordOp
  , isNarrowWordLeftShiftOp
  -- Boot-archive surface (WO37): lane families beyond the scalar kernel.
  , isIntArithOp
  , isIntCmpOp
  , isIntShiftOp
  , isIntConvOp
  , isIntBitOp
  , isWordCmpOp
  , isWordShiftOp
  , isWordConvOp
  , isSignedWord64Op
  , isDoubleCmpOp
  , isDoubleConvOp
  , isDoubleMathOp
  , isNarrowToIntOp
  , isNarrowToWordOp
  , isAddrCmpOp
  , isEqAddrOp
  , isNeAddrOp
  , isAddrOrdOp
  , isIndexCharOffAddrOp
  , isIndexWord8OffAddrOp
  , isRaiseLikeOp
  , isMaskOp
  , isVoidResultOp
  , isTouchOp
  , isArrayOp
  , isByteArrayOp
  , isMutVarOp
  , isMVarOp
  , isTVarOp
  , isStmOp
  , isWeakOp
  , isStablePtrOp
  , isMkWeakNoFinalizerOp
  , isDeRefWeakOp
  , isMakeStablePtrOp
  , isCopyByteArrayOp
  , isThreadOp
  , isForkOp
  , isYieldOp
  , isDelayOp
  , isAtomicallyOp
  , isConcurrencyOp
  , isThrowToOp
  , isMyThreadIdOp
  , isKillThreadOp
  , isAsyncThreadOp
  , isBoxedCharOp
  , isBoxedWord8Op
  , isBoxedWord8ArithOp
  , isBoxedWord8CmpOp
  , isBoxedScalarOp
  , isProfilingOp
  , isPrimitiveRep
  , isPrimitiveWorkerCall
  , directWorkerNameFor
  , narrowIntShiftOps
  , isNarrowIntShiftOp
  , floatCmpOps
  , isFloatCmpOp
  , strictPrimopArity
  , strictPrimopArityOk
  , checkStrictPrimopArity
  , checkPrimopInventories
  ) where

import qualified Data.Set as Set

-- Note [Shared primop classifier sets]
-- Every per-name predicate below used to scan a freshly built literal
-- list with @(==)@: linear per call and quadratic across a module
-- (and 'isWordOp' rebuilt five lists with @(++)@ on every call). The
-- sets here are computed once and shared; 'Set.member' keeps every
-- predicate result identical with logarithmic lookup and no per-call
-- allocation. No name was added or removed: each set holds exactly
-- the literals of the list it replaces.
wordArithSet, wordCmpSet, wordConvSet, narrowWordArithSet, narrowWordCmpSet :: Set.Set String
wordArithSet = Set.fromList
  [ "plusWord#", "subWord#", "mulWord#", "timesWord#", "quotWord#", "remWord#"
  , "and#", "or#", "xor#", "not#"
  , "uncheckedShiftL#", "uncheckedShiftRL#", "uncheckedShiftRA#"
  ]
wordCmpSet = Set.fromList
  ["eqWord#", "neWord#", "gtWord#", "geWord#", "ltWord#", "leWord#"]
wordConvSet = Set.fromList ["int2Word#", "word2Int#"]
narrowWordArithSet = Set.fromList
  [ "plusWord8#", "plusWord16#", "plusWord32#", "plusWord64#"
  , "subWord8#", "subWord16#", "subWord32#", "subWord64#"
  , "timesWord8#", "timesWord16#", "timesWord32#", "timesWord64#"
  , "and64#", "or64#", "xor64#", "not64#"
  , "andWord8#", "orWord8#", "xorWord8#", "notWord8#"
  , "andWord16#", "orWord16#", "xorWord16#", "notWord16#"
  , "andWord32#", "orWord32#", "xorWord32#", "notWord32#"
  ]
narrowWordCmpSet = Set.fromList
  [ "eqWord64#", "neWord64#", "gtWord64#", "geWord64#", "ltWord64#", "leWord64#"
  , "gtWord8#", "geWord8#", "ltWord8#", "leWord8#"
  , "gtWord16#", "geWord16#", "ltWord16#", "leWord16#"
  , "gtWord32#", "geWord32#", "ltWord32#", "leWord32#"
  ]
-- | Narrow word LEFT shifts: the post-shift width mask alone
-- decides the low bits (they depend only on the low bits of the
-- value), so the emitter may skip the pre-shift mask the logical
-- right shifts need. See Note [Narrow Word Shift Masks] in
-- 'MstgToJvmClass'.
narrowWordLeftShiftOpSet :: Set.Set String
narrowWordLeftShiftOpSet = Set.fromList
  [ "uncheckedShiftLWord8#", "uncheckedShiftLWord16#", "uncheckedShiftLWord32#"
  ]
doubleOpSet, charOpSet, unsignedWordOpSet :: Set.Set String
doubleOpSet = Set.fromList
  [ "+#", "-#", "*#", "/#", "==#", "/=#", "<#", "<=#", ">#", ">=#"
  , "+##", "-##", "*##", "/##", "==##", "/=##", "<##", "<=##", ">##", ">=##"
  , "int2Double#", "double2Int#", "int2Float#", "float2Int#"
  , "word2Double#", "double2Word#", "word2Float#", "float2Word#"
  , "double2Float#", "float2Double#", "divideFloat#"
  , "negateDouble#", "negateFloat#", "**##", "powerFloat#"
  ]
charOpSet = Set.fromList
  [ "chr#", "ord#", "eqChar#", "neChar#"
  , "gtChar#", "geChar#", "ltChar#", "leChar#"
  ]
unsignedWordOpSet = Set.fromList
  ["quotWord#", "remWord#", "gtWord#", "geWord#", "ltWord#", "leWord#"
  , "quotWord64#", "remWord64#", "gtWord64#", "geWord64#", "ltWord64#", "leWord64#"
  , "gtWord8#", "geWord8#", "ltWord8#", "leWord8#"
  , "gtWord16#", "geWord16#", "ltWord16#", "leWord16#"
  , "gtWord32#", "geWord32#", "ltWord32#", "leWord32#"
  ]
intArithOpSet, intCmpOpSet, intShiftOpSet, intConvOpSet, intBitOpSet :: Set.Set String
intArithOpSet = Set.fromList
  [ "+#", "-#", "*#", "quot#", "rem#", "quotInt#", "remInt#"
  , "plusInt8#", "subInt8#", "timesInt8#", "quotInt8#", "remInt8#", "negateInt8#"
  , "plusInt16#", "subInt16#", "timesInt16#", "quotInt16#", "remInt16#", "negateInt16#"
  , "plusInt32#", "subInt32#", "timesInt32#", "quotInt32#", "remInt32#", "negateInt32#"
  , "negateInt#", "addIntC#", "subIntC#"
  ]
intCmpOpSet = Set.fromList
  [ "==#", "/=#", "<#", "<=#", ">#", ">=#"
  , "eqInt8#", "neInt8#", "gtInt8#", "geInt8#", "ltInt8#", "leInt8#"
  , "eqInt16#", "neInt16#", "gtInt16#", "geInt16#", "ltInt16#", "leInt16#"
  , "eqInt32#", "neInt32#", "gtInt32#", "geInt32#", "ltInt32#", "leInt32#"
  , "eqChar#", "neChar#", "gtChar#", "geChar#", "ltChar#", "leChar#"
  , "eqWord8#", "neWord8#", "gtWord8#", "geWord8#", "ltWord8#", "leWord8#"
  , "eqWord16#", "neWord16#", "gtWord16#", "geWord16#", "ltWord16#", "leWord16#"
  , "eqWord32#", "neWord32#", "gtWord32#", "geWord32#", "ltWord32#", "leWord32#"
  , "eqInt64#", "neInt64#", "gtInt64#", "geInt64#", "ltInt64#", "leInt64#"
  ]
intShiftOpSet = Set.fromList
  [ "uncheckedIShiftL#", "uncheckedIShiftRL#", "uncheckedIShiftRA#"
  , "uncheckedIShiftL64#", "uncheckedIShiftRL64#", "uncheckedIShiftRA64#"
  , "uncheckedShiftRLInt8#", "uncheckedShiftRLInt16#", "uncheckedShiftRLInt32#"
  ]
intConvOpSet = Set.fromList
  [ "intToInt8#", "intToInt16#", "intToInt32#"
  , "int8ToInt#", "int16ToInt#", "int32ToInt#"
  , "int16ToWord16#", "int32ToWord32#", "word16ToInt16#", "word32ToInt32#"
  , "word2Int#", "word8ToInt8#", "narrow8Int#", "narrow16Int#", "narrow32Int#"
  , "int64ToInt#", "word64ToInt#"
  ]
intBitOpSet = Set.fromList
  [ "andI#", "orI#", "xorI#", "notI#"
  , "andInt8#", "orInt8#", "xorInt8#", "notInt8#"
  , "andInt16#", "orInt16#", "xorInt16#", "notInt16#"
  , "andInt32#", "orInt32#", "xorInt32#", "notInt32#"
  , "popCnt#", "popCnt8#", "popCnt16#", "popCnt32#", "popCnt64#"
  , "clz#", "clz8#", "clz16#", "clz32#", "clz64#"
  , "ctz#", "ctz8#", "ctz16#", "ctz32#", "ctz64#"
  , "bitReverse8#", "bitReverse16#", "bitReverse32#", "bitReverse64#"
  , "byteSwap#", "byteSwap16#", "byteSwap32#", "byteSwap64#"
  ]
wordCmpOpSet, wordConvOpSet, signedWord64OpSet :: Set.Set String
wordCmpOpSet = Set.fromList
  [ "eqWord#", "neWord#", "gtWord#", "geWord#", "ltWord#", "leWord#"
  , "eqWord64#", "neWord64#", "gtWord64#", "geWord64#", "ltWord64#", "leWord64#"
  , "eqWord8#", "neWord8#", "gtWord8#", "geWord8#", "ltWord8#", "leWord8#"
  , "eqWord16#", "neWord16#", "gtWord16#", "geWord16#", "ltWord16#", "leWord16#"
  , "eqWord32#", "neWord32#", "gtWord32#", "geWord32#", "ltWord32#", "leWord32#"
  , "eqInt64#", "neInt64#", "gtInt64#", "geInt64#", "ltInt64#", "leInt64#"
  ]
wordConvOpSet = Set.fromList
  [ "int2Word#", "word8ToWord#", "word16ToWord#", "word32ToWord#", "word64ToWord#"
  , "wordToWord8#", "wordToWord16#", "wordToWord32#", "wordToWord64#"
  , "word8ToWord16#", "int64ToWord64#", "word64ToInt64#"
  , "narrow8Word#", "narrow16Word#", "narrow32Word#"
  ]
signedWord64OpSet = Set.fromList
  [ "plusInt64#", "subInt64#", "timesInt64#", "quotInt64#", "remInt64#", "negateInt64#"
  , "addInt64C#", "subInt64C#"
  ]
doubleCmpOpSet, doubleConvOpSet, doubleMathOpSet :: Set.Set String
doubleCmpOpSet = Set.fromList
  [ "==#", "/=#", "<#", "<=#", ">#", ">=#"
  , "==##", "/=##", "<##", "<=##", ">##", ">=##"
  , "eqFloat#", "neFloat#", "gtFloat#", "geFloat#", "ltFloat#", "leFloat#"
  ]
doubleConvOpSet = Set.fromList
  [ "int2Double#", "double2Int#", "int2Float#", "float2Int#"
  , "word2Double#", "double2Word#", "word2Float#", "float2Word#"
  , "double2Float#", "float2Double#", "int64ToDouble#", "doubleToInt64#"
  ]
doubleMathOpSet = Set.fromList
  [ "sinDouble#", "cosDouble#", "tanDouble#", "asinDouble#", "acosDouble#", "atanDouble#"
  , "sinhDouble#", "coshDouble#", "tanhDouble#", "asinhDouble#", "acoshDouble#", "atanhDouble#"
  , "expDouble#", "logDouble#", "sqrtDouble#", "fabsDouble#", "expm1Double#", "log1pDouble#"
  , "sinFloat#", "cosFloat#", "tanFloat#", "asinFloat#", "acosFloat#", "atanFloat#"
  , "sinhFloat#", "coshFloat#", "tanhFloat#", "asinhFloat#", "acoshFloat#", "atanhFloat#"
  , "expFloat#", "logFloat#", "sqrtFloat#", "fabsFloat#", "expm1Float#", "log1pFloat#"
  ]
narrowToIntOpSet, narrowToWordOpSet, addrCmpOpSet :: Set.Set String
narrowToIntOpSet = Set.fromList
  [ "int8ToInt#", "int16ToInt#", "int32ToInt#", "word8ToInt#", "word16ToInt#"
  , "word32ToInt#", "chr#", "ord#", "int64ToInt#", "word64ToInt#"
  ]
narrowToWordOpSet = Set.fromList
  [ "intToInt64#", "intToWord64#", "wordToInt64#", "int8ToWord8#"
  , "int16ToWord16#", "int32ToWord32#"
  ]
addrCmpOpSet = Set.fromList
  ["eqAddr#", "neAddr#", "ltAddr#", "leAddr#", "gtAddr#", "geAddr#"]
addrEqOpSet, addrNeOpSet, addrOrdOpSet :: Set.Set String
addrEqOpSet = Set.fromList ["eqAddr#"]
addrNeOpSet = Set.fromList ["neAddr#"]
addrOrdOpSet = Set.fromList ["ltAddr#", "leAddr#", "gtAddr#", "geAddr#"]
addrOffCharOpSet, addrOffByteOpSet :: Set.Set String
addrOffCharOpSet = Set.fromList
  ["indexCharOffAddr#", "readCharOffAddr#", "indexWideCharOffAddr#", "readWideCharOffAddr#"]
addrOffByteOpSet = Set.fromList ["indexWord8OffAddr#"]
raiseLikeOpSet, maskOpSet, voidResultOpSet :: Set.Set String
raiseLikeOpSet = Set.fromList
  ["raise#", "raiseIO#", "raiseDivZero#", "raiseOverflow#", "raiseUnderflow#"]
maskOpSet = Set.fromList
  ["maskAsyncExceptions#", "maskUninterruptible#", "unmaskAsyncExceptions#"]
voidResultOpSet = Set.fromList
  [ "touch#", "keepAlive#", "noDuplicate#", "yield#", "waitRead#", "waitWrite#"
  , "delay#", "setAddrRange#", "copyAddrToAddr#", "copyAddrToAddrNonOverlapping#"
  , "copyAddrToByteArray#", "copyByteArrayToAddr#", "writeTVar#", "killThread#", "throwTo#"
  , "labelThread#", "fork#", "forkOn#", "traceEvent#", "traceMarker#"
  ]
arrayOpSet, byteArrayOpSet, mutVarOpSet, mVarOpSet :: Set.Set String
arrayOpSet = Set.fromList
  [ "newArray#", "newSmallArray#", "readArray#", "writeArray#"
  , "indexArray#", "sizeofArray#", "sizeofSmallArray#", "sizeofMutableArray#"
  , "getSizeofSmallMutableArray#", "unsafeFreezeArray#", "unsafeThawArray#"
  , "copyArray#", "copyMutableArray#", "copySmallMutableArray#", "cloneArray#"
  , "cloneSmallArray#", "freezeSmallArray#", "thawSmallArray#", "casArray#"
  , "readIntArray#", "writeIntArray#", "readWordArray#", "writeWordArray#"
  , "indexIntArray#", "indexWordArray#", "shrinkSmallMutableArray#"
  ]
byteArrayOpSet = Set.fromList
  [ "newByteArray#", "newPinnedByteArray#", "newAlignedPinnedByteArray#"
  , "readWord8Array#", "writeWord8Array#", "indexWord8Array#"
  , "indexWord8ArrayAsChar#", "indexWord8ArrayAsAddr#", "indexWord8ArrayAsFloat#"
  , "indexWord8ArrayAsDouble#", "indexWord8ArrayAsInt#", "indexWord8ArrayAsWord#"
  , "indexWord8ArrayAsWideChar#", "indexWord8ArrayAsStablePtr#"
  , "readWord8ArrayAsChar#", "readWord8ArrayAsAddr#", "readWord8ArrayAsFloat#"
  , "readWord8ArrayAsDouble#", "readWord8ArrayAsInt#", "readWord8ArrayAsWord#"
  , "readWord8ArrayAsWideChar#", "readWord8ArrayAsStablePtr#"
  , "writeWord8ArrayAsChar#", "writeWord8ArrayAsAddr#", "writeWord8ArrayAsFloat#"
  , "writeWord8ArrayAsDouble#", "writeWord8ArrayAsInt#", "writeWord8ArrayAsWord#"
  , "writeWord8ArrayAsWideChar#", "writeWord8ArrayAsStablePtr#"
  , "sizeofByteArray#", "sizeofMutableByteArray#", "getSizeofMutableByteArray#"
  , "shrinkMutableByteArray#", "unsafeFreezeByteArray#"
  , "copyByteArray#", "copyMutableByteArray#", "copyByteArrayToAddr#"
  , "byteArrayContents#", "mutableByteArrayContents#", "sameMutableByteArray#"
  , "indexWord8OffAddr#", "readWord8OffAddr#", "writeWord8OffAddr#"
  , "indexCharOffAddr#", "readCharOffAddr#", "writeCharOffAddr#"
  , "indexWideCharOffAddr#", "readWideCharOffAddr#", "writeWideCharOffAddr#"
  , "indexIntOffAddr#", "readIntOffAddr#", "writeIntOffAddr#"
  , "indexWordOffAddr#", "readWordOffAddr#", "writeWordOffAddr#"
  , "indexAddrOffAddr#", "readAddrOffAddr#", "writeAddrOffAddr#"
  , "indexStablePtrOffAddr#", "readStablePtrOffAddr#", "writeStablePtrOffAddr#"
  , "indexFloatOffAddr#", "readFloatOffAddr#", "writeFloatOffAddr#"
  , "indexDoubleOffAddr#", "readDoubleOffAddr#", "writeDoubleOffAddr#"
  , "indexInt8OffAddr#", "readInt8OffAddr#", "writeInt8OffAddr#"
  , "indexInt16OffAddr#", "readInt16OffAddr#", "writeInt16OffAddr#"
  , "indexInt32OffAddr#", "readInt32OffAddr#", "writeInt32OffAddr#"
  , "indexInt64OffAddr#", "readInt64OffAddr#", "writeInt64OffAddr#"
  , "indexWord16OffAddr#", "readWord16OffAddr#", "writeWord16OffAddr#"
  , "indexWord32OffAddr#", "readWord32OffAddr#", "writeWord32OffAddr#"
  , "indexWord64OffAddr#", "readWord64OffAddr#", "writeWord64OffAddr#"
  , "setByteArray#", "fillByteArray#"
  ]
mutVarOpSet = Set.fromList
  [ "newMutVar#", "readMutVar#", "writeMutVar#", "sameMutVar#"
  , "atomicModifyMutVar2#", "atomicModifyMutVar_#", "atomicSwapMutVar#", "casMutVar#"
  ]
mVarOpSet = Set.fromList
  [ "newMVar#", "takeMVar#", "putMVar#", "readMVar#"
  , "tryTakeMVar#", "tryPutMVar#", "tryReadMVar#", "isEmptyMVar#"
  , "sameMVar#"
  ]
tVarOpSet, stmOpSet, weakOpSet, stablePtrOpSet, threadOpSet, profilingOpSet :: Set.Set String
tVarOpSet = Set.fromList
  ["newTVar#", "readTVar#", "readTVarIO#", "writeTVar#", "sameTVar#"]
stmOpSet = Set.fromList
  ["atomically#", "retry#", "catchRetry#", "catchSTM#", "check#"]
weakOpSet = Set.fromList
  ["mkWeak#", "mkWeakNoFinalizer#", "deRefWeak#", "finalizeWeak#", "addCFinalizerToWeak#"]
stablePtrOpSet = Set.fromList
  ["makeStablePtr#", "deRefStablePtr#", "freeStablePtr#", "makeStableName#"
  , "eqStableName#", "eqStablePtr#", "stableNameToInt#", "stablePtrToInt#"
  ]
threadOpSet = Set.fromList
  ["fork#", "forkOn#", "killThread#", "throwTo#", "yield#", "myThreadId#", "labelThread#"
  , "threadStatus#", "listThreads#", "delay#", "waitRead#", "waitWrite#"
  , "par#", "spark#", "getSpark#", "numSparks#", "getMaskingState#"
  , "setThreadAllocationCounter#", "threadLabel#"
  ]
profilingOpSet = Set.fromList
  ["getCCSOf#", "getCurrentCCS#", "clearCCS#", "closureSize#", "traceEvent#"
  , "traceMarker#", "whereFrom#"
  ]

-- | Scalar lane selected by result representation spelling.
data PrimLane
  = IntLane
  | WordLane
  | DoubleLane
  | CharLane
  | OtherLane
  deriving (Eq, Show)

-- | Lane for one result representation spelling. Narrow machine
-- spellings share their wide lane; everything else (including @addr@)
-- rides the reference lane.
laneOfRep :: String -> PrimLane
laneOfRep rep
  | rep == "int" || rep == "int8" || rep == "int16" || rep == "int32" = IntLane
  | rep == "char" = CharLane
  | rep == "word" || rep == "word8" || rep == "word16" || rep == "word32"
    || rep == "word64" || rep == "int64" = WordLane
  | rep == "double" || rep == "float" = DoubleLane
  | otherwise = OtherLane

-- | True when a representation spelling rides a primitive lane
-- (@int@\/@word@\/@double@\/@float@\/@char@ families, never the
-- reference lane): the value crosses a call boundary unboxed.
isPrimitiveRep :: String -> Bool
isPrimitiveRep rep = laneOfRep rep /= OtherLane

-- | Saturated direct-worker eligibility: positive arity, every
-- parameter representation primitive, and a primitive result
-- representation. Such workers lower to a direct static call with
-- no @Fun@\/@Pap@\/thunk allocation at the call site.
isPrimitiveWorkerCall :: [String] -> String -> Bool
isPrimitiveWorkerCall params ret =
  not (null params) && all isPrimitiveRep params && isPrimitiveRep ret

-- | Direct static worker method name for an already-escaped worker
-- base: the @$direct@ sibling the saturated primitive call site
-- invokes (see Note [Direct primitive workers] in 'MstgToJvmClass').
directWorkerNameFor :: String -> String
directWorkerNameFor base = base ++ "$direct"

-- | @Word#@ primops (unsigned semantics).
isWordOp :: String -> Bool
isWordOp name =
  Set.member name wordArithSet
    || Set.member name wordCmpSet
    || Set.member name wordConvSet
    || Set.member name narrowWordArithSet
    || Set.member name narrowWordCmpSet

-- | @Double#@\/@Float#@ primops.
isDoubleOp :: String -> Bool
isDoubleOp = (`Set.member` doubleOpSet)

-- | @Char#@ primops, represented as JVM integers.
isCharOp :: String -> Bool
isCharOp = (`Set.member` charOpSet)

-- | Tag conversion primops.
isTagOp :: String -> Bool
isTagOp name = name == "tagToEnum#" || name == "dataToTag#"
  || name == "dataToTagSmall#" || name == "dataToTagLarge#"

-- | The strict sequencing primop.
isSeqOp :: String -> Bool
isSeqOp name = name == "seq#"

-- | Exception primops lowered to JVM exception tables.
isExceptionOp :: String -> Bool
isExceptionOp name =
  name == "catch#" || name == "raise#" || name == "raiseIO#"
    || name == "raiseDivZero#" || name == "raiseOverflow#" || name == "raiseUnderflow#"

-- | Representation spellings erased to a null @State# RealWorld@ token.
isStateRep :: String -> Bool
isStateRep rep =
  rep == "State#" || rep == "RealWorld" || rep == "state" || rep == "realworld"

-- | Standard-output primops printed through @System.out@.
isStdoutOp :: String -> Bool
isStdoutOp name = name == "putStr#" || name == "printString#"

-- | @Word#@ primops requiring unsigned @Long@ JDK helpers.
isUnsignedWordOp :: String -> Bool
isUnsignedWordOp = (`Set.member` unsignedWordOpSet)

-- | The unsigned division\/remainder contract as one table:
-- @(primop, owner, helper, descriptor)@ rows. 'unsignedDivRemOps'
-- and 'unsignedDivRemCall' both read this table (the old pairing of
-- a hand-written list with a hand-written pattern match could drift
-- in either direction: a name on the list with no call, or a call
-- with no list entry, and 'checkPrimopInventories' only caught the
-- first). Signed @quotInt#@\/@remInt#@ are never rows.
unsignedDivRemTable :: [(String, String, String, String)]
unsignedDivRemTable =
  [ ("quotWord#", "java/lang/Long", "divideUnsigned", "(JJ)J")
  , ("remWord#", "java/lang/Long", "remainderUnsigned", "(JJ)J")
  , ("quotWord64#", "java/lang/Long", "divideUnsigned", "(JJ)J")
  , ("remWord64#", "java/lang/Long", "remainderUnsigned", "(JJ)J")
  ]

-- | Every primop name 'unsignedDivRemCall' resolves, in lane order.
-- Production-lane kernels (slice-1 and closure tiers alike) guard on
-- this inventory so the allowlisted surface and the emitted
-- @Long.divideUnsigned@\/@remainderUnsigned@ calls can never drift
-- apart: a name joins the inventory only when 'unsignedDivRemCall'
-- resolves it, and signed @quotInt#@\/@remInt@# are never members.
unsignedDivRemOps :: [String]
unsignedDivRemOps = [name | (name, _, _, _) <- unsignedDivRemTable]

-- | Unsigned word division\/remainder call on the 64-bit word lane:
-- @(owner, name, descriptor)@ of the @java.lang.Long@ helper, so a
-- word value with the sign bit set divides unsigned (matching native
-- @Word#@ semantics) instead of riding signed @ldiv@\/@lrem@.
unsignedDivRemCall :: String -> Maybe (String, String, String)
unsignedDivRemCall name =
  lookup name [(op, (owner, helper, desc)) | (op, owner, helper, desc) <- unsignedDivRemTable]

-- | True when 'unsignedDivRemCall' resolves the primop name.
isUnsignedDivRemOp :: String -> Bool
isUnsignedDivRemOp name = case unsignedDivRemCall name of
  Just _ -> True
  Nothing -> False

-- | @Word#@ shifts: the amount lane stays a machine integer.
isShiftWordOp :: String -> Bool
isShiftWordOp name =
  name == "uncheckedShiftL#"
    || name == "uncheckedShiftRL#"
    || name == "uncheckedShiftRA#"
    || name == "uncheckedShiftL64#"
    || name == "uncheckedShiftRL64#"
    || name == "uncheckedShiftRA64#"

-- | Narrow word left shifts whose pre-shift width mask is
-- redundant (see 'narrowWordLeftShiftOpSet').
isNarrowWordLeftShiftOp :: String -> Bool
isNarrowWordLeftShiftOp = (`Set.member` narrowWordLeftShiftOpSet)

-- ---------------------------------------------------------------------------
-- Boot-archive families
-- ---------------------------------------------------------------------------

-- | Integer arithmetic with @Int#@ semantics (narrow widths included;
-- the lane is already known to be @VInt@ from the result rep).
isIntArithOp :: String -> Bool
isIntArithOp = (`Set.member` intArithOpSet)

-- | Integer comparisons returning @Int#@ (includes narrow and @Char#@
-- comparisons, which ride the integer lane).
isIntCmpOp :: String -> Bool
isIntCmpOp = (`Set.member` intCmpOpSet)

-- | Integer shifts with an @Int#@ amount.
isIntShiftOp :: String -> Bool
isIntShiftOp = (`Set.member` intShiftOpSet)

-- | Integer conversions within\/into the integer lane.
isIntConvOp :: String -> Bool
isIntConvOp = (`Set.member` intConvOpSet)

-- | Integer bit operations (lane stays @VInt@).
isIntBitOp :: String -> Bool
isIntBitOp = (`Set.member` intBitOpSet)

-- | Word comparisons (unsigned) returning @Int#@.
isWordCmpOp :: String -> Bool
isWordCmpOp = (`Set.member` wordCmpOpSet)

-- | Word shifts (amount is a machine integer).
isWordShiftOp :: String -> Bool
isWordShiftOp = isShiftWordOp

-- | Word conversions within the word lane (identities on @VLong@).
isWordConvOp :: String -> Bool
isWordConvOp = (`Set.member` wordConvOpSet)

-- | Signed 64-bit arithmetic (same lane, signed division semantics).
isSignedWord64Op :: String -> Bool
isSignedWord64Op = (`Set.member` signedWord64OpSet)

-- | Floating comparisons returning @Int#@.
isDoubleCmpOp :: String -> Bool
isDoubleCmpOp = (`Set.member` doubleCmpOpSet)

-- | Floating conversions (lane changes handled by the caller).
isDoubleConvOp :: String -> Bool
isDoubleConvOp = (`Set.member` doubleConvOpSet)

-- | @Double#@\/@Float#@ transcendental functions via @java.lang.Math@.
isDoubleMathOp :: String -> Bool
isDoubleMathOp = (`Set.member` doubleMathOpSet)

-- | Narrowing conversions into the integer lane (identity on @VInt@).
isNarrowToIntOp :: String -> Bool
isNarrowToIntOp = (`Set.member` narrowToIntOpSet)

-- | Widening conversions into the word lane.
isNarrowToWordOp :: String -> Bool
isNarrowToWordOp = (`Set.member` narrowToWordOpSet)

-- | Address comparisons returning @Int#@ (reference comparison).
isAddrCmpOp :: String -> Bool
isAddrCmpOp = (`Set.member` addrCmpOpSet)

-- | Pointer-equality address primop (@eqAddr#@).
isEqAddrOp :: String -> Bool
isEqAddrOp = (`Set.member` addrEqOpSet)

-- | Pointer-inequality address primop (@neAddr#@).
isNeAddrOp :: String -> Bool
isNeAddrOp = (`Set.member` addrNeOpSet)

-- | Address ordering primops (@ltAddr#@\/@leAddr#@\/@gtAddr#@\/@geAddr#@).
isAddrOrdOp :: String -> Bool
isAddrOrdOp = (`Set.member` addrOrdOpSet)

-- | Byte-indexed @Char@ reads off an address (raw byte as codepoint,
-- matching native @indexCharOffAddr#@ on a @CString#@).
isIndexCharOffAddrOp :: String -> Bool
isIndexCharOffAddrOp = (`Set.member` addrOffCharOpSet)

-- | Byte-indexed @Word8#@ read off an address (@indexWord8OffAddr#@).
isIndexWord8OffAddrOp :: String -> Bool
isIndexWord8OffAddrOp = (`Set.member` addrOffByteOpSet)

-- | Diverging primops that throw like @raise#@.
isRaiseLikeOp :: String -> Bool
isRaiseLikeOp = (`Set.member` raiseLikeOpSet)

-- | Masking-state primops: apply the masked action to a null token.
isMaskOp :: String -> Bool
isMaskOp = (`Set.member` maskOpSet)

-- | Primops with an empty result list (pure sequencing): evaluate
-- arguments for effect, push a null token.
isVoidResultOp :: String -> Bool
isVoidResultOp = (`Set.member` voidResultOpSet)

-- | Liveness primops: keep the argument alive, push a null token.
isTouchOp :: String -> Bool
isTouchOp name = name == "touch#" || name == "keepAlive#"

-- | @Array#@\/@SmallArray#@\/@MutableArray#@ primops (real carrier).
isArrayOp :: String -> Bool
isArrayOp = (`Set.member` arrayOpSet)

-- | @ByteArray#@\/@MutableByteArray#@ primops (real @ByteArr@ carrier).
isByteArrayOp :: String -> Bool
isByteArrayOp = (`Set.member` byteArrayOpSet)

-- | @MutVar#@ primops (real volatile-cell carrier).
isMutVarOp :: String -> Bool
isMutVarOp = (`Set.member` mutVarOpSet)

-- | @MVar#@ primops (real cell carrier).
isMVarOp :: String -> Bool
isMVarOp = (`Set.member` mVarOpSet)

-- | @TVar#@ primops (cell carrier; STM commit is a verified stub).
isTVarOp :: String -> Bool
isTVarOp = (`Set.member` tVarOpSet)

-- | STM transaction primops (verified sequencing stubs).
isStmOp :: String -> Bool
isStmOp = (`Set.member` stmOpSet)

-- | @Weak#@ primops (verified carrier stubs).
isWeakOp :: String -> Bool
isWeakOp = (`Set.member` weakOpSet)

-- | @StablePtr#@\/@StableName#@ primops (verified handle stubs).
isStablePtrOp :: String -> Bool
isStablePtrOp = (`Set.member` stablePtrOpSet)

-- Note [In-process Weak/Stable/ByteArray primop predicates]
-- The four singleton predicates below name the exact primops the JVM
-- emitter lowers to real carriers (ghcjvm.rts StablePtrOps for stable
-- pointers, the pure-RTS HsWeak carrier for weaks, System.arraycopy
-- over ByteArr for byte-array copy), so routing never depends on
-- inline name lists at the call site.

-- | @mkWeakNoFinalizer#@ (key+value weak, explicit null finalizer).
isMkWeakNoFinalizerOp :: String -> Bool
isMkWeakNoFinalizerOp name = name == "mkWeakNoFinalizer#"

-- | @deRefWeak#@ (multi-result: @Int#@ liveness flag plus the value).
isDeRefWeakOp :: String -> Bool
isDeRefWeakOp name = name == "deRefWeak#"

-- | @makeStablePtr#@ (real @ghcjvm.rts.StablePtrOps@ carrier).
isMakeStablePtrOp :: String -> Bool
isMakeStablePtrOp name = name == "makeStablePtr#"

-- | @copyByteArray#@ (frozen source, mutable destination).
isCopyByteArrayOp :: String -> Bool
isCopyByteArrayOp name = name == "copyByteArray#"

-- | Concurrency primops (verified sequencing stubs).
isThreadOp :: String -> Bool
isThreadOp = (`Set.member` threadOpSet)

-- Note [In-process JVM concurrency primops]
-- The four singletons below name the exact primops 'MstgToJvmClass'
-- lowers to real concurrent execution: @fork#@\/@forkOn#@ spawn a
-- @bridge\/rt\/ForkRunner@ thread, @yield#@ calls
-- @java.lang.Thread.yield@, @delay#@ sleeps (microseconds clamped
-- non-negative), and @atomically#@ applies its transaction action
-- inline. The @ghcjvm.rts@ entries (@ForkOps.fork@, @Delay.delayUs@,
-- @Stm.atomically@) require a scheduler-owned @Fiber@, which bridge
-- programs do not carry (explicit Haskell stack instead), so routing
-- never depends on inline name lists at the call site.

-- | @fork#@ \/ @forkOn#@ (spawn the action concurrently).
isForkOp :: String -> Bool
isForkOp name = name == "fork#" || name == "forkOn#"

-- | @yield#@ (cooperatively reschedule).
isYieldOp :: String -> Bool
isYieldOp name = name == "yield#"

-- | @delay#@ (sleep for a number of microseconds).
isDelayOp :: String -> Bool
isDelayOp name = name == "delay#"

-- | @atomically#@ (run the STM action to commit).
isAtomicallyOp :: String -> Bool
isAtomicallyOp name = name == "atomically#"

-- | Any of the four in-process concurrency primops above.
isConcurrencyOp :: String -> Bool
isConcurrencyOp name =
  isForkOp name || isYieldOp name || isDelayOp name || isAtomicallyOp name

-- Note [In-process JVM async-thread and boxed-scalar primops]
-- @throwTo#@\/@killThread#@ deliver a pending exception to the target
-- @java.lang.Thread@ carrier (see 'MstgToJvmClass' @HsThread@):
-- interrupt wakes a sleeping target at its @delay#@ safe point, and a
-- self-target raises inline through the explicit Haskell stack.
-- @myThreadId#@ is @Thread.currentThread@ -- the same carrier @fork#@
-- returns. Boxed scalars are the @Char#@\/@Word8#@ families spelled
-- with a lifted result rep: they compute on the scalar lane and box,
-- instead of falling to the reference-lane null stub.

-- | @throwTo#@ (deliver an exception to another thread).
isThrowToOp :: String -> Bool
isThrowToOp name = name == "throwTo#"

-- | @myThreadId#@ (the current thread's identity).
isMyThreadIdOp :: String -> Bool
isMyThreadIdOp name = name == "myThreadId#"

-- | @killThread#@ (deliver @ThreadKilled@ to another thread).
isKillThreadOp :: String -> Bool
isKillThreadOp name = name == "killThread#"

-- | Any of the three async-thread primops above.
isAsyncThreadOp :: String -> Bool
isAsyncThreadOp name =
  isThrowToOp name || isMyThreadIdOp name || isKillThreadOp name

boxedWord8ArithOpSet, boxedWord8CmpOpSet, boxedWord8ConvOpSet :: Set.Set String
boxedWord8ArithOpSet = Set.fromList
  [ "plusWord8#", "subWord8#", "timesWord8#"
  , "andWord8#", "orWord8#", "xorWord8#", "notWord8#"
  ]
boxedWord8CmpOpSet = Set.fromList
  ["eqWord8#", "neWord8#", "gtWord8#", "geWord8#", "ltWord8#", "leWord8#"]
boxedWord8ConvOpSet = Set.fromList
  ["word8ToInt#", "word8ToInt8#", "word8ToWord#", "wordToWord8#", "intToWord8#"]

-- | Boxed @Char#@ primops (the @charOpSet@ family at a lifted rep).
isBoxedCharOp :: String -> Bool
isBoxedCharOp = (`Set.member` charOpSet)

-- | Boxed @Word8#@ primops (arith\/cmp\/conv families at a lifted rep).
isBoxedWord8Op :: String -> Bool
isBoxedWord8Op name =
  Set.member name boxedWord8ArithOpSet
    || Set.member name boxedWord8CmpOpSet
    || Set.member name boxedWord8ConvOpSet

-- | Boxed @Word8#@ arithmetic (result masked to 8 bits before boxing).
isBoxedWord8ArithOp :: String -> Bool
isBoxedWord8ArithOp = (`Set.member` boxedWord8ArithOpSet)

-- | Boxed @Word8#@ comparisons (unsigned decision, @0\/1@ boxed).
isBoxedWord8CmpOp :: String -> Bool
isBoxedWord8CmpOp = (`Set.member` boxedWord8CmpOpSet)

-- | Any boxed scalar primop (@Char#@ or @Word8#@ family).
isBoxedScalarOp :: String -> Bool
isBoxedScalarOp name = isBoxedCharOp name || isBoxedWord8Op name

-- | Profiling\/debugging primops (verified stubs).
isProfilingOp :: String -> Bool
isProfilingOp = (`Set.member` profilingOpSet)

-- Note [Emitter-inline primop inventories]
-- The closure-tier int-lane dispatcher carried two literal name
-- lists inline ('elem' scans at every primop site): the narrow
-- left\/arithmetic shifts and the floating comparison family. Those
-- lists are the dispatch contract, so they live here beside every
-- other classifier set: a name joins an inventory only together
-- with its lowering, and dispatch, tests, and any future tier all
-- read the same list instead of drifting copies. The narrow
-- right-logical shifts stay in 'intShiftOpSet' above; this
-- inventory holds exactly the left\/arithmetic narrow spellings
-- the dispatcher spelled out (six names), and the float inventory
-- holds exactly the eighteen @Double#@\/@Float#@ comparison
-- spellings (``##`` double plus named float\/double forms) -- the
-- integer spellings @==#@ etc. are deliberately absent.

-- | Narrow @Int8#@\/@Int16#@\/@Int32#@ left\/arithmetic shifts
-- sharing the integer shift lane (amount is a machine integer).
narrowIntShiftOps :: [String]
narrowIntShiftOps =
  [ "uncheckedShiftLInt8#", "uncheckedShiftLInt16#", "uncheckedShiftLInt32#"
  , "uncheckedShiftRAInt8#", "uncheckedShiftRAInt16#", "uncheckedShiftRAInt32#"
  ]

narrowIntShiftOpSet :: Set.Set String
narrowIntShiftOpSet = Set.fromList narrowIntShiftOps

-- | True for a narrow left\/arithmetic shift in 'narrowIntShiftOps'.
isNarrowIntShiftOp :: String -> Bool
isNarrowIntShiftOp = (`Set.member` narrowIntShiftOpSet)

-- | Floating-point comparisons returning @Int#@: the @##@ double
-- spellings plus the named @Float#@\/@Double#@ forms.
floatCmpOps :: [String]
floatCmpOps =
  [ "==##", "/=##", "<##", "<=##", ">##", ">=##"
  , "eqFloat#", "neFloat#", "gtFloat#", "geFloat#", "ltFloat#", "leFloat#"
  , "eqDouble#", "neDouble#", "gtDouble#", "geDouble#", "ltDouble#", "leDouble#"
  ]

floatCmpOpSet :: Set.Set String
floatCmpOpSet = Set.fromList floatCmpOps

-- | True for a floating comparison in 'floatCmpOps'.
isFloatCmpOp :: String -> Bool
isFloatCmpOp = (`Set.member` floatCmpOpSet)

-- Note [Strict primop frame arity]
-- The scalar lane families (int\/word\/double\/float\/char) are strict
-- in every operand: a known primop applied to the wrong number of
-- arguments has no reading, so the emitter used to fall through to a
-- verified @0@ stub and silently miscompile malformed MSTG (a
-- one-argument @+#@ printed @0@). The inventories below name exactly
-- the strict scalar primops the lane dispatchers lower with a fixed
-- operand count: binary arithmetic\/comparison\/shift\/bitwise names
-- and unary negate\/not\/popcount\/clz\/ctz\/bit-reverse\/byte-swap\/
-- conversion\/transcendental names. Variable-arity and state-carrying
-- primops (arrays, cells, @seq#@, exceptions) stay out and keep their
-- named total paths; unknown names keep the verified stub. The two
-- sets are disjoint by construction (binary minus unary), so
-- 'strictPrimopArity' is a total classifier.

-- | Unary strict scalar primops (one operand).
strictUnaryOpSet :: Set.Set String
strictUnaryOpSet = Set.unions
  [ Set.fromList
      [ "negateInt#", "negateDouble#", "negateFloat#", "negateInt64#"
      , "negateInt8#", "negateInt16#", "negateInt32#"
      , "not#", "notI#", "notWord8#", "notWord16#", "notWord32#", "not64#"
      , "notInt8#", "notInt16#", "notInt32#"
      , "chr#", "ord#" ]
  , Set.filter (`Set.member` intBitOpSet)
      (Set.fromList
        [ "notI#", "popCnt#", "popCnt8#", "popCnt16#", "popCnt32#", "popCnt64#"
        , "clz#", "clz8#", "clz16#", "clz32#", "clz64#"
        , "ctz#", "ctz8#", "ctz16#", "ctz32#", "ctz64#"
        , "bitReverse8#", "bitReverse16#", "bitReverse32#", "bitReverse64#"
        , "byteSwap#", "byteSwap16#", "byteSwap32#", "byteSwap64#" ])
  , intConvOpSet, wordConvOpSet, doubleConvOpSet
  , narrowToIntOpSet, narrowToWordOpSet, doubleMathOpSet
  ]

-- | Binary strict scalar primops (two operands).
strictBinaryOpSet :: Set.Set String
strictBinaryOpSet = Set.difference (Set.unions
  [ intCmpOpSet, intShiftOpSet, narrowIntShiftOpSet, wordCmpOpSet
  , doubleCmpOpSet, floatCmpOpSet, addrCmpOpSet, unsignedWordOpSet
  , Set.fromList
      [ "+#", "-#", "*#", "quot#", "rem#", "quotInt#", "remInt#"
      , "addIntC#", "subIntC#", "addInt64C#", "subInt64C#"
      , "plusInt8#", "subInt8#", "timesInt8#", "quotInt8#", "remInt8#"
      , "plusInt16#", "subInt16#", "timesInt16#", "quotInt16#", "remInt16#"
      , "plusInt32#", "subInt32#", "timesInt32#", "quotInt32#", "remInt32#"
      , "plusWord#", "subWord#", "mulWord#", "timesWord#", "quotWord#", "remWord#"
      , "and#", "or#", "xor#", "andI#", "orI#", "xorI#"
      , "andInt8#", "orInt8#", "xorInt8#", "andInt16#", "orInt16#", "xorInt16#"
      , "andInt32#", "orInt32#", "xorInt32#"
      , "plusWord8#", "subWord8#", "timesWord8#", "andWord8#", "orWord8#", "xorWord8#"
      , "plusWord16#", "subWord16#", "timesWord16#", "andWord16#", "orWord16#", "xorWord16#"
      , "plusWord32#", "subWord32#", "timesWord32#", "andWord32#", "orWord32#", "xorWord32#"
      , "plusWord64#", "subWord64#", "timesWord64#", "and64#", "or64#", "xor64#"
      , "plusInt64#", "subInt64#", "timesInt64#", "quotInt64#", "remInt64#"
      , "uncheckedShiftL#", "uncheckedShiftRL#", "uncheckedShiftRA#"
      , "uncheckedShiftL64#", "uncheckedShiftRL64#", "uncheckedShiftRA64#"
      , "+##", "-##", "*##", "/##", "**##", "powerFloat#", "divideFloat#" ]
  ]) strictUnaryOpSet

-- | Fixed operand count of a strict scalar primop, if it has one.
strictPrimopArity :: String -> Maybe Int
strictPrimopArity name
  | Set.member name strictUnaryOpSet = Just 1
  | Set.member name strictBinaryOpSet = Just 2
  | otherwise = Nothing

-- | True when @supplied@ matches the strict arity of @name@
-- (names without a strict arity pass, but a negative count never
-- passes: it is a corrupt frame shape, not an application).
strictPrimopArityOk :: String -> Int -> Bool
strictPrimopArityOk name supplied
  | supplied < 0 = False
  | otherwise = case strictPrimopArity name of
      Just want -> supplied == want
      Nothing -> True

-- | Fail closed when a strict scalar primop is applied to the wrong
-- number of arguments; @ctx@ names the lowering site. A negative
-- supplied count fails closed for every name, strict or unknown:
-- counts reach here from @length@ in production, so a negative is
-- a corrupt hand-built frame shape, and the unknown-name stub path
-- must not silently accept it (see Note [Fail-closed PAP frame
-- shapes] in 'JvmClosureLower').
checkStrictPrimopArity :: String -> String -> Int -> Either String ()
checkStrictPrimopArity ctx name supplied
  | supplied < 0 =
      Left (ctx ++ ": primop supplied count out of range: " ++ name
        ++ " got " ++ show supplied)
  | strictPrimopArityOk name supplied = Right ()
  | otherwise = case strictPrimopArity name of
      Just want -> Left (ctx ++ ": primop arity mismatch: " ++ name
        ++ " takes " ++ show want ++ " argument(s), got " ++ show supplied)
      Nothing -> Right ()

-- Note [W293 Primop inventory invariants]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Three inventories in this module are contracts between the
-- classifier sets and the emitter dispatch: 'unsignedDivRemOps'
-- versus 'unsignedDivRemCall', the strict unary\/binary split,
-- and the signed\/unsigned division spellings. Each held by
-- construction alone: a future edit adding a name to an inventory
-- without its lowering (or a signed spelling to the unsigned
-- list) would drift silently. 'checkPrimopInventories' re-derives
-- every invariant from the sets themselves and fails closed, so
-- the class-assembly boundary can gate on it once per class.

-- | Fail closed when a primop inventory invariant drifts: every
-- name in 'unsignedDivRemOps' resolves through
-- 'unsignedDivRemCall' exactly once, no signed
-- @quotInt#@\/@remInt#@ spelling sits in the unsigned inventory,
-- and the strict unary and binary sets are disjoint.
--
-- W296 extends the gate to the cross-set contracts the dispatchers
-- silently rely on (each re-derived from the sets themselves, so a
-- future edit that adds a name to one inventory without its
-- lowering -- or to the wrong lane family -- fails here instead of
-- miscompiling): every table row names the @java\/lang\/Long@
-- owner, the @(JJ)J@ descriptor, and the helper its @quot@\/@rem@
-- spelling promises; every unsigned div\/rem name is classified by
-- 'unsignedWordOpSet'; the @Char#@ comparisons ride
-- 'intCmpOpSet'; the boxed @Word8#@ arithmetic rides
-- 'narrowWordArithSet'; the floating comparisons never leak into
-- the integer comparison lane; and the two list-shaped inventories
-- ('narrowIntShiftOps', 'floatCmpOps') carry no duplicate entries
-- (their 'Set' views would mask a repeated name).
checkPrimopInventories :: String -> Either String ()
checkPrimopInventories ctx
  | not (null unresolved) =
      Left (ctx ++ ": unsignedDivRemOps without a call: " ++ show unresolved)
  | not (null signedLeaks) =
      Left (ctx ++ ": signed div/rem in unsigned inventory: " ++ show signedLeaks)
  | Set.size (Set.fromList unsignedDivRemOps) /= length unsignedDivRemOps =
      Left (ctx ++ ": duplicate unsignedDivRemOps entries")
  | not (Set.null overlap) =
      Left (ctx ++ ": strict unary/binary overlap: " ++ show (Set.toList overlap))
  | not (null badRows) =
      Left (ctx ++ ": unsignedDivRemTable row mistargeted: " ++ show badRows)
  | not (null unclassified) =
      Left (ctx ++ ": unsigned div/rem outside unsignedWordOpSet: " ++ show unclassified)
  | not (null charLeaks) =
      Left (ctx ++ ": char comparisons outside intCmpOpSet: " ++ show charLeaks)
  | not (null boxedLeaks) =
      Left (ctx ++ ": boxed Word8 arithmetic outside narrowWordArithSet: " ++ show boxedLeaks)
  | not (null floatLeaks) =
      Left (ctx ++ ": float comparisons inside intCmpOpSet: " ++ show floatLeaks)
  | Set.size (Set.fromList narrowIntShiftOps) /= length narrowIntShiftOps =
      Left (ctx ++ ": duplicate narrowIntShiftOps entries")
  | Set.size (Set.fromList floatCmpOps) /= length floatCmpOps =
      Left (ctx ++ ": duplicate floatCmpOps entries")
  | otherwise = Right ()
  where
    unresolved = [n | n <- unsignedDivRemOps, not (isUnsignedDivRemOp n)]
    signedLeaks =
      [ n | n <- unsignedDivRemOps
          , n `elem` ["quotInt#", "remInt#", "quotInt64#", "remInt64#"] ]
    overlap = Set.intersection strictUnaryOpSet strictBinaryOpSet
    badRows =
      [ row | row@(op, owner, helper, desc) <- unsignedDivRemTable
            , owner /= "java/lang/Long" || desc /= "(JJ)J"
              || (take 4 op == "quot" && helper /= "divideUnsigned")
              || (take 3 op == "rem" && helper /= "remainderUnsigned")
              || unsignedDivRemCall op /= Just (owner, helper, desc) ]
    unclassified = [n | n <- unsignedDivRemOps, not (Set.member n unsignedWordOpSet)]
    charLeaks =
      [ n | n <- ["eqChar#", "neChar#", "gtChar#", "geChar#", "ltChar#", "leChar#"]
          , not (Set.member n intCmpOpSet) ]
    boxedLeaks =
      [ n | n <- Set.toList boxedWord8ArithOpSet, not (Set.member n narrowWordArithSet) ]
    floatLeaks = [n | n <- floatCmpOps, Set.member n intCmpOpSet]
