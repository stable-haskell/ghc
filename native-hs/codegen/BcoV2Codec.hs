-- SPDX-License-Identifier: Apache-2.0
-- | Canonical BCOv2 artifact codec.
--
-- Wire format for @lode\/GIP-modernizing-ghc-bytecode-and-interpreter.md@
-- (sections 3.1, 3.2): magic, format version, required feature mask,
-- semantic machine profile, primop and RTS interface versions, and a
-- section directory, followed by canonical deterministic section bytes.
--
-- Canonical means: explicit integer widths, big-endian byte order,
-- ascending field order, no padding, zero reserved bits, and pool and
-- descriptor references as bounded indices. Encoded artifacts contain
-- no heap addresses, 'StablePtr' values, native function addresses,
-- JVM references, mutable inline-cache contents, or runtime CAF state;
-- those belong to a per-load realization.
--
-- Hashing reuses the OS cryptographic library through
-- 'MstgCasHasher' ('sha256'); this module never hand-rolls SHA-256.
module BcoV2Codec
  ( bcov2Magic
  , bcov2Major
  , bcov2Minor
  , primopAbiVersion
  , rtsAbiVersion
  , featWide64
  , featForeign
  , featSwitch
  , featDebug
  , featRecGroup
  , knownFeatures
  , featureMaskFor
  , encodeBcoV2
  , decodeBcoV2
  , checkSectionExtents
  , sha256BcoV2
    -- * B3 fused framing (See Note [B3 BcoV2 HostVm Perf])
  , utf8BuilderB3
  , utf8B3
  , putTextB3
  , featureMaskB3
  , encodeBcoV2B3
  ) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Bits ((.&.), (.|.), complement, shiftL, shiftR)
import Data.Int (Int16, Int32)
import Data.Word (Word8, Word16, Word32, Word64)
import MstgCasHasher (sha256)

import BcoV2Ast

-- ---------------------------------------------------------------------------
-- Header constants (GIP 3.1)

-- | Artifact magic: @BCOV2\\0\\x01\\0@.
bcov2Magic :: BS.ByteString
bcov2Magic = BS.pack [0x42, 0x43, 0x4F, 0x56, 0x32, 0x00, 0x01, 0x00]

-- | Format major version.
bcov2Major :: Word16
bcov2Major = 2

-- | Format minor version.
bcov2Minor :: Word16
bcov2Minor = 0

-- | Primop interface version: the @(family, op, width, version)@
-- vocabulary this artifact may reference.
primopAbiVersion :: Word32
primopAbiVersion = 1

-- | RTS interface version: the activation, liveness, and native
-- boundary services this artifact expects.
rtsAbiVersion :: Word32
rtsAbiVersion = 1

-- | Feature bit: at least one 'W64' function is present.
featWide64 :: Word32
featWide64 = 0x01

-- | Feature bit: at least one 'ForeignCall' site is present.
featForeign :: Word32
featForeign = 0x02

-- | Feature bit: at least one 'Switch' site is present.
featSwitch :: Word32
featSwitch = 0x04

-- | Feature bit: source\/breakpoint metadata is present.
featDebug :: Word32
featDebug = 0x08

-- | Feature bit: at least one recursive closure group is present.
featRecGroup :: Word32
featRecGroup = 0x10

-- | Every feature bit the decoder accepts.
knownFeatures :: Word32
knownFeatures = featWide64 .|. featForeign .|. featSwitch .|. featDebug .|. featRecGroup

-- | Required feature set of a module, derived from its contents.
featureMaskFor :: BcoV2Module -> Word32
featureMaskFor m =
  (if any ((== W64) . funWidth) (modFuns m) then featWide64 else 0)
    .|. (if any (not . null . funForeignSites) (modFuns m) then featForeign else 0)
    .|. (if any (not . null . funSwitches) (modFuns m) then featSwitch else 0)
    .|. (if null (modDebug m) then 0 else featDebug)
    .|. (if any (not . null . funRecGroups) (modFuns m) then featRecGroup else 0)

-- ---------------------------------------------------------------------------
-- Section tags (GIP 3.1)

-- | Section directory tags, in canonical directory order.
secFuncs, secConsts, secImports, secExports, secDebug, secLive :: Word16
secFuncs = 1
secConsts = 2
secImports = 3
secExports = 4
secDebug = 5
secLive = 6

-- ---------------------------------------------------------------------------
-- Opcode allocation (GIP 3.3: allocation is an implementation deliverable)

-- | One-byte opcodes. 'opBrZ' and 'opBrNZ' are the two members of the
-- @BR_COND@ family; the test over the scalar register selects the
-- member, keeping every instruction to a single fixed-width word.
opMovW, opConstW, opMovR, opConstR :: Word8
opMovW = 0x01
opConstW = 0x02
opMovR = 0x03
opConstR = 0x04
opLoadEnvW, opLoadEnvR, opAllocCon, opLoadFieldW :: Word8
opLoadEnvW = 0x05
opLoadEnvR = 0x06
opAllocCon = 0x07
opLoadFieldW = 0x08
opLoadFieldR, opTag, opAllocFun, opAllocThunk :: Word8
opLoadFieldR = 0x09
opTag = 0x0A
opAllocFun = 0x0B
opAllocThunk = 0x0C
opAllocRecGroup, opPrim, opJmp, opBrZ :: Word8
opAllocRecGroup = 0x0D
opPrim = 0x0E
opJmp = 0x0F
opBrZ = 0x10
opBrNZ, opSwitch, opEnter, opCallKnown :: Word8
opBrNZ = 0x11
opSwitch = 0x12
opEnter = 0x13
opCallKnown = 0x14
opApply, opTailCallKnown, opTailApply, opReturn :: Word8
opApply = 0x15
opTailCallKnown = 0x16
opTailApply = 0x17
opReturn = 0x18
opForeignCall, opPoll, opBreak :: Word8
opForeignCall = 0x19
opPoll = 0x1A
opBreak = 0x1B

-- ---------------------------------------------------------------------------
-- Encoding primitives

putU8 :: Word8 -> BB.Builder
putU8 = BB.word8

putU16 :: Word16 -> BB.Builder
putU16 = BB.word16BE

putU32 :: Word32 -> BB.Builder
putU32 = BB.word32BE

putU64 :: Word64 -> BB.Builder
putU64 = BB.word64BE

putS32 :: Int -> BB.Builder
putS32 d = putU32 (fromIntegral (fromIntegral d :: Int32))

putS24 :: Int -> BB.Builder
putS24 d = BB.word8 hi <> BB.word16BE lo
  where
    u = fromIntegral d .&. 0xFFFFFF :: Word32
    hi = fromIntegral (u `shiftR` 16) :: Word8
    lo = fromIntegral (u .&. 0xFFFF) :: Word16

putS48 :: Int -> BB.Builder
putS48 d = putU16 hi <> putU32 lo
  where
    u = fromIntegral d .&. 0xFFFFFFFFFFFF :: Word64
    hi = fromIntegral (u `shiftR` 32) :: Word16
    lo = fromIntegral (u .&. 0xFFFFFFFF) :: Word32

putU24 :: Word32 -> BB.Builder
putU24 v = BB.word8 hi <> BB.word16BE lo
  where
    hi = fromIntegral (v `shiftR` 16) :: Word8
    lo = fromIntegral (v .&. 0xFFFF) :: Word16

putU48 :: Word64 -> BB.Builder
putU48 v = putU16 hi <> putU32 lo
  where
    hi = fromIntegral (v `shiftR` 32) :: Word16
    lo = fromIntegral (v .&. 0xFFFFFFFF) :: Word32

putLenBytes :: BS.ByteString -> BB.Builder
putLenBytes bs = putU32 (fromIntegral (BS.length bs)) <> BB.byteString bs

putText :: String -> BB.Builder
putText s = putLenBytes (utf8 s)

-- | Minimal UTF-8 encoding (ASCII-safe; producer identities are
-- symbolic names, rendered here without loss).
utf8 :: String -> BS.ByteString
utf8 = BS.pack . concatMap enc
  where
    enc c =
      let o = fromEnum c
       in if o < 0x80
            then [fromIntegral o]
            else
              if o < 0x800
                then [fromIntegral (0xC0 .|. (o `shiftR` 6)), fromIntegral (0x80 .|. (o .&. 0x3F))]
                else
                  if o < 0x10000
                    then
                      [ fromIntegral (0xE0 .|. (o `shiftR` 12))
                      , fromIntegral (0x80 .|. ((o `shiftR` 6) .&. 0x3F))
                      , fromIntegral (0x80 .|. (o .&. 0x3F))
                      ]
                    else
                      [ fromIntegral (0xF0 .|. (o `shiftR` 18))
                      , fromIntegral (0x80 .|. ((o `shiftR` 12) .&. 0x3F))
                      , fromIntegral (0x80 .|. ((o `shiftR` 6) .&. 0x3F))
                      , fromIntegral (0x80 .|. (o .&. 0x3F))
                      ]

putArity :: ArityInfo -> BB.Builder
putArity a = putU32 (fromIntegral (appArity a)) <> putU32 (fromIntegral (scalarPayloadCount a)) <> putU32 (fromIntegral (refPayloadCount a))

putRefClass :: RefClass -> BB.Builder
putRefClass RefLifted = putU8 0
putRefClass RefUnlifted = putU8 1

putScalarRep :: ScalarRep -> BB.Builder
putScalarRep rep = case rep of
  SVoid -> putU8 0
  SInt -> putU8 1
  SInt8 -> putU8 2
  SInt16 -> putU8 3
  SInt32 -> putU8 4
  SInt64 -> putU8 5
  SWord -> putU8 6
  SWord8 -> putU8 7
  SWord16 -> putU8 8
  SWord32 -> putU8 9
  SWord64 -> putU8 10
  SAddr k -> putU8 11 <> putU8 (addrCode k)
  SFloat -> putU8 12
  SDouble -> putU8 13
  SChar -> putU8 14

addrCode :: AddrKind -> Word8
addrCode AddrStatic = 0
addrCode AddrPinned = 1
addrCode AddrBorrowed = 2
addrCode AddrHandle = 3

putResultComp :: ResultComp -> BB.Builder
putResultComp (ResCompW rep) = putU8 0 <> putScalarRep rep
putResultComp (ResCompR cls) = putU8 1 <> putRefClass cls

putResultShape :: ResultShape -> BB.Builder
putResultShape s = putU32 (fromIntegral (length comps)) <> mconcat (map putResultComp comps)
  where
    comps = resultComps s

putEnvLayout :: EnvLayout -> BB.Builder
putEnvLayout e =
  putU32 (fromIntegral (length (envScalars e)))
    <> mconcat (map putScalarRep (envScalars e))
    <> putU32 (fromIntegral (length (envRefs e)))
    <> mconcat (map putRefClass (envRefs e))

putOperand :: Operand -> BB.Builder
putOperand (OpW r) = putU8 0 <> putU16 (regW r)
putOperand (OpR r) = putU8 1 <> putU16 (regR r)
putOperand OpVoid = putU8 2
putOperand (OpPool i) = putU8 3 <> putU32 i

putResultSlot :: ResultSlot -> BB.Builder
putResultSlot (ResW r) = putU8 0 <> putU16 (regW r)
putResultSlot (ResR r) = putU8 1 <> putU16 (regR r)

putOperands :: [Operand] -> BB.Builder
putOperands ops = putU32 (fromIntegral (length ops)) <> mconcat (map putOperand ops)

putResultSlots :: [ResultSlot] -> BB.Builder
putResultSlots slots = putU32 (fromIntegral (length slots)) <> mconcat (map putResultSlot slots)

putPrimFamily :: PrimFamily -> BB.Builder
putPrimFamily fam = case fam of
  PInt -> putU8 0
  PWord -> putU8 1
  PNarrow -> putU8 2
  PDouble -> putU8 3
  PFloat -> putU8 4
  PChar -> putU8 5
  PQuotRem -> putU8 6
  PPopCnt -> putU8 7
  PClz -> putU8 8
  PCtz -> putU8 9
  PByteArray -> putU8 10
  PMutVar -> putU8 11
  PRaise -> putU8 12
  PCatch -> putU8 13
  POther name -> putU8 14 <> putText name

putPrimDesc :: PrimDesc -> BB.Builder
putPrimDesc p = putPrimFamily (primFamily p) <> putText (primOp p) <> putScalarRep (primWidth p) <> putU32 (primVersion p)

putPrimSite :: PrimSite -> BB.Builder
putPrimSite s = putPrimDesc (psPrim s) <> putOperands (psIns s) <> putResultSlots (psOuts s)

putFunRef :: FunRef -> BB.Builder
putFunRef (LocalFun g) = putU8 0 <> putU32 g
putFunRef (ImportFun x) = putU8 1 <> putU32 x

putCallTarget :: CallTarget -> BB.Builder
putCallTarget (KnownTarget f) = putU8 0 <> putFunRef f
putCallTarget (UnknownTarget r) = putU8 1 <> putU16 (regR r)

putCallSite :: CallSite -> BB.Builder
putCallSite s =
  putCallTarget (csTarget s)
    <> putOperands (csArgs s)
    <> putResultSlots (csResults s)
    <> putArity (csArity s)
    <> putResultShape (csShape s)

putForeignSafety :: ForeignSafety -> BB.Builder
putForeignSafety ForeignSafe = putU8 0
putForeignSafety ForeignUnsafe = putU8 1
putForeignSafety ForeignInterruptible = putU8 2

putForeignArg :: ForeignArg -> BB.Builder
putForeignArg (FArgW rep) = putU8 0 <> putScalarRep rep
putForeignArg (FArgR cls) = putU8 1 <> putRefClass cls
putForeignArg (FArgAddr k) = putU8 2 <> putU8 (addrCode k)

putForeignDesc :: ForeignDesc -> BB.Builder
putForeignDesc d =
  putText (forName d)
    <> putText (forConv d)
    <> putForeignSafety (forSafety d)
    <> putU32 (fromIntegral (length (forArgs d)))
    <> mconcat (map putForeignArg (forArgs d))
    <> putResultShape (ResultShape (forResults d))

putForeignSite :: ForeignSite -> BB.Builder
putForeignSite s = putForeignDesc (fsDesc s) <> putOperands (fsArgs s) <> putResultSlots (fsResults s)

putFieldRep :: FieldRep -> BB.Builder
putFieldRep (FW rep) = putU8 0 <> putScalarRep rep
putFieldRep (FR cls) = putU8 1 <> putRefClass cls

putConDesc :: ConDesc -> BB.Builder
putConDesc d =
  putText (conType d)
    <> putText (conName d)
    <> putU32 (conTag d)
    <> putU32 (fromIntegral (length (conFields d)))
    <> mconcat (map putFieldRep (conFields d))

putConSite :: ConSite -> BB.Builder
putConSite s = putConDesc (csCon s) <> putU16 (regR (csDst s)) <> putOperands (csConArgs s)

putUpdateMode :: UpdateMode -> BB.Builder
putUpdateMode Reentrant = putU8 0
putUpdateMode Updatable = putU8 1
putUpdateMode SingleEntry = putU8 2

putClosureDesc :: ClosureDesc -> BB.Builder
putClosureDesc d =
  putFunRef (cloEntry d)
    <> putEnvLayout (cloEnv d)
    <> putArity (cloArity d)
    <> putUpdateMode (cloUpdate d)

putClosureSite :: ClosureSite -> BB.Builder
putClosureSite s = putClosureDesc (clsDesc s) <> putU16 (regR (clsDst s)) <> putOperands (clsEnvArgs s)

putRecGroup :: RecGroupSite -> BB.Builder
putRecGroup g = putU32 (fromIntegral (length (rgMembers g))) <> mconcat (map putClosureSite (rgMembers g))

putSwitchSite :: SwitchSite -> BB.Builder
putSwitchSite s =
  putU16 (regW (swScrut s))
    <> putU32 (fromIntegral (length (swAlts s)))
    <> mconcat [putU64 disc <> putS32 tgt | (disc, tgt) <- swAlts s]
    <> case swDefault s of
      Nothing -> putU8 0
      Just tgt -> putU8 1 <> putS32 tgt

putReturnSite :: ReturnSite -> BB.Builder
putReturnSite s = putOperands (retArgs s)

-- ---------------------------------------------------------------------------
-- Instruction encoding (GIP 3.2)

-- | 32-bit ABC word: opcode:8, A:8, B:8, C:8.
putAbc32 :: Word8 -> Word8 -> Word8 -> Word8 -> BB.Builder
putAbc32 op a b c = putU8 op <> putU8 a <> putU8 b <> putU8 c

-- | 32-bit ABx word: opcode:8, A:8, Bx:16.
putAbx32 :: Word8 -> Word8 -> Word16 -> BB.Builder
putAbx32 op a bx = putU8 op <> putU8 a <> putU16 bx

-- | 32-bit Ax word: opcode:8, Ax:24.
putAx32 :: Word8 -> BB.Builder -> BB.Builder
putAx32 op ax = putU8 op <> ax

-- | 64-bit ABC word: opcode:8, reserved:8, A:16, B:16, C:16.
putAbc64 :: Word8 -> Word16 -> Word16 -> Word16 -> BB.Builder
putAbc64 op a b c = putU8 op <> putU8 0 <> putU16 a <> putU16 b <> putU16 c

-- | 64-bit ABx word: opcode:8, reserved:8, A:16, Bx:32.
putAbx64 :: Word8 -> Word16 -> Word32 -> BB.Builder
putAbx64 op a bx = putU8 op <> putU8 0 <> putU16 a <> putU32 bx

-- | 64-bit Ax word: opcode:8, reserved:8, Ax:48.
putAx64 :: Word8 -> BB.Builder -> BB.Builder
putAx64 op ax = putU8 op <> putU8 0 <> ax

-- | Encode one instruction in the function's declared width. Unused ABC
-- lanes are zero (GIP 3.2 rule 3: reserved bits must be zero).
putInstr :: InstrWidth -> Instr -> BB.Builder
putInstr W32 i = case i of
  MovW a b -> putAbc32 opMovW (r8 a) (r8 b) 0
  ConstW a p -> putAbx32 opConstW (r8 a) (fromIntegral p)
  MovR a b -> putAbc32 opMovR (q8 a) (q8 b) 0
  ConstR a p -> putAbx32 opConstR (q8 a) (fromIntegral p)
  LoadEnvW a e -> putAbx32 opLoadEnvW (r8 a) e
  LoadEnvR a e -> putAbx32 opLoadEnvR (q8 a) e
  AllocCon s -> putAx32 opAllocCon (putU24 s)
  LoadFieldW a b f -> putAbc32 opLoadFieldW (r8 a) (q8 b) (fromIntegral f)
  LoadFieldR a b f -> putAbc32 opLoadFieldR (q8 a) (q8 b) (fromIntegral f)
  Tag a b -> putAbc32 opTag (r8 a) (q8 b) 0
  AllocFun s -> putAx32 opAllocFun (putU24 s)
  AllocThunk s -> putAx32 opAllocThunk (putU24 s)
  AllocRecGroup s -> putAx32 opAllocRecGroup (putU24 s)
  Prim s -> putAx32 opPrim (putU24 s)
  Jmp d -> putAx32 opJmp (putS24 d)
  BrCond CondZero a d -> putAbx32 opBrZ (r8 a) (fromIntegral (fromIntegral d :: Int16))
  BrCond CondNonZero a d -> putAbx32 opBrNZ (r8 a) (fromIntegral (fromIntegral d :: Int16))
  Switch s -> putAx32 opSwitch (putU24 s)
  Enter a -> putAbc32 opEnter (q8 a) 0 0
  CallKnown s -> putAx32 opCallKnown (putU24 s)
  Apply s -> putAx32 opApply (putU24 s)
  TailCallKnown s -> putAx32 opTailCallKnown (putU24 s)
  TailApply s -> putAx32 opTailApply (putU24 s)
  Return s -> putAx32 opReturn (putU24 s)
  ForeignCall s -> putAx32 opForeignCall (putU24 s)
  Poll -> putAbc32 opPoll 0 0 0
  Break -> putAbc32 opBreak 0 0 0
  where
    r8 = fromIntegral . regW :: RegW -> Word8
    q8 = fromIntegral . regR :: RegR -> Word8
putInstr W64 i = case i of
  MovW a b -> putAbc64 opMovW (regW a) (regW b) 0
  ConstW a p -> putAbx64 opConstW (regW a) p
  MovR a b -> putAbc64 opMovR (regR a) (regR b) 0
  ConstR a p -> putAbx64 opConstR (regR a) p
  LoadEnvW a e -> putAbx64 opLoadEnvW (regW a) (fromIntegral e)
  LoadEnvR a e -> putAbx64 opLoadEnvR (regR a) (fromIntegral e)
  AllocCon s -> putAx64 opAllocCon (putU48 (fromIntegral s))
  LoadFieldW a b f -> putAbc64 opLoadFieldW (regW a) (regR b) f
  LoadFieldR a b f -> putAbc64 opLoadFieldR (regR a) (regR b) f
  Tag a b -> putAbc64 opTag (regW a) (regR b) 0
  AllocFun s -> putAx64 opAllocFun (putU48 (fromIntegral s))
  AllocThunk s -> putAx64 opAllocThunk (putU48 (fromIntegral s))
  AllocRecGroup s -> putAx64 opAllocRecGroup (putU48 (fromIntegral s))
  Prim s -> putAx64 opPrim (putU48 (fromIntegral s))
  Jmp d -> putAx64 opJmp (putS48 d)
  BrCond CondZero a d -> putAbx64 opBrZ (regW a) (fromIntegral (fromIntegral d :: Int32))
  BrCond CondNonZero a d -> putAbx64 opBrNZ (regW a) (fromIntegral (fromIntegral d :: Int32))
  Switch s -> putAx64 opSwitch (putU48 (fromIntegral s))
  Enter a -> putAbc64 opEnter (regR a) 0 0
  CallKnown s -> putAx64 opCallKnown (putU48 (fromIntegral s))
  Apply s -> putAx64 opApply (putU48 (fromIntegral s))
  TailCallKnown s -> putAx64 opTailCallKnown (putU48 (fromIntegral s))
  TailApply s -> putAx64 opTailApply (putU48 (fromIntegral s))
  Return s -> putAx64 opReturn (putU48 (fromIntegral s))
  ForeignCall s -> putAx64 opForeignCall (putU48 (fromIntegral s))
  Poll -> putAbc64 opPoll 0 0 0
  Break -> putAbc64 opBreak 0 0 0

widthCode :: InstrWidth -> Word8
widthCode W32 = 0
widthCode W64 = 1

putWidth :: InstrWidth -> BB.Builder
putWidth = putU8 . widthCode

putTable :: (a -> BB.Builder) -> [a] -> BB.Builder
putTable put xs = putU32 (fromIntegral (length xs)) <> mconcat (map put xs)

-- | Encode one function: identity, width, arity, result shape,
-- environment, code, then per-function descriptor tables.
putFun :: BcoV2Fun -> BB.Builder
putFun f =
  putText (funName f)
    <> putWidth (funWidth f)
    <> putArity (funArity f)
    <> putResultShape (funResult f)
    <> putEnvLayout (funEnv f)
    <> putU32 (fromIntegral (length (funCode f)))
    <> mconcat (map (putInstr (funWidth f)) (funCode f))
    <> putTable putPrimSite (funPrimSites f)
    <> putTable putCallSite (funCallSites f)
    <> putTable putForeignSite (funForeignSites f)
    <> putTable putConSite (funConSites f)
    <> putTable putClosureSite (funClosureSites f)
    <> putTable putRecGroup (funRecGroups f)
    <> putTable putSwitchSite (funSwitches f)
    <> putTable putReturnSite (funReturns f)

putConst :: BcoV2Const -> BB.Builder
putConst (CWord rep w) = putU8 0 <> putScalarRep rep <> putU64 w
putConst (CBytes bs) = putU8 1 <> putLenBytes bs
putConst (CText s) = putU8 2 <> putText s

putImport :: BcoV2Import -> BB.Builder
putImport i = putText (impUnit i) <> putText (impModule i) <> putText (impName i) <> putArity (impArity i)

putExport :: BcoV2Export -> BB.Builder
putExport e = putText (expName e) <> putU32 (expFun e)

putSpan :: SourceSpan -> BB.Builder
putSpan s = putText (spanFile s) <> putU32 (spanLine s) <> putU32 (spanCol s)

putBreakInfo :: BreakInfo -> BB.Builder
putBreakInfo b = putText (breakOcc b) <> putSpan (breakSpan b)

putDebugEntry :: (Int, BreakInfo) -> BB.Builder
putDebugEntry (pc, b) = putS32 pc <> putBreakInfo b

putDebugFun :: (Word32, [(Int, BreakInfo)]) -> BB.Builder
putDebugFun (fi, entries) = putU32 fi <> putTable putDebugEntry entries

putLiveFun :: (Word32, LiveRefMap) -> BB.Builder
putLiveFun (fi, lm) =
  putU32 fi <> putU32 (fromIntegral (length entries)) <> mconcat (map putEntry entries)
  where
    entries = liveEntries lm
    putEntry (pc, rs) =
      putS32 pc <> putU32 (fromIntegral (length rs)) <> mconcat (map (putU16 . regR) rs)

putProfile :: MachineProfile -> BB.Builder
putProfile p = putU16 (fromIntegral (mpWordBits p)) <> putText (mpName p)

-- | Canonical section payloads in directory order. The function section
-- opens with the module unit and name, so section order alone
-- determines every symbolic identity.
sectionPayloads :: BcoV2Module -> [(Word16, BB.Builder)]
sectionPayloads m =
  [ (secFuncs, putText (modUnit m) <> putText (modModule m) <> putTable putFun (modFuns m))
  , (secConsts, putTable putConst (poolEntries (modConsts m)))
  , (secImports, putTable putImport (modImports m))
  , (secExports, putTable putExport (modExports m))
  , (secDebug, putTable putDebugFun (modDebug m))
  , (secLive, putTable putLiveFun (modLive m))
  ]

-- | Total section prefix offsets: @take n (scanl (+) base lens)@ keeps
-- one directory offset per section, where the old partial init/scanl
-- table was undefined on @[]@ (INV-QUAL-004). Identical to the old
-- shape on every non-empty input, since @scanl@ emits exactly one
-- leading @base@.
prefixOffsets :: Int -> [Int] -> [Int]
prefixOffsets base lens = take (length lens) (scanl (+) base lens)

-- | Encode a module to its canonical artifact bytes. The caller
-- establishes @validateModule m == []@; out-of-range fields of an
-- invalid module truncate instead of failing.
encodeBcoV2 :: BcoV2Module -> BS.ByteString
encodeBcoV2 m = BL.toStrict (BB.toLazyByteString (header <> mconcat (map (BB.byteString . snd) built)))
  where
    secs = sectionPayloads m
    built = map (\(tag, b) -> (tag, BL.toStrict (BB.toLazyByteString b))) secs
    -- Header size: magic(8) + versions(2+2) + features(4) + profile +
    -- primop ABI(4) + RTS ABI(4) + section count(4) + six 10-byte
    -- directory entries (tag:16, offset:32, length:32).
    base = 8 + 2 + 2 + 4 + profileLen + 4 + 4 + 4 + 6 * 10
    profileLen = 2 + 4 + BS.length (utf8 (mpName (modProfile m)))
    offsets = prefixOffsets base (map (BS.length . snd) built)
    header =
      BB.byteString bcov2Magic
        <> putU16 bcov2Major
        <> putU16 bcov2Minor
        <> putU32 (featureMaskFor m)
        <> putProfile (modProfile m)
        <> putU32 primopAbiVersion
        <> putU32 rtsAbiVersion
        <> putU32 (fromIntegral (length built))
        <> mconcat [putU16 tag <> putU32 (fromIntegral off) <> putU32 (fromIntegral payLen) | ((tag, _), off, payLen) <- zip3 built offsets (map (BS.length . snd) built)]

-- ---------------------------------------------------------------------------
-- Decoding cursor

-- | Strict decode cursor: the full input plus a byte offset.
data Cursor = Cursor BS.ByteString Int
  deriving (Eq, Show)

cursorOff :: Cursor -> Int
cursorOff (Cursor _ off) = off

need :: Int -> Cursor -> Either String Cursor
need n c@(Cursor bs off)
  | off + n <= BS.length bs = Right c
  | otherwise = Left ("truncated artifact at offset " ++ show off)

getU8 :: Cursor -> Either String (Word8, Cursor)
getU8 c = do
  _ <- need 1 c
  let Cursor bs off = c
  Right (BS.index bs off, Cursor bs (off + 1))

getU16 :: Cursor -> Either String (Word16, Cursor)
getU16 c = do
  _ <- need 2 c
  let Cursor bs off = c
      v = (fromIntegral (BS.index bs off) `shiftL` 8) .|. fromIntegral (BS.index bs (off + 1)) :: Word16
  Right (v, Cursor bs (off + 2))

getU32 :: Cursor -> Either String (Word32, Cursor)
getU32 c = do
  _ <- need 4 c
  let Cursor bs off = c
      w i = fromIntegral (BS.index bs (off + i)) :: Word32
      v = (w 0 `shiftL` 24) .|. (w 1 `shiftL` 16) .|. (w 2 `shiftL` 8) .|. w 3
  Right (v, Cursor bs (off + 4))

getU64 :: Cursor -> Either String (Word64, Cursor)
getU64 c = do
  _ <- need 8 c
  let Cursor bs off = c
      w i = fromIntegral (BS.index bs (off + i)) :: Word64
      v =
        (w 0 `shiftL` 56) .|. (w 1 `shiftL` 48) .|. (w 2 `shiftL` 40) .|. (w 3 `shiftL` 32)
          .|. (w 4 `shiftL` 24)
          .|. (w 5 `shiftL` 16)
          .|. (w 6 `shiftL` 8)
          .|. w 7
  Right (v, Cursor bs (off + 8))

getBytes :: Int -> Cursor -> Either String (BS.ByteString, Cursor)
getBytes n c = do
  _ <- need n c
  let Cursor bs off = c
  Right (BS.take n (BS.drop off bs), Cursor bs (off + n))

getS32 :: Cursor -> Either String (Int, Cursor)
getS32 c = do
  (w, c1) <- getU32 c
  Right (fromIntegral (fromIntegral w :: Int32), c1)

getS24 :: Cursor -> Either String (Int, Cursor)
getS24 c = do
  (bs, c1) <- getBytes 3 c
  let v = (fromIntegral (BS.index bs 0) `shiftL` 16) .|. (fromIntegral (BS.index bs 1) `shiftL` 8) .|. fromIntegral (BS.index bs 2) :: Word32
  Right (if v .&. 0x800000 /= 0 then fromIntegral v - 2 ^ (24 :: Int) else fromIntegral v, c1)

getS48 :: Cursor -> Either String (Int, Cursor)
getS48 c = do
  (bs, c1) <- getBytes 6 c
  let w i = fromIntegral (BS.index bs i) :: Word64
      v = (w 0 `shiftL` 40) .|. (w 1 `shiftL` 32) .|. (w 2 `shiftL` 24) .|. (w 3 `shiftL` 16) .|. (w 4 `shiftL` 8) .|. w 5
      top = 2 ^ (48 :: Int) :: Integer
      vi = fromIntegral v :: Integer
  Right (fromIntegral (if vi >= top `div` 2 then vi - top else vi) :: Int, c1)

getU24 :: Cursor -> Either String (Word32, Cursor)
getU24 c = do
  (bs, c1) <- getBytes 3 c
  let v = (fromIntegral (BS.index bs 0) `shiftL` 16) .|. (fromIntegral (BS.index bs 1) `shiftL` 8) .|. fromIntegral (BS.index bs 2) :: Word32
  Right (v, c1)

getU48 :: Cursor -> Either String (Word64, Cursor)
getU48 c = do
  (bs, c1) <- getBytes 6 c
  let w i = fromIntegral (BS.index bs i) :: Word64
  Right ((w 0 `shiftL` 40) .|. (w 1 `shiftL` 32) .|. (w 2 `shiftL` 24) .|. (w 3 `shiftL` 16) .|. (w 4 `shiftL` 8) .|. w 5, c1)

-- | Allocation bound for count-prefixed tables (GIP 3.5: verification
-- is bounded in memory and time).
maxTableCount :: Word32
maxTableCount = 2 ^ (20 :: Int)

getCount :: String -> Cursor -> Either String (Int, Cursor)
getCount what c = do
  (n, c1) <- getU32 c
  if n > maxTableCount
    then Left (what ++ " count exceeds bound: " ++ show n)
    else Right (fromIntegral n, c1)

getMany :: String -> (Cursor -> Either String (a, Cursor)) -> Cursor -> Either String ([a], Cursor)
getMany what get c = do
  (n, c1) <- getCount what c
  go n c1 []
  where
    go 0 cur acc = Right (reverse acc, cur)
    go k cur acc = do
      (x, cur1) <- get cur
      go (k - 1) cur1 (x : acc)

-- | Length-bounded text with strict UTF-8 validation.
maxTextLen :: Word32
maxTextLen = 2 ^ (24 :: Int)

getText :: Cursor -> Either String (String, Cursor)
getText c = do
  (n, c1) <- getU32 c
  if n > maxTextLen
    then Left ("text length exceeds bound: " ++ show n)
    else do
      (bs, c2) <- getBytes (fromIntegral n) c1
      s <- decodeUtf8 bs
      Right (s, c2)

-- | Strict UTF-8 decoder: rejects overlong forms, surrogates, and
-- code points above U+10FFFF.
decodeUtf8 :: BS.ByteString -> Either String String
decodeUtf8 bs = go (BS.unpack bs)
  where
    go [] = Right []
    go (b : rest)
      | b < 0x80 = (toEnum (fromIntegral b) :) <$> go rest
      | b < 0xC2 = Left "invalid UTF-8 lead byte"
      | b < 0xE0 = two b rest 0x80 0x7FF
      | b < 0xF0 = three b rest
      | b < 0xF5 = four b rest
      | otherwise = Left "invalid UTF-8 lead byte"
    cont x
      | x .&. 0xC0 == 0x80 = Right (x .&. 0x3F)
      | otherwise = Left "invalid UTF-8 continuation byte"
    two b rest lo hi = case rest of
      (c1 : rest1) -> do
        q1 <- cont c1
        let v = (fromIntegral (b .&. 0x1F) `shiftL` 6) .|. fromIntegral q1 :: Int
        if v < lo || v > hi
          then Left "invalid UTF-8 sequence"
          else (toEnum v :) <$> go rest1
      [] -> Left "truncated UTF-8 sequence"
    three b rest = case rest of
      (c1 : c2 : rest1) -> do
        q1 <- cont c1
        q2 <- cont c2
        let v = (fromIntegral (b .&. 0x0F) `shiftL` 12) .|. (fromIntegral q1 `shiftL` 6) .|. fromIntegral q2 :: Int
        if v < 0x800 || v > 0xFFFF || (v >= 0xD800 && v <= 0xDFFF)
          then Left "invalid UTF-8 sequence"
          else (toEnum v :) <$> go rest1
      _ -> Left "truncated UTF-8 sequence"
    four b rest = case rest of
      (c1 : c2 : c3 : rest1) -> do
        q1 <- cont c1
        q2 <- cont c2
        q3 <- cont c3
        let v = (fromIntegral (b .&. 0x07) `shiftL` 18) .|. (fromIntegral q1 `shiftL` 12) .|. (fromIntegral q2 `shiftL` 6) .|. fromIntegral q3 :: Int
        if v < 0x10000 || v > 0x10FFFF
          then Left "invalid UTF-8 sequence"
          else (toEnum v :) <$> go rest1
      _ -> Left "truncated UTF-8 sequence"

-- ---------------------------------------------------------------------------
-- Instruction decoding (GIP 3.2, 3.5)

-- | Decode one instruction word. Opcode validity, reserved-bit zeros,
-- and unused-lane zeros are enforced here; table indices, register
-- fits, and branch targets are enforced by the function and module
-- passes ('validateModule').
getInstr :: InstrWidth -> Cursor -> Either String (Instr, Cursor)
getInstr W32 c = do
  (op, c1) <- getU8 c
  case op of
    _ | op == opMovW -> abc3 c1 (\a b z -> checkZero "MovW" z 0 >> Right (MovW (RegW a) (RegW b)))
      | op == opMovR -> abc3 c1 (\a b z -> checkZero "MovR" z 0 >> Right (MovR (RegR a) (RegR b)))
      | op == opLoadFieldW -> abc3 c1 (\a b f -> Right (LoadFieldW (RegW a) (RegR b) f))
      | op == opLoadFieldR -> abc3 c1 (\a b f -> Right (LoadFieldR (RegR a) (RegR b) f))
      | op == opTag -> abc3 c1 (\a b z -> checkZero "Tag" z 0 >> Right (Tag (RegW a) (RegR b)))
      | op == opEnter -> abc3 c1 (\a b z -> checkZero "Enter/B" b 0 >> checkZero "Enter/C" z 0 >> Right (Enter (RegR a)))
      | op == opPoll -> abc3 c1 (\a b z -> checkZero "Poll/A" a 0 >> checkZero "Poll/B" b 0 >> checkZero "Poll/C" z 0 >> Right Poll)
      | op == opBreak -> abc3 c1 (\a b z -> checkZero "Break/A" a 0 >> checkZero "Break/B" b 0 >> checkZero "Break/C" z 0 >> Right Break)
      | op == opConstW -> abx2 c1 (\a bx -> Right (ConstW (RegW a) (fromIntegral bx)))
      | op == opConstR -> abx2 c1 (\a bx -> Right (ConstR (RegR a) (fromIntegral bx)))
      | op == opLoadEnvW -> abx2 c1 (\a bx -> Right (LoadEnvW (RegW a) bx))
      | op == opLoadEnvR -> abx2 c1 (\a bx -> Right (LoadEnvR (RegR a) bx))
      | op == opBrZ -> abx2 c1 (\a bx -> Right (BrCond CondZero (RegW a) (fromIntegral (fromIntegral bx :: Int16))))
      | op == opBrNZ -> abx2 c1 (\a bx -> Right (BrCond CondNonZero (RegW a) (fromIntegral (fromIntegral bx :: Int16))))
      | op == opAllocCon -> axU c1 (Right . AllocCon)
      | op == opAllocFun -> axU c1 (Right . AllocFun)
      | op == opAllocThunk -> axU c1 (Right . AllocThunk)
      | op == opAllocRecGroup -> axU c1 (Right . AllocRecGroup)
      | op == opPrim -> axU c1 (Right . Prim)
      | op == opJmp -> axS24 c1 (Right . Jmp)
      | op == opSwitch -> axU c1 (Right . Switch)
      | op == opCallKnown -> axU c1 (Right . CallKnown)
      | op == opApply -> axU c1 (Right . Apply)
      | op == opTailCallKnown -> axU c1 (Right . TailCallKnown)
      | op == opTailApply -> axU c1 (Right . TailApply)
      | op == opReturn -> axU c1 (Right . Return)
      | op == opForeignCall -> axU c1 (Right . ForeignCall)
      | otherwise -> Left ("unknown opcode: " ++ show op)
  where
    abc3 :: Cursor -> (Word16 -> Word16 -> Word16 -> Either String Instr) -> Either String (Instr, Cursor)
    abc3 cur k = do
      (a, cur1) <- getU8 cur
      (b, cur2) <- getU8 cur1
      (z, cur3) <- getU8 cur2
      x <- k (fromIntegral a) (fromIntegral b) (fromIntegral z)
      Right (x, cur3)
    abx2 :: Cursor -> (Word16 -> Word16 -> Either String Instr) -> Either String (Instr, Cursor)
    abx2 cur k = do
      (a, cur1) <- getU8 cur
      (bx, cur2) <- getU16 cur1
      x <- k (fromIntegral a) bx
      Right (x, cur2)
    axU cur k = do
      (ax, cur1) <- getU24 cur
      x <- k ax
      Right (x, cur1)
    axS24 cur k = do
      (d, cur1) <- getS24 cur
      x <- k d
      Right (x, cur1)
getInstr W64 c = do
  (op, c1) <- getU8 c
  (res, c2) <- getU8 c1
  _ <- checkZero "reserved" res 0
  case op of
    _ | op == opMovW -> abc3 c2 (\a b z -> checkZero "MovW" z 0 >> Right (MovW (RegW a) (RegW b)))
      | op == opMovR -> abc3 c2 (\a b z -> checkZero "MovR" z 0 >> Right (MovR (RegR a) (RegR b)))
      | op == opLoadFieldW -> abc3 c2 (\a b f -> Right (LoadFieldW (RegW a) (RegR b) f))
      | op == opLoadFieldR -> abc3 c2 (\a b f -> Right (LoadFieldR (RegR a) (RegR b) f))
      | op == opTag -> abc3 c2 (\a b z -> checkZero "Tag" z 0 >> Right (Tag (RegW a) (RegR b)))
      | op == opEnter -> abc3 c2 (\a b z -> checkZero "Enter/B" b 0 >> checkZero "Enter/C" z 0 >> Right (Enter (RegR a)))
      | op == opPoll -> abc3 c2 (\a b z -> checkZero "Poll/A" a 0 >> checkZero "Poll/B" b 0 >> checkZero "Poll/C" z 0 >> Right Poll)
      | op == opBreak -> abc3 c2 (\a b z -> checkZero "Break/A" a 0 >> checkZero "Break/B" b 0 >> checkZero "Break/C" z 0 >> Right Break)
      | op == opConstW -> abx2 c2 (\a bx -> Right (ConstW (RegW a) bx))
      | op == opConstR -> abx2 c2 (\a bx -> Right (ConstR (RegR a) bx))
      | op == opLoadEnvW -> abx2 c2 (\a bx -> Right (LoadEnvW (RegW a) (fromIntegral bx)))
      | op == opLoadEnvR -> abx2 c2 (\a bx -> Right (LoadEnvR (RegR a) (fromIntegral bx)))
      | op == opBrZ -> abx2 c2 (\a bx -> Right (BrCond CondZero (RegW a) (fromIntegral (fromIntegral bx :: Int32))))
      | op == opBrNZ -> abx2 c2 (\a bx -> Right (BrCond CondNonZero (RegW a) (fromIntegral (fromIntegral bx :: Int32))))
      | op == opAllocCon -> axU c2 (Right . AllocCon . fromIntegral)
      | op == opAllocFun -> axU c2 (Right . AllocFun . fromIntegral)
      | op == opAllocThunk -> axU c2 (Right . AllocThunk . fromIntegral)
      | op == opAllocRecGroup -> axU c2 (Right . AllocRecGroup . fromIntegral)
      | op == opPrim -> axU c2 (Right . Prim . fromIntegral)
      | op == opJmp -> axS48 c2 (Right . Jmp)
      | op == opSwitch -> axU c2 (Right . Switch . fromIntegral)
      | op == opCallKnown -> axU c2 (Right . CallKnown . fromIntegral)
      | op == opApply -> axU c2 (Right . Apply . fromIntegral)
      | op == opTailCallKnown -> axU c2 (Right . TailCallKnown . fromIntegral)
      | op == opTailApply -> axU c2 (Right . TailApply . fromIntegral)
      | op == opReturn -> axU c2 (Right . Return . fromIntegral)
      | op == opForeignCall -> axU c2 (Right . ForeignCall . fromIntegral)
      | otherwise -> Left ("unknown opcode: " ++ show op)
  where
    abc3 cur k = do
      (a, cur1) <- getU16 cur
      (b, cur2) <- getU16 cur1
      (z, cur3) <- getU16 cur2
      x <- k a b z
      Right (x, cur3)
    abx2 cur k = do
      (a, cur1) <- getU16 cur
      (bx, cur2) <- getU32 cur1
      x <- k a bx
      Right (x, cur2)
    axU cur k = do
      (ax, cur1) <- getU48 cur
      x <- k ax
      Right (x, cur1)
    axS48 cur k = do
      (d, cur1) <- getS48 cur
      x <- k d
      Right (x, cur1)

-- | A field that must read zero carries no information; nonzero is a
-- malformed artifact, never a wider value.
checkZero :: (Eq a, Show a) => String -> a -> a -> Either String ()
checkZero what got want
  | got == want = Right ()
  | otherwise = Left (what ++ " lane must be zero, got " ++ show got)

-- ---------------------------------------------------------------------------
-- Section body decoding

getArity :: Cursor -> Either String (ArityInfo, Cursor)
getArity c = do
  (app, c1) <- getU32 c
  (s, c2) <- getU32 c1
  (r, c3) <- getU32 c2
  case mkArityInfo (fromIntegral app) (fromIntegral s) (fromIntegral r) of
    Left err -> Left ("arity: " ++ err)
    Right a -> Right (a, c3)

getRefClass :: Cursor -> Either String (RefClass, Cursor)
getRefClass c = do
  (v, c1) <- getU8 c
  case v of
    0 -> Right (RefLifted, c1)
    1 -> Right (RefUnlifted, c1)
    _ -> Left ("unknown reference class: " ++ show v)

getAddrKind :: Cursor -> Either String (AddrKind, Cursor)
getAddrKind c = do
  (v, c1) <- getU8 c
  case v of
    0 -> Right (AddrStatic, c1)
    1 -> Right (AddrPinned, c1)
    2 -> Right (AddrBorrowed, c1)
    3 -> Right (AddrHandle, c1)
    _ -> Left ("unknown address kind: " ++ show v)

getScalarRep :: Cursor -> Either String (ScalarRep, Cursor)
getScalarRep c = do
  (v, c1) <- getU8 c
  case v of
    0 -> Right (SVoid, c1)
    1 -> Right (SInt, c1)
    2 -> Right (SInt8, c1)
    3 -> Right (SInt16, c1)
    4 -> Right (SInt32, c1)
    5 -> Right (SInt64, c1)
    6 -> Right (SWord, c1)
    7 -> Right (SWord8, c1)
    8 -> Right (SWord16, c1)
    9 -> Right (SWord32, c1)
    10 -> Right (SWord64, c1)
    11 -> do
      (k, c2) <- getAddrKind c1
      Right (SAddr k, c2)
    12 -> Right (SFloat, c1)
    13 -> Right (SDouble, c1)
    14 -> Right (SChar, c1)
    _ -> Left ("unknown scalar representation: " ++ show v)

getResultComp :: Cursor -> Either String (ResultComp, Cursor)
getResultComp c = do
  (v, c1) <- getU8 c
  case v of
    0 -> do
      (rep, c2) <- getScalarRep c1
      Right (ResCompW rep, c2)
    1 -> do
      (cls, c2) <- getRefClass c1
      Right (ResCompR cls, c2)
    _ -> Left ("unknown result component: " ++ show v)

getResultShape :: Cursor -> Either String (ResultShape, Cursor)
getResultShape c = do
  (comps, c1) <- getMany "result shape" getResultComp c
  Right (ResultShape comps, c1)

getEnvLayout :: Cursor -> Either String (EnvLayout, Cursor)
getEnvLayout c = do
  (ss, c1) <- getMany "environment scalars" getScalarRep c
  (rs, c2) <- getMany "environment references" getRefClass c1
  Right (EnvLayout ss rs, c2)

getOperand :: Cursor -> Either String (Operand, Cursor)
getOperand c = do
  (v, c1) <- getU8 c
  case v of
    0 -> do
      (r, c2) <- getU16 c1
      Right (OpW (RegW r), c2)
    1 -> do
      (r, c2) <- getU16 c1
      Right (OpR (RegR r), c2)
    2 -> Right (OpVoid, c1)
    3 -> do
      (i, c2) <- getU32 c1
      Right (OpPool i, c2)
    _ -> Left ("unknown operand: " ++ show v)

getResultSlot :: Cursor -> Either String (ResultSlot, Cursor)
getResultSlot c = do
  (v, c1) <- getU8 c
  case v of
    0 -> do
      (r, c2) <- getU16 c1
      Right (ResW (RegW r), c2)
    1 -> do
      (r, c2) <- getU16 c1
      Right (ResR (RegR r), c2)
    _ -> Left ("unknown result slot: " ++ show v)

getPrimFamily :: Cursor -> Either String (PrimFamily, Cursor)
getPrimFamily c = do
  (v, c1) <- getU8 c
  case v of
    0 -> Right (PInt, c1)
    1 -> Right (PWord, c1)
    2 -> Right (PNarrow, c1)
    3 -> Right (PDouble, c1)
    4 -> Right (PFloat, c1)
    5 -> Right (PChar, c1)
    6 -> Right (PQuotRem, c1)
    7 -> Right (PPopCnt, c1)
    8 -> Right (PClz, c1)
    9 -> Right (PCtz, c1)
    10 -> Right (PByteArray, c1)
    11 -> Right (PMutVar, c1)
    12 -> Right (PRaise, c1)
    13 -> Right (PCatch, c1)
    14 -> do
      (name, c2) <- getText c1
      Right (POther name, c2)
    _ -> Left ("unknown primitive family: " ++ show v)

getPrimDesc :: Cursor -> Either String (PrimDesc, Cursor)
getPrimDesc c = do
  (fam, c1) <- getPrimFamily c
  (op, c2) <- getText c1
  (rep, c3) <- getScalarRep c2
  (ver, c4) <- getU32 c3
  Right (PrimDesc fam op rep ver, c4)

getPrimSite :: Cursor -> Either String (PrimSite, Cursor)
getPrimSite c = do
  (p, c1) <- getPrimDesc c
  (ins, c2) <- getMany "prim inputs" getOperand c1
  (outs, c3) <- getMany "prim outputs" getResultSlot c2
  Right (PrimSite p ins outs, c3)

getFunRef :: Cursor -> Either String (FunRef, Cursor)
getFunRef c = do
  (v, c1) <- getU8 c
  case v of
    0 -> do
      (g, c2) <- getU32 c1
      Right (LocalFun g, c2)
    1 -> do
      (x, c2) <- getU32 c1
      Right (ImportFun x, c2)
    _ -> Left ("unknown function reference: " ++ show v)

getCallTarget :: Cursor -> Either String (CallTarget, Cursor)
getCallTarget c = do
  (v, c1) <- getU8 c
  case v of
    0 -> do
      (f, c2) <- getFunRef c1
      Right (KnownTarget f, c2)
    1 -> do
      (r, c2) <- getU16 c1
      Right (UnknownTarget (RegR r), c2)
    _ -> Left ("unknown call target: " ++ show v)

getCallSite :: Cursor -> Either String (CallSite, Cursor)
getCallSite c = do
  (t, c1) <- getCallTarget c
  (args, c2) <- getMany "call arguments" getOperand c1
  (rets, c3) <- getMany "call results" getResultSlot c2
  (arity, c4) <- getArity c3
  (shape, c5) <- getResultShape c4
  Right (CallSite t args rets arity shape, c5)

getForeignSafety :: Cursor -> Either String (ForeignSafety, Cursor)
getForeignSafety c = do
  (v, c1) <- getU8 c
  case v of
    0 -> Right (ForeignSafe, c1)
    1 -> Right (ForeignUnsafe, c1)
    2 -> Right (ForeignInterruptible, c1)
    _ -> Left ("unknown foreign safety: " ++ show v)

getForeignArg :: Cursor -> Either String (ForeignArg, Cursor)
getForeignArg c = do
  (v, c1) <- getU8 c
  case v of
    0 -> do
      (rep, c2) <- getScalarRep c1
      Right (FArgW rep, c2)
    1 -> do
      (cls, c2) <- getRefClass c1
      Right (FArgR cls, c2)
    2 -> do
      (k, c2) <- getAddrKind c1
      Right (FArgAddr k, c2)
    _ -> Left ("unknown foreign argument: " ++ show v)

getForeignDesc :: Cursor -> Either String (ForeignDesc, Cursor)
getForeignDesc c = do
  (name, c1) <- getText c
  (conv, c2) <- getText c1
  (safety, c3) <- getForeignSafety c2
  (args, c4) <- getMany "foreign arguments" getForeignArg c3
  (shape, c5) <- getResultShape c4
  Right (ForeignDesc name conv safety args (resultComps shape), c5)

getForeignSite :: Cursor -> Either String (ForeignSite, Cursor)
getForeignSite c = do
  (d, c1) <- getForeignDesc c
  (args, c2) <- getMany "foreign inputs" getOperand c1
  (rets, c3) <- getMany "foreign results" getResultSlot c2
  Right (ForeignSite d args rets, c3)

getFieldRep :: Cursor -> Either String (FieldRep, Cursor)
getFieldRep c = do
  (v, c1) <- getU8 c
  case v of
    0 -> do
      (rep, c2) <- getScalarRep c1
      Right (FW rep, c2)
    1 -> do
      (cls, c2) <- getRefClass c1
      Right (FR cls, c2)
    _ -> Left ("unknown field representation: " ++ show v)

getConDesc :: Cursor -> Either String (ConDesc, Cursor)
getConDesc c = do
  (ty, c1) <- getText c
  (name, c2) <- getText c1
  (tag, c3) <- getU32 c2
  (fields, c4) <- getMany "constructor fields" getFieldRep c3
  Right (ConDesc ty name tag fields, c4)

getConSite :: Cursor -> Either String (ConSite, Cursor)
getConSite c = do
  (d, c1) <- getConDesc c
  (dst, c2) <- getU16 c1
  (args, c3) <- getMany "constructor arguments" getOperand c2
  Right (ConSite d (RegR dst) args, c3)

getUpdateMode :: Cursor -> Either String (UpdateMode, Cursor)
getUpdateMode c = do
  (v, c1) <- getU8 c
  case v of
    0 -> Right (Reentrant, c1)
    1 -> Right (Updatable, c1)
    2 -> Right (SingleEntry, c1)
    _ -> Left ("unknown update mode: " ++ show v)

getClosureDesc :: Cursor -> Either String (ClosureDesc, Cursor)
getClosureDesc c = do
  (entry, c1) <- getFunRef c
  (env, c2) <- getEnvLayout c1
  (arity, c3) <- getArity c2
  (upd, c4) <- getUpdateMode c3
  Right (ClosureDesc entry env arity upd, c4)

getClosureSite :: Cursor -> Either String (ClosureSite, Cursor)
getClosureSite c = do
  (d, c1) <- getClosureDesc c
  (dst, c2) <- getU16 c1
  (args, c3) <- getMany "closure environment" getOperand c2
  Right (ClosureSite d (RegR dst) args, c3)

getRecGroup :: Cursor -> Either String (RecGroupSite, Cursor)
getRecGroup c = do
  (members, c1) <- getMany "recursive group" getClosureSite c
  Right (RecGroupSite members, c1)

getSwitchSite :: Cursor -> Either String (SwitchSite, Cursor)
getSwitchSite c = do
  (scrut, c1) <- getU16 c
  (n, c2) <- getCount "switch alternatives" c1
  (alts, c3) <- goSwitch n c2 []
  (hasDef, c4) <- getU8 c3
  (def, c5) <- case hasDef of
    0 -> Right (Nothing, c4)
    1 -> do
      (tgt, c5) <- getS32 c4
      Right (Just tgt, c5)
    _ -> Left ("unknown switch default flag: " ++ show hasDef)
  Right (SwitchSite (RegW scrut) (reverse alts) def, c5)
  where
    goSwitch 0 cur acc = Right (acc, cur)
    goSwitch k cur acc = do
      (disc, cur1) <- getU64 cur
      (tgt, cur2) <- getS32 cur1
      goSwitch (k - 1) cur2 ((disc, tgt) : acc)

getReturnSite :: Cursor -> Either String (ReturnSite, Cursor)
getReturnSite c = do
  (args, c1) <- getMany "return arguments" getOperand c
  Right (ReturnSite args, c1)

getWidth :: Cursor -> Either String (InstrWidth, Cursor)
getWidth c = do
  (v, c1) <- getU8 c
  case v of
    0 -> Right (W32, c1)
    1 -> Right (W64, c1)
    _ -> Left ("unknown instruction width: " ++ show v)

-- | Function code length bound in instructions (GIP 3.5).
maxCodeLen :: Word32
maxCodeLen = 2 ^ (24 :: Int)

getFun :: Cursor -> Either String (BcoV2Fun, Cursor)
getFun c = do
  (name, c1) <- getText c
  (width, c2) <- getWidth c1
  (arity, c3) <- getArity c2
  (shape, c4) <- getResultShape c3
  (env, c5) <- getEnvLayout c4
  (nCode, c6) <- getU32 c5
  _ <- if nCode > maxCodeLen then Left ("code length exceeds bound: " ++ show nCode) else Right ()
  (code, c7) <- goCode width (fromIntegral nCode :: Int) c6 []
  (prims, c8) <- getMany "prim sites" getPrimSite c7
  (calls, c9) <- getMany "call sites" getCallSite c8
  (foreigns, c10) <- getMany "foreign sites" getForeignSite c9
  (cons, c11) <- getMany "constructor sites" getConSite c10
  (closures, c12) <- getMany "closure sites" getClosureSite c11
  (groups, c13) <- getMany "recursive groups" getRecGroup c12
  (switches, c14) <- getMany "switch sites" getSwitchSite c13
  (rets, c15) <- getMany "return sites" getReturnSite c14
  Right (BcoV2Fun name width arity shape env (reverse code) prims calls foreigns cons closures groups switches rets, c15)
  where
    goCode :: InstrWidth -> Int -> Cursor -> [Instr] -> Either String ([Instr], Cursor)
    goCode _ 0 cur acc = Right (acc, cur)
    goCode w k cur acc = do
      (i, cur1) <- getInstr w cur
      goCode w (k - 1) cur1 (i : acc)

getConst :: Cursor -> Either String (BcoV2Const, Cursor)
getConst c = do
  (v, c1) <- getU8 c
  case v of
    0 -> do
      (rep, c2) <- getScalarRep c1
      (w, c3) <- getU64 c2
      Right (CWord rep w, c3)
    1 -> do
      (n, c2) <- getU32 c1
      if n > maxTextLen
        then Left ("constant bytes length exceeds bound: " ++ show n)
        else do
          (bs, c3) <- getBytes (fromIntegral n) c2
          Right (CBytes bs, c3)
    2 -> do
      (s, c2) <- getText c1
      Right (CText s, c2)
    _ -> Left ("unknown constant: " ++ show v)

getImport :: Cursor -> Either String (BcoV2Import, Cursor)
getImport c = do
  (unit, c1) <- getText c
  (modName, c2) <- getText c1
  (name, c3) <- getText c2
  (arity, c4) <- getArity c3
  Right (BcoV2Import unit modName name arity, c4)

getExport :: Cursor -> Either String (BcoV2Export, Cursor)
getExport c = do
  (name, c1) <- getText c
  (f, c2) <- getU32 c1
  Right (BcoV2Export name f, c2)

getSpan :: Cursor -> Either String (SourceSpan, Cursor)
getSpan c = do
  (file, c1) <- getText c
  (line, c2) <- getU32 c1
  (col, c3) <- getU32 c2
  Right (SourceSpan file line col, c3)

getBreakInfo :: Cursor -> Either String (BreakInfo, Cursor)
getBreakInfo c = do
  (occ, c1) <- getText c
  (sp, c2) <- getSpan c1
  Right (BreakInfo occ sp, c2)

getDebugEntry :: Cursor -> Either String ((Int, BreakInfo), Cursor)
getDebugEntry c = do
  (pc, c1) <- getS32 c
  (b, c2) <- getBreakInfo c1
  Right ((pc, b), c2)

getDebugFun :: Cursor -> Either String ((Word32, [(Int, BreakInfo)]), Cursor)
getDebugFun c = do
  (fi, c1) <- getU32 c
  (entries, c2) <- getMany "debug entries" getDebugEntry c1
  Right ((fi, entries), c2)

getLiveEntry :: Cursor -> Either String ((Int, [RegR]), Cursor)
getLiveEntry c = do
  (pc, c1) <- getS32 c
  (n, c2) <- getCount "live references" c1
  (rs, c3) <- goLive n c2 []
  Right ((pc, reverse rs), c3)
  where
    goLive 0 cur acc = Right (acc, cur)
    goLive k cur acc = do
      (r, cur1) <- getU16 cur
      goLive (k - 1) cur1 (RegR r : acc)

getLiveFun :: Cursor -> Either String ((Word32, LiveRefMap), Cursor)
getLiveFun c = do
  (fi, c1) <- getU32 c
  (n, c2) <- getCount "liveness entries" c1
  (entries, c3) <- goLive n c2 []
  -- Wire order is preserved exactly; canonical order is the producer's
  -- obligation via 'liveRefMap', so the round trip is order-faithful.
  Right ((fi, LiveRefMap (reverse entries)), c3)
  where
    goLive 0 cur acc = Right (acc, cur)
    goLive k cur acc = do
      (e, cur1) <- getLiveEntry cur
      goLive (k - 1) cur1 (e : acc)

getProfile :: Cursor -> Either String (MachineProfile, Cursor)
getProfile c = do
  (bits, c1) <- getU16 c
  (name, c2) <- getText c1
  if bits == 32 || bits == 64
    then Right (MachineProfile name (fromIntegral bits), c2)
    else Left ("machine profile word bits must be 32 or 64, got " ++ show bits)

-- ---------------------------------------------------------------------------
-- Top-level decode (GIP 3.1, 3.5)

-- | Total section-extent check: every entry must lie inside @total@,
-- entries must be ordered and non-overlapping, and the final entry
-- must end exactly at @total@. An empty directory fails closed with
-- a 'Left' instead of throwing on an empty-list projection.
checkSectionExtents :: Int -> [(Word16, Int, Int)] -> Either String ()
checkSectionExtents total dirs = do
  _ <- mapM_ (checkDir total) dirs
  let offs = [off | (_, off, _) <- dirs]
      ends = [off + len | (_, off, len) <- dirs]
  _ <- if and (zipWith (<=) offs (drop 1 offs)) then Right () else Left "sections out of order"
  _ <- if and (zipWith (<=) ends (drop 1 offs)) then Right () else Left "overlapping sections"
  case reverse ends of
    [] -> Left "section directory is empty"
    (e : _) ->
      if e == total
        then Right ()
        else Left "trailing bytes after last section"
  where
    checkDir lim (_, off, len)
      | off < 0 || len < 0 = Left "negative section bound"
      | off + len > lim = Left "section out of bounds"
      | otherwise = Right ()

-- | Decode a canonical artifact. Every header version, feature bit,
-- section bound, opcode, padding, and reserved field is verified, and
-- the assembled module passes 'validateModule'; any violation is a
-- 'Left'. For a valid module @m@,
-- @decodeBcoV2 (encodeBcoV2 m) == Right m@.
decodeBcoV2 :: BS.ByteString -> Either String BcoV2Module
decodeBcoV2 bs = do
  let total = BS.length bs
      c0 = Cursor bs 0
  (magic, c1) <- getBytes 8 c0
  _ <- if magic == bcov2Magic then Right () else Left "bad magic"
  (major, c2) <- getU16 c1
  (minor, c3) <- getU16 c2
  _ <- if major == bcov2Major && minor == bcov2Minor
         then Right ()
         else Left ("unsupported format version: " ++ show major ++ "." ++ show minor)
  (features, c4) <- getU32 c3
  _ <- if features .&. complement knownFeatures == 0
         then Right ()
         else Left ("unknown feature bits: " ++ show features)
  (profile, c5) <- getProfile c4
  (primAbi, c6) <- getU32 c5
  _ <- if primAbi == primopAbiVersion then Right () else Left ("unsupported primop ABI: " ++ show primAbi)
  (rtsAbi, c7) <- getU32 c6
  _ <- if rtsAbi == rtsAbiVersion then Right () else Left ("unsupported RTS ABI: " ++ show rtsAbi)
  (nSecs, c8) <- getU32 c7
  _ <- if nSecs == 6 then Right () else Left ("section count must be 6, got " ++ show nSecs)
  (dirs, c9) <- goDirs (fromIntegral nSecs :: Int) c8 []
  _ <- if map (\(t, _, _) -> t) dirs == [secFuncs, secConsts, secImports, secExports, secDebug, secLive]
         then Right ()
         else Left "section directory must list tags 1-6 in order"
  _ <- checkDirs total dirs
  _ <- if cursorOff c9 == headOff dirs then Right () else Left "directory size mismatch"
  funcs <- parseSection dirs secFuncs getFuncsBody
  consts <- parseSection dirs secConsts (getMany "constants" getConst)
  imports <- parseSection dirs secImports (getMany "imports" getImport)
  exports <- parseSection dirs secExports (getMany "exports" getExport)
  debug <- parseSection dirs secDebug (getMany "debug" getDebugFun)
  live <- parseSection dirs secLive (getMany "liveness" getLiveFun)
  let (unit, modName, funs) = funcs
      m = BcoV2Module unit modName profile funs (ConstPool consts) imports exports debug live
  case validateModule m of
    [] -> Right m
    errs -> Left (unlines errs)
  where
    goDirs :: Int -> Cursor -> [(Word16, Int, Int)] -> Either String ([(Word16, Int, Int)], Cursor)
    goDirs 0 cur acc = Right (reverse acc, cur)
    goDirs k cur acc = do
      (t, cur1) <- getU16 cur
      (off, cur2) <- getU32 cur1
      (len, cur3) <- getU32 cur2
      goDirs (k - 1) cur3 ((t, fromIntegral off, fromIntegral len) : acc)
    headOff ((_, off, _) : _) = off
    headOff [] = 0
    checkDirs total dirs = checkSectionExtents total dirs
    parseSection dirs tag get = case lookupDir tag dirs of
      Nothing -> Left ("missing section: " ++ show tag)
      Just (off, len) -> do
        (x, cEnd) <- get (Cursor bs off)
        if cursorOff cEnd == off + len
          then Right x
          else Left ("section " ++ show tag ++ " has trailing bytes")
    lookupDir tag dirs = case [s | s@(t, _, _) <- dirs, t == tag] of
      ((_, off, len) : _) -> Just (off, len)
      [] -> Nothing

-- | Function-section body: module unit, module name, then functions.
getFuncsBody :: Cursor -> Either String ((String, String, [BcoV2Fun]), Cursor)
getFuncsBody c = do
  (unit, c1) <- getText c
  (modName, c2) <- getText c1
  (funs, c3) <- getMany "functions" getFun c2
  Right ((unit, modName, funs), c3)

-- | Content hash of the canonical bytes, via the OS cryptographic
-- library ('MstgCasHasher.sha256'). No hand-rolled SHA-256 anywhere.
sha256BcoV2 :: BcoV2Module -> BS.ByteString
sha256BcoV2 = sha256 . encodeBcoV2

-- Note [B3 BcoV2 HostVm Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The BCOv2/HostVm slice walks (register census, pool/site indexing,
-- artifact framing, linking, dataflow verification, interpreter
-- root/heap scans, class-pool parsing, cabal condition evaluation,
-- and the ARM64 assembler) threaded growing seen-lists tested with
-- 'elem', deduped with 'nub', or re-scanned per element, rebuilt
-- strict bytes per section, and concatenated subtrees with '(++)':
-- quadratic in the instruction, site, export, pool-entry, and
-- declaration counts. The B3 entry points keep every order, encoding,
-- and refusal byte-identical while running fused single-pass
-- traversals: strict 'Set'/'Map'/'IntMap' membership replaces the
-- seen-list scans, difference-list accumulators replace the '(++)'
-- spines, and 'Builder' framing replaces repeated strict
-- concatenation, so the whole slice runs in O(N log N)
-- (See Note [B3 BcoV2 HostVm Perf]).
--
-- This module contributes the framing side: 'utf8' rebuilds the
-- string through an intermediate @[Word8]@ list ('concatMap' plus
-- 'pack', two traversals with per-character allocation);
-- 'featureMaskFor' walks the function and debug tables five times;
-- and 'encodeBcoV2' materializes every section to strict bytes, then
-- re-wraps and re-concatenates them. 'utf8BuilderB3' frames UTF-8 in
-- a single 'Builder' pass, 'featureMaskB3' classifies the module in
-- one fused fold, and 'encodeBcoV2B3' derives section extents from
-- lazy lengths and emits the artifact in a single fused 'Builder',
-- so no section is ever rebuilt. All three are byte-identical to
-- the legacy paths.

-- | UTF-8 framing in a single fused 'Builder' pass: identical bytes
-- to 'utf8' with no intermediate list
-- (See Note [B3 BcoV2 HostVm Perf]).
utf8BuilderB3 :: String -> BB.Builder
utf8BuilderB3 = foldr (<>) mempty . map encB3
  where
    encB3 c =
      let o = fromEnum c
       in if o < 0x80
            then BB.word8 (fromIntegral o)
            else
              if o < 0x800
                then
                  BB.word8 (fromIntegral (0xC0 .|. (o `shiftR` 6)))
                    <> BB.word8 (fromIntegral (0x80 .|. (o .&. 0x3F)))
                else
                  if o < 0x10000
                    then
                      BB.word8 (fromIntegral (0xE0 .|. (o `shiftR` 12)))
                        <> BB.word8 (fromIntegral (0x80 .|. ((o `shiftR` 6) .&. 0x3F)))
                        <> BB.word8 (fromIntegral (0x80 .|. (o .&. 0x3F)))
                    else
                      BB.word8 (fromIntegral (0xF0 .|. (o `shiftR` 18)))
                        <> BB.word8 (fromIntegral (0x80 .|. ((o `shiftR` 12) .&. 0x3F)))
                        <> BB.word8 (fromIntegral (0x80 .|. ((o `shiftR` 6) .&. 0x3F)))
                        <> BB.word8 (fromIntegral (0x80 .|. (o .&. 0x3F)))

-- | Strict UTF-8 bytes via the fused single-pass framing; equal to
-- 'utf8' on every input (See Note [B3 BcoV2 HostVm Perf]).
utf8B3 :: String -> BS.ByteString
utf8B3 = BL.toStrict . BB.toLazyByteString . utf8BuilderB3

-- | Length-prefixed text via the fused framing; equal to 'putText'
-- (See Note [B3 BcoV2 HostVm Perf]).
putTextB3 :: String -> BB.Builder
putTextB3 s = let bs = utf8B3 s in putU32 (fromIntegral (BS.length bs)) <> BB.byteString bs

-- | Required feature set in one fused fold over functions and debug
-- entries instead of five full-table traversals; equal to
-- 'featureMaskFor' on every module
-- (See Note [B3 BcoV2 HostVm Perf]).
featureMaskB3 :: BcoV2Module -> Word32
featureMaskB3 m = foldr addFun hasDebug (modFuns m)
  where
    hasDebug = if null (modDebug m) then 0 else featDebug
    addFun f acc =
      (if funWidth f == W64 then featWide64 else 0)
        .|. (if null (funForeignSites f) then 0 else featForeign)
        .|. (if null (funSwitches f) then 0 else featSwitch)
        .|. (if null (funRecGroups f) then 0 else featRecGroup)
        .|. acc

-- | Encode a module to its canonical artifact bytes in a single
-- fused 'Builder': section extents come from lazy lengths, so no
-- section is materialized, re-wrapped, or re-scanned. Byte-identical
-- to 'encodeBcoV2' on every module, valid or not
-- (See Note [B3 BcoV2 HostVm Perf]).
encodeBcoV2B3 :: BcoV2Module -> BS.ByteString
encodeBcoV2B3 m = BL.toStrict (BB.toLazyByteString (header <> mconcat (map snd secs)))
  where
    secs = sectionPayloads m
    lens = map (fromIntegral . BL.length . BB.toLazyByteString . snd) secs :: [Word32]
    base = 8 + 2 + 2 + 4 + profileLen + 4 + 4 + 4 + 6 * 10
    profileLen = 2 + 4 + BS.length (utf8B3 (mpName (modProfile m)))
    offsets = prefixOffsets base (map fromIntegral lens)
    header =
      BB.byteString bcov2Magic
        <> putU16 bcov2Major
        <> putU16 bcov2Minor
        <> putU32 (featureMaskB3 m)
        <> putProfile (modProfile m)
        <> putU32 primopAbiVersion
        <> putU32 rtsAbiVersion
        <> putU32 (fromIntegral (length secs))
        <> mconcat [putU16 tag <> putU32 (fromIntegral off) <> putU32 payLen | ((tag, _), off, payLen) <- zip3 secs offsets lens]

