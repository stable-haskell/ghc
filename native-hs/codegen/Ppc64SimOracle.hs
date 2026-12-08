-- SPDX-License-Identifier: Apache-2.0
-- | Slices 1--4: pure-Haskell PowerPC64 little-endian execution oracle.
--
-- The oracle decodes the exact little-endian byte stream emitted by
-- 'Ppc64BinaryEncode' through an independent field-level decode path and
-- executes it with an explicit 32x64-bit register file, a 32-entry
-- floating-point register file (raw IEEE-754 double bits), link and
-- count registers, 8-field condition register and little-endian RAM.
-- Branches resolve through the same 'Ppc64BinaryEncode.resolveReloc'
-- the linker uses, so the oracle executes real machine code rather than
-- mocked ASTs. A tail-call @B@ after an ELFv2 frame tear-down needs no
-- special case: it is an ordinary link-less branch that keeps the
-- caller's return address in @LR@ while the torn-down frame restores
-- @%r1@.
--
-- Note [PowerPC64 deterministic Slices 1--4 choices]:
-- Unsigned 64-bit division by zero fails closed ('Left'); the
-- @0x8000000000000000 \/ -1@ overflow quotient wraps to @0x8000000000000000@
-- (a conforming pick: hardware leaves it undefined without @OE@).
-- @SRAD@ amounts use the low 7 bits and saturate past 63 to the sign fill.
-- @Rc=1@ record forms, @AA@\/@LK@-decorated branches and @XO@ variants
-- outside the Slices 1--4 subset fail closed as unsupported.
-- Floating-point arithmetic follows the host IEEE-754 double semantics
-- bit-for-bit through 'GHC.Float.castWord64ToDouble' round trips, so
-- @FADD@\/@FSUB@\/@FMUL@\/@FDIV@ (including @Inf@\/@NaN@ results) agree with
-- hardware; @FCMPU@ reports unordered (@UN=1@) when either operand is @NaN@.
-- @FCTIDZ@ on @NaN@, infinities, or doubles outside the @int64@ range fails
-- closed (hardware leaves the result undefined there).
-- Slice 4 runs POWER10-style prefixed pairs through the same
-- prefix\/suffix split the linker uses (See Note [PowerPC64 PC-relative
-- prefixed loads and stores]); barriers are ordering no-ops on the
-- sequential model; the single-threaded reservation model takes a
-- reservation on every load-reserve, performs a store-conditional only
-- when the reservation still covers the same address and width, reports
-- the outcome in @CR0@ (@EQ=1@ on success), and clears the reservation
-- on any other store (See Note [PowerPC64 atomic LL/SC and barriers]).
-- @FRSP@ rounds through the host @Float@ type bit-for-bit;
-- @FCTIWZ@ fails closed on @NaN@, infinities and doubles outside the
-- @int32@ range (See Note [PowerPC64 VSX scalar conversions]).
--
-- Slice 5 links @%r13@-relative TLS relocations against an explicit
-- thread-pointer value (See Note [PowerPC64 TLS thread-pointer
-- simulation]). A linked Initial-Exec GOT slot holds the TP offset and
-- the kernel adds @%r13@, exactly like the ABI sequence.
--
-- Slice 7 executes the VSX permute\/compare\/FMA extension
-- (See Note [PowerPC64 VSX permute/compare/FMA] in Ppc64BinaryEncode)
-- and loads shared objects: 'loadProcDyn' lays @.text@\/@.got@\/@.plt@
-- at @base@ plus their link-base-0 addresses and applies the dynamic
-- @.got@ relocations (@R_PPC64_JMP_SLOT@, @R_PPC64_RELATIVE@) through
-- 'Ppc64BinaryEncode.resolveDynReloc'
-- (See Note [PowerPC64 dynamic shared objects] in Ppc64Elf64Writer).
--
-- Slice 8 executes the POWER10 128-bit quadword atomics
-- (See Note [PowerPC64 quadword atomics and barriers] in
-- Ppc64BinaryEncode) with a 16-byte reservation width, the full barrier
-- set (@lwsync@\/@hwsync@\/@isync@ plus the cross-DSO @nop@ slot) under
-- the Java-memory-model release-acquire mapping
-- (See Note [PowerPC64 JMM release-acquire mapping]), the POWER
-- bit-count\/permute instructions
-- (See Note [PowerPC64 bit-count and permute] in Ppc64BinaryEncode),
-- and links two shared objects at once: 'loadProcDyn2' binds a consumer
-- DSO's imports against a provider DSO's exports, while
-- 'checkPltNopSlots' enforces the cross-DSO @bl sym\@plt@ nop-slot rule.
--
-- Slice 9 executes the POWER10 ELFv2 large-model GOT pairs
-- (See Note [PowerPC64 GOT PCREL34 large model] in Ppc64BinaryEncode):
-- @plwa@ word-algebraic loads sign-extend through 'MPldWaPc', GOT-slot
-- pairs decode through the same prefix\/suffix split as Slice 4 and
-- execute against the loaded @.got@ image exactly like direct
-- PC-relative pairs, the VSX byte permute @xxperm@
-- (See Note [PowerPC64 VSX byte permute] in Ppc64BinaryEncode) runs
-- lane-exact, and @stdu@ updates the base register after storing
-- (See Note [PowerPC64 ELFv2 variadic save area] in Ppc64BinaryEncode).
-- A @plwa@ pair crossing a 64-byte boundary at decode time, a GOT pair
-- crossing one at link time ('resolveGotPrefReloc'), a prefix without
-- the PC-relative @R@ bit, a suffix with a nonzero @RA@ field, a
-- truncated prefixed fetch, or an out-of-range 34-bit delta fails
-- closed; legacy @PCREL34@ @LD@\/@STD@ pairs keep their established
-- layouts. 'runProcFMemSpan' additionally reports the @%r1@ low-water
-- mark and the executed step count, so Slice 10 tail-call loops prove a
-- bounded stack height over 10,000+ iterations. Three shared objects
-- link at once: 'loadProcDyn3' chains a
-- provider, a middle and a consumer DSO so PIC, GOT
-- (@JMP_SLOT@\/@RELATIVE@) and large-model (@PCREL34@\/@GOT_PCREL34@)
-- resolution agree across two cross-DSO edges.
--
-- Slice 11 links the ELFv2 dynamic PLT call sequence
-- (See Note [PowerPC64 ELFv2 dynamic PLT calls and TOC save] in Ppc64BinaryEncode),
-- the General-Dynamic and Initial-Exec GOT thread-local sequences
-- (See Note [PowerPC64 ELFv2 TLS General-Dynamic and Initial-Exec] in Ppc64BinaryEncode),
-- and GNU IFUNC slots
-- (See Note [PowerPC64 ELFv2 GNU IFUNC resolvers] in Ppc64BinaryEncode):
-- 'loadProcDynIFunc' applies @R_PPC64_IRELATIVE@ @.rela.plt@ entries after
-- the ordinary dynamic load, validating every resolver range with
-- 'checkIfuncResolver'.
--
-- Slice 12 executes the POWER10 VSX @bf16@ pair
-- (See Note [PowerPC64 Slice 12 VSX BF16 SIMD] in Ppc64BinaryEncode)
-- lane-exact: @XVBF16GER2@ (@XO=107@) accumulates the low four @bf16@
-- lanes of @XA@\/@XB@ into the four @f32@ lanes of @XT@, and
-- @XVCVBF16SPN@ (@XO=109@) converts the two @bf16@ lanes of @XB@'s low
-- doubleword into @f32@ lanes of @XT@ (high doubleword zeroed), both
-- through 'Ppc64BinaryEncode.bf16BitsToFloat'. Prefixed quadword
-- (@PLQ@\/@PSTQ@) and word (@PLWZ@) pairs share the Slice 4\/9
-- prefix\/suffix split and execute the doubleword\/word traffic they
-- denote; word-suffix pairs refuse a 64-byte boundary crossing at fetch
-- time, and every Slice 12 pair refuses one through
-- 'Ppc64BinaryEncode.decodePrefPair' and
-- 'Ppc64BinaryEncode.checkPref64B'
-- (See Note [PowerPC64 Slice 12 prefixed quadword pairs] in
-- Ppc64BinaryEncode).
--
-- Note [PowerPC64 JMM release-acquire mapping]:
-- The Slice 8 barriers map onto Java-memory-model ordering the way the
-- ELFv2 ABI intends POWER synchronization for managed runtimes:
-- @lwsync@ is the cumulative lightweight barrier behind volatile-release
-- stores and volatile-acquire loads, @hwsync@ (@sync@) the full barrier
-- behind sequentially-consistent (@volatile@ read-write) fences, and an
-- acquire load pairs the data load with a control dependency plus
-- @isync@. The single-threaded oracle executes every barrier as an
-- order-preserving no-op, which is exactly the sequential projection of
-- that mapping: no reordering is observable, so the message-passing
-- litmus (release store of @data@, @lwsync@, release store of @flag@
-- versus acquire load of @flag@, @isync@, load of @data@) must report
-- the flag if and only if the data is visible. The @gJmm8@ suite pins
-- both litmus outcomes through this oracle.
--
-- Note [PowerPC64 TLS thread-pointer simulation]:
-- The oracle models the ELFv2 thread pointer as an ordinary register
-- value: 'loadProcFullTP' takes the @%r13@ value alongside the TOC
-- base and resolves @RK_TPREL16_HA@, @RK_TPREL16_LO@ and
-- @RK_GOT_TPREL16_DS@ relocations against it with the same
-- high-adjusted\/low-split math TOC relocations use against @%r2@
-- (See Note [PowerPC64 TLS thread-pointer sequences]). Kernels under
-- test preset @%r13@ through the ordinary register file and read TLS
-- data through the linked @ADDIS@\/@ADDI@ or GOT-slot @LD@ templates,
-- which decode and execute as plain @ADDIS@\/@ADDI@\/@LD@; @%r13@
-- itself is never written by Slice 5 code and its preservation is
-- pinned differentially. @loadProcFull@ (which has no thread pointer)
-- fails closed on TLS relocations, directing callers to
-- 'loadProcFullTP'.
-- (See Note [PowerPC64 Full5 objects carry localentry and CFI].)
module Ppc64SimOracle
  ( Mem
  , Cpu (..)
  , Prog (..)
  , MicroOp (..)
  , initCpu
  , decodeAt
  , loadProc
  , loadProcFull
  , loadProcFullTP
  , entryAddr
  , runProc
  , runProcF
  , runProcFMem
  , runProcFMemSpan
  , readReg
  , writeReg
  , readFReg
  , writeFReg
  , readVReg
  , writeVReg
  , readMem64
  , writeMem64
  , readMem32
  , writeMem32
  , readMem128
  , writeMem128
  , loadProcMulti
  , DynLayout (..)
  , loadProcDyn
  , loadProcDyn2
  , loadProcDyn3
  , loadProcDynIFunc
  , checkPltNopSlots
  ) where

import Data.Bits ((.&.), (.|.), complement, countTrailingZeros, popCount, shiftL, shiftR, xor)
import Data.Int (Int16, Int32, Int64)
import Data.List (isPrefixOf)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word8, Word16, Word32, Word64)
import GHC.Float (castDoubleToWord64, castFloatToWord32, castWord32ToFloat, castWord64ToDouble, double2Float, float2Double)

import Ppc64BinaryEncode
  ( PpcInstr (..)
  , PEnc (..)
  , PRelocKind (..)
  , DynRela (..)
  , bf16BitsToFloat
  , bpermdRef
  , checkIfuncResolver
  , collectLabels
  , encodeProc
  , resolveReloc
  , resolvePrefReloc
  , resolveGotPrefReloc
  , resolveDynReloc
  )

-- | Byte-addressed RAM.
type Mem = Map Word64 Word8

-- | CPU state: 32 GPRs, 32 FPRs (raw double bits), 64 VSX vector
-- registers (raw @(lo, hi)@ 64-bit lane pairs), link and count
-- registers, condition register, RAM, PC, and the single-threaded
-- load-reserve reservation (address plus width in bytes, if any).
data Cpu = Cpu
  { cpuR :: !(Map Int Word64)
  , cpuF :: !(Map Int Word64)
  , cpuV :: !(Map Int (Word64, Word64))
  , cpuLr :: !Word64
  , cpuCtr :: !Word64
  , cpuCr :: !Word32
  , cpuMem :: !Mem
  , cpuPc :: !Word64
  , cpuRsv :: !(Maybe (Word64, Int))
  } deriving (Eq, Show)

-- | Assembled program: byte-addressed code plus entry symbols.
data Prog = Prog
  { progCode :: !(Map Word64 Word8)
  , progSyms :: !(Map String Word64)
  } deriving (Eq, Show)

-- | Sentinel return address: branching here finishes the run.
sentinelLr :: Word64
sentinelLr = 0xFFFFFFFFFFFFFFFC

initCpu :: Cpu
initCpu = Cpu Map.empty Map.empty Map.empty sentinelLr 0 0 Map.empty 0 Nothing

readReg :: Cpu -> Int -> Word64
readReg cpu r = Map.findWithDefault 0 r (cpuR cpu)

writeReg :: Cpu -> Int -> Word64 -> Cpu
writeReg cpu r v = cpu{cpuR = Map.insert r v (cpuR cpu)}

-- | Raw double bits in floating-point register @fN@ (missing = @+0.0@).
readFReg :: Cpu -> Int -> Word64
readFReg cpu r = Map.findWithDefault 0 r (cpuF cpu)

writeFReg :: Cpu -> Int -> Word64 -> Cpu
writeFReg cpu r v = cpu{cpuF = Map.insert r v (cpuF cpu)}

-- | Raw @(lo, hi)@ 64-bit lane pair in VSX register @vsN@
-- (missing = zero quadword).
readVReg :: Cpu -> Int -> (Word64, Word64)
readVReg cpu r = Map.findWithDefault (0, 0) r (cpuV cpu)

writeVReg :: Cpu -> Int -> (Word64, Word64) -> Cpu
writeVReg cpu r v = cpu{cpuV = Map.insert r v (cpuV cpu)}

-- Note [INV-QUAL-004 Total strict folds]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Every accumulation in this module is an explicit total, strict,
-- tail-recursive loop, never a partial 'foldl': 'foldStrict' threads a
-- bang-pattern accumulator over a pattern-matched list, giving results
-- identical to the old 'Data.List.foldl'' on every input;
-- 'foldEitherStrict' does the same for 'Either'-threading loader steps,
-- failing fast on the first 'Left' (every step below short-circuits on
-- 'Left' before any other work, so the first error is exactly what the
-- old fold reported); 'insertBytes' strictly threads byte insertion.
-- Long procedure and memory images therefore cannot pile up O(N)
-- pending thunks.
-- See Note [B3 Multi-Arch NCG Perf].

-- | Total strict left fold with a strict accumulator.
foldStrict :: (b -> a -> b) -> b -> [a] -> b
foldStrict _ !acc [] = acc
foldStrict f !acc (x : xs) =
  let !acc' = f acc x
  in foldStrict f acc' xs

-- | Total strict left fold threading 'Either': fails fast on the first
-- 'Left', matching the old 'foldl'' observable results.
foldEitherStrict :: (Either String b -> a -> Either String b)
  -> Either String b -> [a] -> Either String b
foldEitherStrict _ !acc [] = acc
foldEitherStrict f !acc (x : xs) = case f acc x of
  Left e -> Left e
  Right !acc' -> foldEitherStrict f (Right acc') xs

-- | Strictly insert @(address, byte)@ pairs into a memory map.
insertBytes :: Map Word64 Word8 -> [(Word64, Word8)] -> Map Word64 Word8
insertBytes !m [] = m
insertBytes !m ((a, b) : rest) =
  let !m' = Map.insert a b m
  in insertBytes m' rest

-- | Little-endian 64-bit RAM load.
readMem64 :: Cpu -> Word64 -> Word64
readMem64 cpu a = foldStrict step 0 [0 .. 7]
  where
    step :: Word64 -> Word64 -> Word64
    step acc k = acc
      .|. (fromIntegral (Map.findWithDefault 0 (a + k) (cpuMem cpu)) `shiftL` (8 * fromIntegral k))

-- | Little-endian 64-bit RAM store.
writeMem64 :: Cpu -> Word64 -> Word64 -> Cpu
writeMem64 cpu a v = cpu{cpuMem = mem'}
  where
    mem' = foldStrict step (cpuMem cpu) [0 .. 7]
    step :: Mem -> Word64 -> Mem
    step m k = Map.insert (a + k)
      (fromIntegral ((v `shiftR` (8 * fromIntegral k)) .&. 0xFF)) m

-- | Little-endian 32-bit RAM load (zero-extended).
readMem32 :: Cpu -> Word64 -> Word32
readMem32 cpu a = foldStrict step 0 [0 .. 3]
  where
    step :: Word32 -> Word64 -> Word32
    step acc k = acc
      .|. (fromIntegral (Map.findWithDefault 0 (a + k) (cpuMem cpu)) `shiftL` (8 * fromIntegral k))

-- | Little-endian 32-bit RAM store.
writeMem32 :: Cpu -> Word64 -> Word32 -> Cpu
writeMem32 cpu a v = cpu{cpuMem = mem'}
  where
    mem' = foldStrict step (cpuMem cpu) [0 .. 3]
    step :: Mem -> Word64 -> Mem
    step m k = Map.insert (a + k)
      (fromIntegral ((v `shiftR` (8 * fromIntegral k)) .&. 0xFF)) m

-- | Little-endian 128-bit RAM load as an @(lo, hi)@ lane pair.
readMem128 :: Cpu -> Word64 -> (Word64, Word64)
readMem128 cpu a = (readMem64 cpu a, readMem64 cpu (a + 8))

-- | Little-endian 128-bit RAM store of an @(lo, hi)@ lane pair.
writeMem128 :: Cpu -> Word64 -> (Word64, Word64) -> Cpu
writeMem128 cpu a (lo, hi) = writeMem64 (writeMem64 cpu a lo) (a + 8) hi

-- | Decoded micro-operations: an independent path over the Slice 1
-- byte fields. Every word is 4 bytes; @MBlr@ carries no operand.
data MicroOp
  = MAddi !Int !Int !Int -- ^ RT, RA (0 = literal zero), signed SI
  | MAddis !Int !Int !Int -- ^ RT, RA (0 = literal zero), signed SI
  | MOri !Int !Int !Int -- ^ RA, RS, unsigned UI
  | MOris !Int !Int !Int -- ^ RA, RS, unsigned UI
  | MAdd !Int !Int !Int -- ^ RT, RA, RB
  | MSubf !Int !Int !Int -- ^ RT, RA, RB (@RB-RA@)
  | MMulld !Int !Int !Int
  | MDivd !Int !Int !Int
  | MAnd !Int !Int !Int
  | MOr !Int !Int !Int
  | MXor !Int !Int !Int
  | MSld !Int !Int !Int
  | MSrd !Int !Int !Int
  | MSrad !Int !Int !Int
  | MLd !Int !Int !Int -- ^ RT, RA (0 = literal zero), signed D
  | MStd !Int !Int !Int -- ^ RS, RA (0 = literal zero), signed D
  | MStdu !Int !Int !Int -- ^ RS, RA (nonzero), signed D: store with update
  | MLfd !Int !Int !Int -- ^ FRT, RA (0 = literal zero), signed D
  | MStfd !Int !Int !Int -- ^ FRS, RA (0 = literal zero), signed D
  | MFadd !Int !Int !Int -- ^ FRT, FRA, FRB
  | MFsub !Int !Int !Int -- ^ FRT, FRA, FRB
  | MFmul !Int !Int !Int -- ^ FRT, FRA, FRB
  | MFdiv !Int !Int !Int -- ^ FRT, FRA, FRB
  | MFcmpu !Int !Int !Int -- ^ BF, FRA, FRB
  | MFcfid !Int !Int -- ^ FRT, FRB
  | MFctidz !Int !Int -- ^ FRT, FRB
  | MFrsp !Int !Int -- ^ FRT, FRB: round double to single
  | MFctiwz !Int !Int -- ^ FRT, FRB: truncate double to 32-bit int
  | MMfvsrd !Int !Int -- ^ GPR dest, VSX scalar source (raw bits)
  | MMtvsrd !Int !Int -- ^ VSX scalar dest, GPR source (raw bits)
  | MCmpd !Int !Int !Int -- ^ BF, RA, RB
  | MBc !Int !Int !Word64 -- ^ BO, BI, target
  | MB !Word64 !Bool -- ^ target, link?
  | MBctr !Bool -- ^ branch to count register, link?
  | MBlr
  | MMflr !Int
  | MMtlr !Int
  | MMtctr !Int -- ^ move to count register
  | MLxv !Int !Int !Int -- ^ XT, RA (0 = literal zero), signed DQ (multiple of 16)
  | MStxv !Int !Int !Int -- ^ XS, RA (0 = literal zero), signed DQ (multiple of 16)
  | MXvadddp !Int !Int !Int -- ^ XT, XA, XB: lane-wise double add
  | MXvmuldp !Int !Int !Int -- ^ XT, XA, XB: lane-wise double multiply
  | MXxlxor !Int !Int !Int -- ^ XT, XA, XB: 128-bit xor
  | MXxpermdi !Int !Int !Int !Int -- ^ XT, XA, XB, DM: lane permute by 2-bit mask
  | MXvmaddadp !Int !Int !Int -- ^ XT, XA, XB: lane-wise @XT <- XA*XB+XT@
  | MXvcmpgedp !Int !Int !Int -- ^ XT, XA, XB: lane-wise ordered @XA>=XB@ mask
  | MMtvsrws !Int !Int -- ^ VSX dest, GPR source: splat low word to 4 words
  | MLwarx !Int !Int !Int -- ^ RT, RA, RB: load word and reserve
  | MLdarx !Int !Int !Int -- ^ RT, RA, RB: load doubleword and reserve
  | MStwcx !Int !Int !Int -- ^ RS, RA, RB: store word conditional
  | MStdcx !Int !Int !Int -- ^ RS, RA, RB: store doubleword conditional
  | MLqarx !Int !Int !Int -- ^ RTp, RA, RB: load quadword and reserve (RTp even)
  | MStqcx !Int !Int !Int -- ^ RSp, RA, RB: store quadword conditional (RSp even)
  | MLwsync -- ^ lightweight barrier (ordering no-op)
  | MHwsync -- ^ heavyweight barrier (ordering no-op)
  | MIsync -- ^ instruction-synchronisation barrier (ordering no-op)
  | MPopcntd !Int !Int -- ^ RT, RA: population count doubleword
  | MCnttzd !Int !Int -- ^ RT, RA: count trailing zeros doubleword
  | MCnttzw !Int !Int -- ^ RT, RA: count trailing zeros word (low 32 bits)
  | MBpermd !Int !Int !Int -- ^ RT, RA, RB: bit permute doubleword
  | MPldPc !Int !Int64 -- ^ RT, PC-relative byte displacement
  | MPstPc !Int !Int64 -- ^ RS, PC-relative byte displacement
  | MPldWaPc !Int !Int64 -- ^ RT, PC-relative byte displacement: word-algebraic load, sign-extended
  | MXxperm !Int !Int !Int -- ^ XT, XA, XB: byte permute of XA controlled by XB
  | MXvbf16ger2 !Int !Int !Int -- ^ XT, XA, XB: @bf16@ outer-product rank update over @f32@ accumulators
  | MXvcvbf16spn !Int !Int -- ^ XT, XB: convert two @bf16@ lanes of XB to @f32@ lanes of XT
  deriving (Eq, Show)

-- | Read a little-endian 32-bit word.
get32 :: [Word8] -> Word32
get32 bs = case bs of
  [a, b, c, d] ->
    fromIntegral a .|. (fromIntegral b `shiftL` 8)
      .|. (fromIntegral c `shiftL` 16) .|. (fromIntegral d `shiftL` 24)
  _ -> 0

-- | Sign-extend a 16-bit field.
sx16 :: Word16 -> Int
sx16 w = fromIntegral (fromIntegral w :: Int16)

-- | Sign-extend a 24-bit branch field.
sx24 :: Word32 -> Integer
sx24 w =
  let v = toInteger (w .&. 0xFFFFFF)
  in if v >= 8388608 then v - 16777216 else v

-- | Sign-extend a 14-bit branch field.
sx14 :: Word32 -> Integer
sx14 w =
  let v = toInteger (w .&. 0x3FFF)
  in if v >= 8192 then v - 16384 else v

-- | Decode the instruction at @pc@. 'Left' = misaligned PC, truncated
-- fetch, unknown opcode\/XO, or an out-of-contract field (record bit,
-- address override, unsupported branch variant, non-CMPD compare).
decodeAt :: Map Word64 Word8 -> Word64 -> Either String MicroOp
decodeAt code pc = do
  if pc `mod` 4 /= 0
    then Left "ppc64: misaligned PC"
    else Right ()
  bs <- mapM fetchByte [0 .. 3]
  let w = get32 bs
      op = w `shiftR` 26
  case op of
    14 -> Right (MAddi (field w 21) (field w 16) (sx16 (fromIntegral (w .&. 0xFFFF))))
    15 -> Right (MAddis (field w 21) (field w 16) (sx16 (fromIntegral (w .&. 0xFFFF))))
    61 -> decodeVQ w
    60 -> decodeVA w
    24 -> Right (MOri (field w 16) (field w 21) (fromIntegral (w .&. 0xFFFF)))
    25 -> Right (MOris (field w 16) (field w 21) (fromIntegral (w .&. 0xFFFF)))
    31 -> decodeX w
    58 -> decodeDS MLd w
    62 -> case w .&. 3 of
      0 -> decodeDS MStd w
      1 -> decodeDSU w
      _ -> Left "ppc64: DS-form with unknown XO (want STD/STDU)"
    50 -> decodeDF MLfd w
    54 -> decodeDF MStfd w
    63 -> decodeF w
    16 -> do
      let bo = field w 21
          bi = field w 16
          aa = fromIntegral ((w `shiftR` 1) .&. 1) :: Int
          lk = w .&. 1
      if aa /= 0 || lk /= 0
        then Left "ppc64: BC with AA/LK unsupported"
        else Right ()
      if bo /= 4 && bo /= 12 && bo /= 20
        then Left "ppc64: unsupported BC BO"
        else Right ()
      let target = pcOffset pc (sx14 ((w `shiftR` 2) .&. 0x3FFF) * 4)
      Right (MBc bo bi target)
    18 -> do
      let aa = fromIntegral ((w `shiftR` 1) .&. 1) :: Int
          lk = w .&. 1
      if aa /= 0
        then Left "ppc64: B with AA unsupported"
        else Right ()
      let target = pcOffset pc (sx24 ((w `shiftR` 2) .&. 0xFFFFFF) * 4)
      Right (MB target (lk == 1))
    19 -> do
      let bo = field w 21
          bi = field w 16
          xo = fromIntegral ((w `shiftR` 1) .&. 0x3FF) :: Int
          lk = w .&. 1
      if xo == 150
        then do
          if bo /= 0 || bi /= 0 || lk /= 0
            then Left "ppc64: ISYNC with nonzero BO/BI/LK"
            else Right MIsync
        else do
          if bo /= 20 || bi /= 0
            then Left "ppc64: unsupported XL form (want BLR/BCTR)"
            else Right ()
          if xo /= 16 && xo /= 528
            then Left "ppc64: unsupported XL form (want BLR/BCTR)"
            else Right ()
          if xo == 16
            then if lk /= 0
              then Left "ppc64: unsupported XL form (want BLR/BCTR)"
              else Right MBlr
            else Right (MBctr (lk == 1))
    1 -> do
      suffix <- case mapM fetchByte [4 .. 7] of
        Left _ -> Left "ppc64: truncated prefixed fetch outside code"
        Right s -> Right s
      decodePref pc w (get32 suffix)
    _ -> Left "ppc64: unknown opcode"
  where
    fetchByte :: Word64 -> Either String Word8
    fetchByte k = maybe
      (Left "ppc64: fetch outside code")
      Right
      (Map.lookup (pc + k) code)
    field :: Word32 -> Int -> Int
    field w n = fromIntegral ((w `shiftR` n) .&. 31)
    pcOffset :: Word64 -> Integer -> Word64
    pcOffset base d = fromInteger (toInteger base + d)
    -- | DQ-form VSX quadword dispatch (@PO=61@): 6-bit @XT@ from the
    -- low 5-bit field plus word bit 3, signed @DQ@ from the 12-bit
    -- field at bits 4--15 scaled by 16, word bit 1 selects store, bits
    -- 0 and 2 are reserved zero
    -- (See Note [PowerPC64 VSX quadword SIMD]).
    decodeVQ :: Word32 -> Either String MicroOp
    decodeVQ w = do
      if w .&. 0x5 /= 0
        then Left "ppc64: LXV/STXV with reserved bits set"
        else Right ()
      let xt = field w 21 + fromIntegral ((w `shiftR` 3) .&. 1) * 32
          ra = field w 16
          dqF = toInteger ((w `shiftR` 4) .&. 0xFFF)
          dq = (if dqF >= 2048 then dqF - 4096 else dqF) * 16
          st = (w `shiftR` 1) .&. 1
      if st == 0
        then Right (MLxv xt ra (fromInteger dq))
        else Right (MStxv xt ra (fromInteger dq))
    -- | @PO=60@ VSX arithmetic\/permute dispatch. The permute form
    -- carries its @XT@ high bit at word bit 0 (no record form) with the
    -- 2-bit @DM@ mask at bits 1--2 and the 6-bit @XO@ remainder (@2@) at
    -- bits 3--8; every other form carries @Rc@ at bit 0 and a 7-bit @XO@
    -- at bits 2--8: @33 = XVADDDP@, @39 = XVMADDADP@, @49 = XVMULDP@,
    -- @78 = XVCMPGEDP@, @97 = XXLXOR@, @100 = PXXPERM@,
    -- @107 = XVBF16GER2@, @109 = XVCVBF16SPN@. Register high bits ride
    -- at word bits 1\/9\/10 and @Rc@ (bit 0) must read zero outside the
    -- permute form (See Note [PowerPC64 VSX permute/compare/FMA] in
    -- Ppc64BinaryEncode).
    decodeVA :: Word32 -> Either String MicroOp
    decodeVA w
      | (w `shiftR` 3) .&. 0x3F == 2 =
          let xt = field w 21 + fromIntegral (w .&. 1) * 32
              xa = field w 16 + fromIntegral ((w `shiftR` 9) .&. 1) * 32
              xb = field w 11 + fromIntegral ((w `shiftR` 10) .&. 1) * 32
              dm = fromIntegral ((w `shiftR` 1) .&. 3)
          in Right (MXxpermdi xt xa xb dm)
      | otherwise = do
          let rc = w .&. 1
          if rc /= 0
            then Left "ppc64: VSX record (@Rc=1@) form unsupported"
            else Right ()
          let xt = field w 21 + fromIntegral ((w `shiftR` 1) .&. 1) * 32
              xa = field w 16 + fromIntegral ((w `shiftR` 9) .&. 1) * 32
              xb = field w 11 + fromIntegral ((w `shiftR` 10) .&. 1) * 32
              xo = (w `shiftR` 2) .&. 0x7F
          case xo of
            33 -> Right (MXvadddp xt xa xb)
            39 -> Right (MXvmaddadp xt xa xb)
            49 -> Right (MXvmuldp xt xa xb)
            78 -> Right (MXvcmpgedp xt xa xb)
            97 -> Right (MXxlxor xt xa xb)
            100 -> Right (MXxperm xt xa xb)
            107 -> Right (MXvbf16ger2 xt xa xb)
            109 -> Right (MXvcvbf16spn xt xb)
            _ -> Left "ppc64: unknown VSX XO"
    -- | X-form dispatch on the 10-bit @XO@ field. Record-bit and
    -- reserved-field discipline is per-instruction: load-reserve and
    -- VSX moves require @Rc=0@, store-conditionals require @Rc=1@,
    -- and the VSX reserved register fields must read zero.
    decodeX :: Word32 -> Either String MicroOp
    decodeX w = do
      let xo = fromIntegral ((w `shiftR` 1) .&. 0x3FF) :: Int
          rc = w .&. 1
          rt = field w 21
          ra = field w 16
          rb = field w 11
      case xo of
        150 -> do
          if rc /= 1
            then Left "ppc64: store-conditional without Rc=1"
            else Right (MStwcx rt ra rb)
        214 -> do
          if rc /= 1
            then Left "ppc64: store-conditional without Rc=1"
            else Right (MStdcx rt ra rb)
        182 -> do
          if rc /= 1
            then Left "ppc64: store-conditional without Rc=1"
            else Right ()
          if rt `mod` 2 /= 0
            then Left "ppc64: STQCX with odd RSp register pair"
            else Right (MStqcx rt ra rb)
        598 -> do
          if rc /= 0
            then Left "ppc64: record (@Rc=1@) form unsupported"
            else Right ()
          case rt of
            0 -> Right MHwsync
            1 -> Right MLwsync
            _ -> Left "ppc64: SYNC with reserved L field"
        _ -> do
          if rc /= 0
            then Left "ppc64: record (@Rc=1@) form unsupported"
            else Right ()
          case xo of
            266 -> Right (MAdd rt ra rb)
            40 -> Right (MSubf rt ra rb)
            233 -> Right (MMulld rt ra rb)
            489 -> Right (MDivd rt ra rb)
            28 -> Right (MAnd rt ra rb)
            444 -> Right (MOr rt ra rb)
            316 -> Right (MXor rt ra rb)
            27 -> Right (MSld rt ra rb)
            539 -> Right (MSrd rt ra rb)
            794 -> Right (MSrad rt ra rb)
            20 -> Right (MLwarx rt ra rb)
            84 -> Right (MLdarx rt ra rb)
            276 -> do
              if rt `mod` 2 /= 0
                then Left "ppc64: LQARX with odd RTp register pair"
                else Right (MLqarx rt ra rb)
            506 -> do
              if rb /= 0
                then Left "ppc64: POPCNTD with nonzero RB"
                else Right (MPopcntd rt ra)
            570 -> do
              if rb /= 0
                then Left "ppc64: CNTTZD with nonzero RB"
                else Right (MCnttzd rt ra)
            538 -> do
              if rb /= 0
                then Left "ppc64: CNTTZW with nonzero RB"
                else Right (MCnttzw rt ra)
            252 -> Right (MBpermd rt ra rb)
            179 -> do
              if ra /= 0
                then Left "ppc64: MFVSRD with nonzero RA"
                else Right (MMfvsrd rt rb)
            178 -> case rb of
              0 -> Right (MMtvsrd rt ra)
              2 -> Right (MMtvsrws rt ra)
              _ -> Left "ppc64: MTVSRD with nonzero RB"
            0 -> do
              let bf = fromIntegral ((w `shiftR` 23) .&. 7) :: Int
                  l = fromIntegral ((w `shiftR` 21) .&. 1) :: Int
              if l /= 1
                then Left "ppc64: CMPW (L=0) unsupported"
                else Right (MCmpd bf ra rb)
            339 -> do
              let spr = fromIntegral ((w `shiftR` 11) .&. 0x3FF) :: Int
              if spr /= 256
                then Left "ppc64: MFLR with bad SPR"
                else Right (MMflr rt)
            467 -> do
              let spr = fromIntegral ((w `shiftR` 11) .&. 0x3FF) :: Int
              case spr of
                256 -> Right (MMtlr rt)
                9 -> Right (MMtctr rt)
                _ -> Left "ppc64: MTSPR with bad SPR"
            _ -> Left "ppc64: unknown X-form XO"
    -- | POWER10-style prefixed pair decode: a @PO=1@ prefix word with
    -- the PC-relative @R@ bit and a 20-bit high displacement, followed
    -- by an @LD@\/@STD@ suffix holding the low 14 bits. The 34-bit word
    -- offset is sign-extended and scaled back to a byte displacement
    -- against the prefix address
    -- (See Note [PowerPC64 PC-relative prefixed loads and stores]).
    decodePref :: Word64 -> Word32 -> Word32 -> Either String MicroOp
    decodePref at pref suff = do
      if (pref `shiftR` 25) .&. 1 /= 1
        then Left "ppc64: prefix without PC-relative R bit"
        else Right ()
      if (pref `shiftR` 20) .&. 0x1F /= 0
        then Left "ppc64: prefix with nonzero reserved bits"
        else Right ()
      let hi20 = toInteger (pref .&. 0xFFFFF)
          sop = suff `shiftR` 26
          rt = field suff 21
      case sop of
        58 -> Right ()
        62 -> Right ()
        32 -> Right ()
        _ -> Left "ppc64: prefixed suffix is not LD/STD/LWZ"
      if sop == 32 && at `mod` 64 == 60
        then Left "ppc64: prefixed instruction crosses 64B boundary (cannot cross 64B page)"
        else Right ()
      if field suff 16 /= 0
        then Left "ppc64: prefixed suffix with nonzero RA (want RA=0 for R=1 PC-relative)"
        else Right ()
      if sop /= 32 && suff .&. 3 /= 0
        then Left "ppc64: prefixed suffix has nonzero XO bits"
        else Right ()
      let lo14 = toInteger ((suff `shiftR` 2) .&. 0x3FFF)
          q = (hi20 `shiftL` 14) .|. lo14
          disp = if q >= 2 ^ (33 :: Integer)
            then (q - 2 ^ (34 :: Integer)) * 4
            else q * 4
      case sop of
        58 -> Right (MPldPc rt (fromInteger disp))
        32 -> Right (MPldWaPc rt (fromInteger disp))
        _ -> Right (MPstPc rt (fromInteger disp))
    -- | D-form floating-point dispatch (@LFD@\/@STFD@: the low 16
    -- bits are all displacement, with no @XO@ sub-field).
    decodeDF :: (Int -> Int -> Int -> MicroOp) -> Word32 -> Either String MicroOp
    decodeDF con w =
      Right (con (field w 21) (field w 16)
        (sx16 (fromIntegral (w .&. 0xFFFF))))
    -- | @PO=63@ floating-point dispatch on the 10-bit @XO@ field.
    decodeF :: Word32 -> Either String MicroOp
    decodeF w = do
      let xo = fromIntegral ((w `shiftR` 1) .&. 0x3FF) :: Int
          rc = w .&. 1
          frt = field w 21
          fra = field w 16
          frb = field w 11
      if rc /= 0
        then Left "ppc64: FP record (@Rc=1@) form unsupported"
        else Right ()
      case xo of
        21 -> Right (MFadd frt fra frb)
        20 -> Right (MFsub frt fra frb)
        25 -> Right (MFmul frt fra frb)
        18 -> Right (MFdiv frt fra frb)
        0 -> do
          if frt `mod` 4 /= 0
            then Left "ppc64: FCMPU with nonzero reserved bits"
            else Right (MFcmpu (frt `div` 4) fra frb)
        846 -> do
          if fra /= 0
            then Left "ppc64: FCFID with nonzero FRA"
            else Right (MFcfid frt frb)
        815 -> do
          if fra /= 0
            then Left "ppc64: FCTIDZ with nonzero FRA"
            else Right (MFctidz frt frb)
        12 -> do
          if fra /= 0
            then Left "ppc64: FRSP with nonzero FRA"
            else Right (MFrsp frt frb)
        15 -> do
          if fra /= 0
            then Left "ppc64: FCTIWZ with nonzero FRA"
            else Right (MFctiwz frt frb)
        _ -> Left "ppc64: unknown FP XO"
    -- | DS-form with-update dispatch (@STDU@: @XO=1@; the update
    -- register must be nonzero).
    -- (See Note [PowerPC64 ELFv2 variadic save area] in
    -- Ppc64BinaryEncode).
    decodeDSU :: Word32 -> Either String MicroOp
    decodeDSU w = do
      let ds = sx14 ((w `shiftR` 2) .&. 0x3FFF) * 4
      if ds < -32768 || ds > 32767
        then Left "ppc64: DS offset out of range"
        else Right ()
      if field w 16 == 0
        then Left "ppc64: STDU with RA=0 (no register to update)"
        else Right ()
      Right (MStdu (field w 21) (field w 16) (fromInteger ds))
    -- | DS-form dispatch (LD\/STD share the field layout).
    decodeDS :: (Int -> Int -> Int -> MicroOp) -> Word32 -> Either String MicroOp
    decodeDS con w = do
      let xo = w .&. 3
      if xo /= 0
        then Left "ppc64: DS-form with nonzero XO"
        else Right ()
      let ds = sx14 ((w `shiftR` 2) .&. 0x3FFF) * 4
      if ds < -32768 || ds > 32767
        then Left "ppc64: DS offset out of range"
        else Right ()
      Right (con (field w 21) (field w 16) (fromInteger ds))

-- | Assemble @is@ at @base@: resolve @R_PPC64_REL24@ relocations
-- PC-relatively. Fails closed on unencodable instructions, unknown or
-- out-of-range relocations, misaligned bases and @TOC16@ relocations
-- (which need a TOC base; see Slice 2).
loadProc :: Word64 -> [PpcInstr] -> Either String Prog
loadProc base is
  | base `mod` 4 /= 0 = Left "ppc64: misaligned code base"
  | otherwise = do
      enc <- maybe (Left "ppc64: unencodable instruction") Right (encodeProc is)
      let labelOffs = collectLabels is
          syms = Map.fromList
            [ (l, base + fromIntegral off) | (l, off) <- labelOffs ]
      code <- foldEitherStrict (step syms) (Right Map.empty) enc
      Right (Prog code syms)
  where
    step :: Map String Word64 -> Either String (Map Word64 Word8)
      -> (Int, PEnc) -> Either String (Map Word64 Word8)
    step syms acc (off, ew) = do
      m <- acc
      let site = base + fromIntegral off
      bytes <- case ew of
        PWord bs -> Right bs
        PReloc RK_REL24 sym tmpl -> case Map.lookup sym syms of
          Nothing -> Left ("ppc64: unresolved symbol " ++ sym)
          Just target -> resolveReloc RK_REL24 tmpl site target
        PReloc RK_TPREL16_HA sym _ ->
          Left ("ppc64: TLS relocation needs a thread pointer: " ++ sym)
        PReloc RK_TPREL16_LO sym _ ->
          Left ("ppc64: TLS relocation needs a thread pointer: " ++ sym)
        PReloc RK_GOT_TPREL16_DS sym _ ->
          Left ("ppc64: TLS relocation needs a thread pointer: " ++ sym)
        PReloc _ sym _ ->
          Left ("ppc64: TOC relocation needs a TOC base: " ++ sym)
        PRelocPref RK_PCREL34 sym pref suff -> case Map.lookup sym syms of
          Nothing -> Left ("ppc64: unresolved symbol " ++ sym)
          Just target -> resolvePrefReloc pref suff site target
        PRelocPref RK_GOT_PCREL34 sym pref suff -> case Map.lookup sym syms of
          Nothing -> Left ("ppc64: unresolved symbol " ++ sym)
          Just target -> resolveGotPrefReloc pref suff site target
        PRelocPref _ sym _ _ ->
          Left ("ppc64: prefixed TOC relocation needs a TOC base: " ++ sym)
      let addrs = [site .. site + fromIntegral (length bytes - 1)]
      Right (insertBytes m (zip addrs bytes))

-- | Assemble @is@ at @base@ with a TOC base and extra absolute symbols.
-- @R_PPC64_REL24@ resolves against labels first, then @extras@ (external
-- PLT targets; See Note [PowerPC64 PLT calls are REL24 to UNDEF]). The
-- @RK_TOC16_*@ pair (See Note [PowerPC64 TOC access sequence]) resolves
-- against labels or @extras@ with @tocBase@ as the relocation site. Fails
-- closed on unencodable instructions, dangling symbols, misaligned or
-- out-of-range relocations and misaligned bases.
loadProcFull :: Word64 -> Word64 -> [(String, Word64)] -> [PpcInstr]
  -> Either String Prog
loadProcFull base tocBase extras is
  | base `mod` 4 /= 0 = Left "ppc64: misaligned code base"
  | otherwise = do
      enc <- maybe (Left "ppc64: unencodable instruction") Right (encodeProc is)
      let labelOffs = collectLabels is
          syms = Map.fromList
            (extras
              ++ [(l, base + fromIntegral off) | (l, off) <- labelOffs])
      code <- foldEitherStrict (step syms) (Right Map.empty) enc
      Right (Prog code syms)
  where
    step :: Map String Word64 -> Either String (Map Word64 Word8)
      -> (Int, PEnc) -> Either String (Map Word64 Word8)
    step syms acc (off, ew) = do
      m <- acc
      let site = base + fromIntegral off
      bytes <- case ew of
        PWord bs -> Right bs
        PReloc RK_REL24 sym tmpl -> case Map.lookup sym syms of
          Nothing -> Left ("ppc64: unresolved symbol " ++ sym)
          Just target -> resolveReloc RK_REL24 tmpl site target
        PReloc RK_TOC16_HA sym tmpl -> case Map.lookup sym syms of
          Nothing -> Left ("ppc64: unresolved symbol " ++ sym)
          Just target -> resolveReloc RK_TOC16_HA tmpl tocBase target
        PReloc RK_TOC16_LO_DS sym tmpl -> case Map.lookup sym syms of
          Nothing -> Left ("ppc64: unresolved symbol " ++ sym)
          Just target -> resolveReloc RK_TOC16_LO_DS tmpl tocBase target
        PReloc RK_TPREL16_HA sym _ ->
          Left ("ppc64: TLS relocation needs a thread pointer: " ++ sym)
        PReloc RK_TPREL16_LO sym _ ->
          Left ("ppc64: TLS relocation needs a thread pointer: " ++ sym)
        PReloc RK_GOT_TPREL16_DS sym _ ->
          Left ("ppc64: TLS relocation needs a thread pointer: " ++ sym)
        PReloc RK_REL24_NOTOC sym tmpl -> case Map.lookup sym syms of
          Nothing -> Left ("ppc64: unresolved symbol " ++ sym)
          Just target -> resolveReloc RK_REL24_NOTOC tmpl site target
        PReloc RK_TLSGD sym tmpl -> case Map.lookup sym syms of
          Nothing -> Left ("ppc64: unresolved symbol " ++ sym)
          Just target -> resolveReloc RK_TLSGD tmpl site target
        PReloc RK_GOT_TLSGD_HA sym tmpl -> case Map.lookup sym syms of
          Nothing -> Left ("ppc64: unresolved symbol " ++ sym)
          Just target -> resolveReloc RK_GOT_TLSGD_HA tmpl tocBase target
        PReloc RK_GOT_TLSGD_LO sym tmpl -> case Map.lookup sym syms of
          Nothing -> Left ("ppc64: unresolved symbol " ++ sym)
          Just target -> resolveReloc RK_GOT_TLSGD_LO tmpl tocBase target
        PReloc RK_GOT_TPREL_HA sym tmpl -> case Map.lookup sym syms of
          Nothing -> Left ("ppc64: unresolved symbol " ++ sym)
          Just target -> resolveReloc RK_GOT_TPREL_HA tmpl tocBase target
        PReloc RK_GOT_TPREL_LO_DS sym tmpl -> case Map.lookup sym syms of
          Nothing -> Left ("ppc64: unresolved symbol " ++ sym)
          Just target -> resolveReloc RK_GOT_TPREL_LO_DS tmpl tocBase target
        PReloc RK_JMP_SLOT sym _ ->
          Left ("ppc64: JMP_SLOT needs a dynamic loader: " ++ sym)
        PReloc RK_RELATIVE sym _ ->
          Left ("ppc64: RELATIVE needs a dynamic loader: " ++ sym)
        PReloc RK_IRELATIVE sym _ ->
          Left ("ppc64: IRELATIVE needs a dynamic loader: " ++ sym)
        PRelocPref RK_PCREL34 sym pref suff -> case Map.lookup sym syms of
          Nothing -> Left ("ppc64: unresolved symbol " ++ sym)
          Just target -> resolvePrefReloc pref suff site target
        PRelocPref RK_GOT_PCREL34 sym pref suff -> case Map.lookup sym syms of
          Nothing -> Left ("ppc64: unresolved symbol " ++ sym)
          Just target -> resolveGotPrefReloc pref suff site target
        PRelocPref _ sym _ _ ->
          Left ("ppc64: prefixed TOC relocation must be absolute: " ++ sym)
        PReloc RK_PCREL34 sym _ ->
          Left ("ppc64: PCREL34 needs a prefixed template pair: " ++ sym)
        PReloc RK_GOT_PCREL34 sym _ ->
          Left ("ppc64: GOT_PCREL34 needs a prefixed template pair: " ++ sym)
      let addrs = [site .. site + fromIntegral (length bytes - 1)]
      Right (insertBytes m (zip addrs bytes))

-- | Assemble @is@ at @base@ with a TOC base, a thread-pointer
-- (@%r13@) value and extra absolute symbols. @R_PPC64_REL24@ resolves
-- against labels then @extras@ (external PLT targets), the @RK_TOC16_*@
-- pair resolves against labels or @extras@ with @tocBase@ as the
-- relocation site, and the @RK_TPREL16_*@\/@RK_GOT_TPREL16_DS@ TLS
-- relocations resolve against labels or @extras@ with @tpBase@ as the
-- relocation site (See Note [PowerPC64 TLS thread-pointer
-- simulation]). Fails closed on unencodable instructions, dangling
-- symbols, misaligned or out-of-range relocations and misaligned bases.
loadProcFullTP :: Word64 -> Word64 -> Word64 -> [(String, Word64)] -> [PpcInstr]
  -> Either String Prog
loadProcFullTP base tocBase tpBase extras is
  | base `mod` 4 /= 0 = Left "ppc64: misaligned code base"
  | otherwise = do
      enc <- maybe (Left "ppc64: unencodable instruction") Right (encodeProc is)
      let labelOffs = collectLabels is
          syms = Map.fromList
            (extras
              ++ [(l, base + fromIntegral off) | (l, off) <- labelOffs])
      code <- foldEitherStrict (step syms) (Right Map.empty) enc
      Right (Prog code syms)
  where
    step :: Map String Word64 -> Either String (Map Word64 Word8)
      -> (Int, PEnc) -> Either String (Map Word64 Word8)
    step syms acc (off, ew) = do
      m <- acc
      let site = base + fromIntegral off
      bytes <- case ew of
        PWord bs -> Right bs
        PReloc RK_REL24 sym tmpl -> case Map.lookup sym syms of
          Nothing -> Left ("ppc64: unresolved symbol " ++ sym)
          Just target -> resolveReloc RK_REL24 tmpl site target
        PReloc RK_TOC16_HA sym tmpl -> case Map.lookup sym syms of
          Nothing -> Left ("ppc64: unresolved symbol " ++ sym)
          Just target -> resolveReloc RK_TOC16_HA tmpl tocBase target
        PReloc RK_TOC16_LO_DS sym tmpl -> case Map.lookup sym syms of
          Nothing -> Left ("ppc64: unresolved symbol " ++ sym)
          Just target -> resolveReloc RK_TOC16_LO_DS tmpl tocBase target
        PReloc RK_TPREL16_HA sym tmpl -> case Map.lookup sym syms of
          Nothing -> Left ("ppc64: unresolved symbol " ++ sym)
          Just target -> resolveReloc RK_TPREL16_HA tmpl tpBase target
        PReloc RK_TPREL16_LO sym tmpl -> case Map.lookup sym syms of
          Nothing -> Left ("ppc64: unresolved symbol " ++ sym)
          Just target -> resolveReloc RK_TPREL16_LO tmpl tpBase target
        PReloc RK_GOT_TPREL16_DS sym tmpl -> case Map.lookup sym syms of
          Nothing -> Left ("ppc64: unresolved symbol " ++ sym)
          Just target -> resolveReloc RK_GOT_TPREL16_DS tmpl tpBase target
        PReloc RK_REL24_NOTOC sym tmpl -> case Map.lookup sym syms of
          Nothing -> Left ("ppc64: unresolved symbol " ++ sym)
          Just target -> resolveReloc RK_REL24_NOTOC tmpl site target
        PReloc RK_TLSGD sym tmpl -> case Map.lookup sym syms of
          Nothing -> Left ("ppc64: unresolved symbol " ++ sym)
          Just target -> resolveReloc RK_TLSGD tmpl site target
        PReloc RK_GOT_TLSGD_HA sym tmpl -> case Map.lookup sym syms of
          Nothing -> Left ("ppc64: unresolved symbol " ++ sym)
          Just target -> resolveReloc RK_GOT_TLSGD_HA tmpl tocBase target
        PReloc RK_GOT_TLSGD_LO sym tmpl -> case Map.lookup sym syms of
          Nothing -> Left ("ppc64: unresolved symbol " ++ sym)
          Just target -> resolveReloc RK_GOT_TLSGD_LO tmpl tocBase target
        PReloc RK_GOT_TPREL_HA sym tmpl -> case Map.lookup sym syms of
          Nothing -> Left ("ppc64: unresolved symbol " ++ sym)
          Just target -> resolveReloc RK_GOT_TPREL_HA tmpl tocBase target
        PReloc RK_GOT_TPREL_LO_DS sym tmpl -> case Map.lookup sym syms of
          Nothing -> Left ("ppc64: unresolved symbol " ++ sym)
          Just target -> resolveReloc RK_GOT_TPREL_LO_DS tmpl tocBase target
        PRelocPref RK_GOT_PCREL34 sym pref suff -> case Map.lookup sym syms of
          Nothing -> Left ("ppc64: unresolved symbol " ++ sym)
          Just target -> resolveGotPrefReloc pref suff site target
        PReloc RK_JMP_SLOT sym _ ->
          Left ("ppc64: JMP_SLOT needs a dynamic loader: " ++ sym)
        PReloc RK_IRELATIVE sym _ ->
          Left ("ppc64: IRELATIVE needs a dynamic loader: " ++ sym)
        PReloc RK_RELATIVE sym _ ->
          Left ("ppc64: RELATIVE needs a dynamic loader: " ++ sym)
        PRelocPref RK_PCREL34 sym pref suff -> case Map.lookup sym syms of
          Nothing -> Left ("ppc64: unresolved symbol " ++ sym)
          Just target -> resolvePrefReloc pref suff site target
        PRelocPref _ sym _ _ ->
          Left ("ppc64: prefixed TOC relocation must be absolute: " ++ sym)
        PReloc RK_PCREL34 sym _ ->
          Left ("ppc64: PCREL34 needs a prefixed template pair: " ++ sym)
        PReloc RK_GOT_PCREL34 sym _ ->
          Left ("ppc64: GOT_PCREL34 needs a prefixed template pair: " ++ sym)
      let addrs = [site .. site + fromIntegral (length bytes - 1)]
      Right (insertBytes m (zip addrs bytes))

-- | Assemble several separately-authored objects (each a @(name,
-- instructions)@ pair) at successive @base@-relative addresses with one
-- shared symbol table: intra- and cross-object @R_PPC64_REL24@ branches
-- resolve statically while dangling targets stay symbolic for a later
-- link. Duplicate labels fail closed. @TOC16@\/TLS relocations need
-- their base registers (see 'loadProcFull'\/'loadProcFullTP'); only
-- @REL24@ and @PCREL34@ resolve here, modelling the multi-object
-- @ET_REL@ relocation link plus cross-module tail-call relaxation
-- (See Note [PowerPC64 TOC-to-PCREL relaxation]).
loadProcMulti :: Word64 -> [(String, [PpcInstr])] -> [(String, Word64)]
  -> Either String Prog
loadProcMulti base objs extras
  | base `mod` 4 /= 0 = Left "ppc64: misaligned code base"
  | null objs = Left "ppc64: no objects to link"
  | otherwise = do
      laid <- mapM layoutOne objs
      let sizes = [size | (_, _, size) <- laid]
          -- Total prefix offsets: 'scanl' yields one more element than
          -- 'sizes', so 'take (length sizes)' drops the total instead of
          -- the partial 'init' (which is safe here only because 'null objs'
          -- fails closed above; see INV-QUAL-004).
          starts = take (length sizes) (scanl (+) 0 sizes)
          shiftLabs (start, (_, labs, _)) =
            [(l, start + off) | (l, off) <- labs]
          labelOffs = concat (zipWith (curry shiftLabs) starts laid)
          dupes = [l | (l, _) <- labelOffs
                     , length (filter ((== l) . fst) labelOffs) > 1]
      case dupes of
        [] -> Right ()
        (d : _) -> Left ("ppc64: duplicate symbol " ++ d)
      let syms = Map.fromList
            (extras ++ [(l, base + fromIntegral off) | (l, off) <- labelOffs])
          shifted = concat
            [ [(start + off, ew) | (off, ew) <- enc]
            | (start, (enc, _, _)) <- zip starts laid]
      code <- foldEitherStrict (step syms) (Right Map.empty) shifted
      Right (Prog code syms)
  where
    layoutOne :: (String, [PpcInstr])
      -> Either String ([(Int, PEnc)], [(String, Int)], Int)
    layoutOne (_, is) = do
      enc <- maybe (Left "ppc64: unencodable instruction") Right (encodeProc is)
      let labs = collectLabels is
          size = sum [case ew of
                        PWord bs -> length bs
                        PReloc _ _ _ -> 4
                        PRelocPref _ _ _ _ -> 8
                     | (_, ew) <- enc]
      Right (enc, labs, size)
    step :: Map String Word64 -> Either String (Map Word64 Word8)
      -> (Int, PEnc) -> Either String (Map Word64 Word8)
    step syms acc (off, ew) = do
      m <- acc
      let site = base + fromIntegral off
      bytes <- case ew of
        PWord bs -> Right bs
        PReloc RK_REL24 sym tmpl -> case Map.lookup sym syms of
          Nothing -> Left ("ppc64: unresolved symbol " ++ sym)
          Just target -> resolveReloc RK_REL24 tmpl site target
        PReloc RK_PCREL34 sym _ ->
          Left ("ppc64: PCREL34 needs a prefixed template pair: " ++ sym)
        PReloc RK_GOT_PCREL34 sym _ ->
          Left ("ppc64: GOT_PCREL34 needs a prefixed template pair: " ++ sym)
        PReloc RK_REL24_NOTOC sym tmpl -> case Map.lookup sym syms of
          Nothing -> Left ("ppc64: unresolved symbol " ++ sym)
          Just target -> resolveReloc RK_REL24_NOTOC tmpl site target
        PReloc RK_TLSGD sym tmpl -> case Map.lookup sym syms of
          Nothing -> Left ("ppc64: unresolved symbol " ++ sym)
          Just target -> resolveReloc RK_TLSGD tmpl site target
        PReloc _ sym _ ->
          Left ("ppc64: object relocation needs a base register: " ++ sym)
        PRelocPref RK_PCREL34 sym pref suff -> case Map.lookup sym syms of
          Nothing -> Left ("ppc64: unresolved symbol " ++ sym)
          Just target -> resolvePrefReloc pref suff site target
        PRelocPref RK_GOT_PCREL34 sym pref suff -> case Map.lookup sym syms of
          Nothing -> Left ("ppc64: unresolved symbol " ++ sym)
          Just target -> resolveGotPrefReloc pref suff site target
        PRelocPref _ sym _ _ ->
          Left ("ppc64: prefixed object relocation needs a base: " ++ sym)
      let addrs = [site .. site + fromIntegral (length bytes - 1)]
      Right (insertBytes m (zip addrs bytes))

-- | Link-base-0 layout of a verified shared object for the dynamic
-- loader: raw @.text@ bytes, defined functions @(name, offset, size)@,
-- the @.got@\/@.plt@ link addresses with their bytes, and the dynamic
-- @.got@ relocations
-- (See Note [PowerPC64 dynamic shared objects] in Ppc64Elf64Writer).
data DynLayout = DynLayout
  { dynText :: ![Word8]
  , dynFuncs :: ![(String, Int, Int)]
  , dynGotAddr :: !Word64
  , dynGotBytes :: ![Word8]
  , dynPltAddr :: !Word64
  , dynPltBytes :: ![Word8]
  , dynRelas :: ![DynRela]
  } deriving (Eq, Show)

-- | Load a shared object at @base@: lay @.text@\/@.got@\/@.plt@ at @base@
-- plus their link-base-0 addresses and apply every dynamic relocation
-- through 'resolveDynReloc' (@RELATIVE@ rebases by @base@, @JMP_SLOT@
-- resolves against the defined functions and @externs@). Fails closed on
-- a misaligned base, an empty function table, duplicate symbols,
-- unaligned or out-of-@.got@ slots, @RELATIVE@ entries naming a symbol,
-- and unresolvable @JMP_SLOT@ symbols
-- (See Note [PowerPC64 dynamic shared objects] in Ppc64Elf64Writer).
loadProcDyn :: Word64 -> DynLayout -> [(String, Word64)] -> Either String Prog
loadProcDyn base lay externs
  | base `mod` 16 /= 0 = Left "ppc64: misaligned dynamic load base"
  | null (dynFuncs lay) = Left "ppc64: no dynamic functions to load"
  | otherwise = do
      let names = [n | (n, _, _) <- dynFuncs lay] ++ [n | (n, _) <- externs]
      -- Note [B3 Multi-Arch NCG Perf]
      -- Single-pass O(N log N) multi-arch NCG emission: every simulator
      -- in this slice replaces quadratic @(++)@\/'nub'\/'elem' scans and
      -- repeated chunk copying with strict 'Map'\/'Set' single-pass
      -- folds. Here the duplicate-symbol gate builds one 'Set'
      -- (O(N log N)) instead of the quadratic @length (nub names)@
      -- scan, and every loader fold below is an explicit total strict
      -- tail-recursive fold, so long procedure and memory images cannot
      -- pile up O(N) thunks.
      if length names /= Set.size (Set.fromList names)
        then Left "ppc64: duplicate dynamic symbol"
        else Right ()
      let textBase = base
          gotBase = base + dynGotAddr lay
          pltBase = base + dynPltAddr lay
          textSyms = [(n, textBase + fromIntegral off) | (n, off, _) <- dynFuncs lay]
          syms = Map.fromList (textSyms ++ externs)
      mem0 <- layBytes textBase (dynText lay)
      mem1 <- layBytes gotBase (dynGotBytes lay)
      mem2 <- layBytes pltBase (dynPltBytes lay)
      let mem = Map.unions [mem0, mem1, mem2]
      mem' <- foldEitherStrict (applyDyn gotBase syms) (Right mem) (dynRelas lay)
      Right (Prog mem' syms)
  where
    -- | Lay a byte image at an absolute address.
    layBytes :: Word64 -> [Word8] -> Either String (Map Word64 Word8)
    layBytes at bytes = Right (Map.fromList
      (zip [at ..] bytes))
    -- | Apply one dynamic relocation to the loaded image.
    applyDyn :: Word64 -> Map String Word64 -> Either String (Map Word64 Word8)
      -> DynRela -> Either String (Map Word64 Word8)
    applyDyn gotBase syms acc (DynRela off kind sym addend) = do
      m <- acc
      let gotLen = length (dynGotBytes lay)
      if off `mod` 8 /= 0
        then Left "ppc64: dynamic slot unaligned"
        else Right ()
      if off < 0 || off + 8 > gotLen
        then Left "ppc64: dynamic slot outside .got"
        else Right ()
      val <- case kind of
        RK_RELATIVE ->
          if null sym
            then resolveDynReloc kind base addend
            else Left "ppc64: RELATIVE rela with nonzero symbol"
        RK_JMP_SLOT ->
          case Map.lookup sym syms of
            Just addr -> resolveDynReloc kind base addr
            Nothing -> Left ("ppc64: unresolved dynamic symbol " ++ sym)
        RK_REL24 ->
          Left "ppc64: static REL24 in dynamic section"
        RK_TOC16_HA ->
          Left "ppc64: static TOC16_HA in dynamic section"
        RK_TOC16_LO_DS ->
          Left "ppc64: static TOC16_LO_DS in dynamic section"
        RK_PCREL34 ->
          Left "ppc64: static PCREL34 in dynamic section"
        RK_GOT_PCREL34 ->
          Left "ppc64: static GOT_PCREL34 in dynamic section"
        RK_TPREL16_HA ->
          Left "ppc64: static TPREL16_HA in dynamic section"
        RK_TPREL16_LO ->
          Left "ppc64: static TPREL16_LO in dynamic section"
        RK_GOT_TPREL16_DS ->
          Left "ppc64: static GOT_TPREL16_DS in dynamic section"
        RK_REL24_NOTOC ->
          Left "ppc64: static REL24_NOTOC in dynamic section"
        RK_TLSGD ->
          Left "ppc64: static TLSGD in dynamic section"
        RK_GOT_TLSGD_HA ->
          Left "ppc64: static GOT_TLSGD_HA in dynamic section"
        RK_GOT_TLSGD_LO ->
          Left "ppc64: static GOT_TLSGD_LO in dynamic section"
        RK_GOT_TPREL_HA ->
          Left "ppc64: static GOT_TPREL_HA in dynamic section"
        RK_GOT_TPREL_LO_DS ->
          Left "ppc64: static GOT_TPREL_LO_DS in dynamic section"
        RK_IRELATIVE ->
          Left "ppc64: IRELATIVE belongs in .rela.plt (see loadProcDynIFunc)"
      Right (insertBytes
        m (zip [gotBase + fromIntegral off ..] (leBytes val)))
    -- | Little-endian bytes of a 64-bit word.
    leBytes :: Word64 -> [Word8]
    leBytes v = [fromIntegral ((v `shiftR` (8 * k)) .&. 0xFF) | k <- [0 .. 7]]

-- | Load two shared objects modelling one cross-DSO link: the
-- provider at @baseA@ (which must need no imports) and the consumer at
-- @baseB@ whose @bindNames@ imports resolve against the provider's
-- exports. Fails closed when a bound name is missing from the provider,
-- when a consumer import is left unbound, or when either image fails
-- its own 'loadProcDyn' validation
-- (See Note [PowerPC64 dynamic shared objects] in Ppc64Elf64Writer).
loadProcDyn2 :: Word64 -> DynLayout -> Word64 -> DynLayout -> [String]
  -> Either String Prog
loadProcDyn2 baseA layA baseB layB bindNames = do
  progA <- loadProcDyn baseA layA []
  externs <- mapM (bindOne progA) bindNames
  progB <- loadProcDyn baseB layB externs
  Right (Prog (Map.union (progCode progB) (progCode progA))
    (Map.union (progSyms progB) (progSyms progA)))
  where
    bindOne :: Prog -> String -> Either String (String, Word64)
    bindOne prog n = case Map.lookup n (progSyms prog) of
      Just addr -> Right (n, addr)
      Nothing -> Left ("ppc64: cross-DSO unresolved import " ++ n)

-- | Load three shared objects modelling a two-edge cross-DSO link: the
-- provider at @baseA@ (which must need no imports), the middle at
-- @baseB@ whose @bindsB@ imports resolve against the provider, and the
-- consumer at @baseC@ whose @bindsC@ imports resolve against the union
-- of the provider and middle exports. Fails closed when a bound name is
-- missing, when an import is left unbound, or when any image fails its
-- own 'loadProcDyn' validation
-- (See Note [PowerPC64 dynamic shared objects] in Ppc64Elf64Writer).
loadProcDyn3 :: Word64 -> DynLayout -> Word64 -> DynLayout -> Word64 -> DynLayout
  -> [String] -> [String] -> Either String Prog
loadProcDyn3 baseA layA baseB layB baseC layC bindsB bindsC = do
  progA <- loadProcDyn baseA layA []
  externsB <- mapM (bindOne progA "middle") bindsB
  progB <- loadProcDyn baseB layB externsB
  let scopeBC = Prog (Map.union (progCode progB) (progCode progA))
        (Map.union (progSyms progB) (progSyms progA))
  externsC <- mapM (bindOne scopeBC "consumer") bindsC
  progC <- loadProcDyn baseC layC externsC
  Right (Prog
    (Map.unions [progCode progC, progCode progB, progCode progA])
    (Map.unions [progSyms progC, progSyms progB, progSyms progA]))
  where
    bindOne :: Prog -> String -> String -> Either String (String, Word64)
    bindOne prog who n = case Map.lookup n (progSyms prog) of
      Just addr -> Right (n, addr)
      Nothing -> Left ("ppc64: cross-DSO unresolved import " ++ n
        ++ " for " ++ who)

-- | Load a shared object at @base@ and then apply GNU IFUNC @.rela.plt@
-- entries: every entry must carry @RK_IRELATIVE@ with an empty symbol,
-- and its link-base-0 resolver addend must lie inside the loaded
-- @.text@ image ('checkIfuncResolver'); the loader writes
-- @base + addend@ into the GOT slot. Anything else fails closed
-- (See Note [PowerPC64 ELFv2 GNU IFUNC resolvers] in
-- Ppc64BinaryEncode).
loadProcDynIFunc :: Word64 -> DynLayout -> [(String, Word64)] -> [DynRela]
  -> Either String Prog
loadProcDynIFunc base lay externs ifuncs = do
  prog <- loadProcDyn base lay externs
  let gotBase = base + dynGotAddr lay
      textLen = fromIntegral (length (dynText lay)) :: Word64
      gotLen = length (dynGotBytes lay)
  mem' <- foldEitherStrict (applyOne gotBase textLen gotLen) (Right (progCode prog)) ifuncs
  Right (prog { progCode = mem' })
  where
    applyOne :: Word64 -> Word64 -> Int -> Either String (Map Word64 Word8)
      -> DynRela -> Either String (Map Word64 Word8)
    applyOne gotBase textLen gotLen acc (DynRela off kind sym addend) = do
      m <- acc
      if kind == RK_IRELATIVE
        then Right ()
        else Left "ppc64: only IRELATIVE applies to .rela.plt"
      if null sym
        then Right ()
        else Left "ppc64: IRELATIVE rela with nonzero symbol"
      if off `mod` 8 /= 0
        then Left "ppc64: IFUNC slot unaligned"
        else Right ()
      if off < 0 || off + 8 > gotLen
        then Left "ppc64: IFUNC slot outside .got"
        else Right ()
      checkIfuncResolver addend textLen
      target <- resolveDynReloc RK_IRELATIVE base addend
      Right (insertBytes
        m (zip [gotBase + fromIntegral off ..] (leBytes target)))
    -- | Little-endian bytes of a 64-bit word.
    leBytes :: Word64 -> [Word8]
    leBytes v = [fromIntegral ((v `shiftR` (8 * k)) .&. 0xFF) | k <- [0 .. 7]]

-- | Enforce the ELFv2 cross-DSO call nop-slot rule on one kernel: every
-- @PBL@ targeting a @plt@-prefixed stub must be followed (past labels
-- and comments) by @PNOP@, the slot the linker rewrites to the @LD %r2@
-- TOC restore on a local bind. A cross-DSO @bl sym\@plt@ followed by
-- anything else fails closed
-- (See Note [PowerPC64 quadword atomics and barriers] in
-- Ppc64BinaryEncode).
checkPltNopSlots :: [PpcInstr] -> Either String ()
checkPltNopSlots = go
  where
    go :: [PpcInstr] -> Either String ()
    go [] = Right ()
    go (PBL l : rest)
      | "plt" `isPrefixOf` l = case skipMeta rest of
          (PNOP : _) -> go rest
          _ -> Left
            ("ppc64: non-nop instruction after cross-DSO bl call " ++ l)
      | otherwise = go rest
    go (_ : rest) = go rest
    skipMeta :: [PpcInstr] -> [PpcInstr]
    skipMeta (PLabel _ : xs) = skipMeta xs
    skipMeta (PComment _ : xs) = skipMeta xs
    skipMeta xs = xs

-- | Look up an entry label.
entryAddr :: Prog -> String -> Maybe Word64
entryAddr prog l = Map.lookup l (progSyms prog)

-- | Signed 64-bit view of a register for compare\/divide logic.
sx64 :: Word64 -> Int64
sx64 = fromIntegral

-- | Binary IEEE-754 double operation over two FPRs' raw bits.
-- | Lane-wise VSX double-precision add over raw 64-bit lane patterns,
-- bit-for-bit through host double round trips.
vadd :: Word64 -> Word64 -> Word64
vadd x y = castDoubleToWord64
  (castWord64ToDouble x + castWord64ToDouble y)

-- | Lane-wise VSX double-precision multiply over raw 64-bit lane
-- patterns, bit-for-bit through host double round trips.
vmul :: Word64 -> Word64 -> Word64
vmul x y = castDoubleToWord64
  (castWord64ToDouble x * castWord64ToDouble y)

-- | Lane-wise VSX double-precision fused multiply-add over raw 64-bit
-- lane patterns: two host roundings (multiply, then add), pinned
-- differentially (See Note [PowerPC64 VSX permute/compare/FMA] in
-- Ppc64BinaryEncode).
vfma :: Word64 -> Word64 -> Word64 -> Word64
vfma x y z = castDoubleToWord64
  (castWord64ToDouble x * castWord64ToDouble y + castWord64ToDouble z)

-- | Lane-wise VSX ordered greater-or-equal compare over raw 64-bit lane
-- patterns: all-ones when the lane comparison holds on non-@NaN@
-- doubles, zero otherwise.
vcmpge :: Word64 -> Word64 -> Word64
vcmpge x y =
  let a = castWord64ToDouble x
      b = castWord64ToDouble y
  in if not (isNaN a) && not (isNaN b) && a >= b
    then 0xFFFFFFFFFFFFFFFF
    else 0

-- | VSX byte permute: the @(lo, hi)@ pair of the source holds sixteen
-- bytes @(b0 .. b15)@ (byte 0 least significant) and the sixteen bytes
-- of the selector choose the result byte as @src (sel mod 16)@
-- (See Note [PowerPC64 VSX byte permute] in Ppc64BinaryEncode).
xperm :: Word64 -> Word64 -> Word64 -> Word64 -> (Word64, Word64)
xperm slo shi clo chi = (lo, hi)
  where
    src :: Int -> Word64
    src i = ((if i < 8 then slo else shi) `shiftR` (8 * (i `mod` 8))) .&. 0xFF
    sel :: Int -> Int
    sel i = fromIntegral
      ((((if i < 8 then clo else chi) `shiftR` (8 * (i `mod` 8))) .&. 0xFF) :: Word64)
    byte :: Int -> Word64
    byte i = src (sel i `mod` 16)
    lo = foldStrict (\acc i -> acc .|. (byte i `shiftL` (8 * i))) 0 [0 .. 7]
    hi = foldStrict (\acc i -> acc .|. (byte (i + 8) `shiftL` (8 * i))) 0 [0 .. 7]

-- | Slice 12 @bf16@ lane @k@ (0..3) of a 64-bit VSR half: bits
-- @[16k, 16k+16)@ (See Note [PowerPC64 Slice 12 VSX BF16 SIMD] in
-- Ppc64BinaryEncode).
bf16Lane :: Word64 -> Int -> Word16
bf16Lane w k = fromIntegral ((w `shiftR` (16 * k)) .&. 0xFFFF)

-- | Slice 12 @f32@ lane @k@ (0..1) of a 64-bit VSR half (See Note
-- [PowerPC64 Slice 12 VSX BF16 SIMD] in Ppc64BinaryEncode).
f32Lane :: Word64 -> Int -> Float
f32Lane w k =
  castWord32ToFloat (fromIntegral ((w `shiftR` (32 * k)) .&. 0xFFFFFFFF))

-- | Slice 12 packing of two @f32@ lanes into one 64-bit VSR half (lane
-- 0 low) (See Note [PowerPC64 Slice 12 VSX BF16 SIMD] in
-- Ppc64BinaryEncode).
packF32 :: Float -> Float -> Word64
packF32 lo hi = (fromIntegral (castFloatToWord32 hi) `shiftL` 32)
  .|. fromIntegral (castFloatToWord32 lo)

fop :: Int -> Int -> (Double -> Double -> Double) -> Cpu -> Double
fop a b f cpu =
  f (castWord64ToDouble (readFReg cpu a)) (castWord64ToDouble (readFReg cpu b))

-- | Set condition-register field @bf@ to @LT=8\/GT=4\/EQ=2@ (@SO=0@).
setCr :: Cpu -> Int -> Word64 -> Word64 -> Cpu
setCr cpu bf a b =
  let f = case compare (sx64 a) (sx64 b) of
        LT -> 8
        GT -> 4
        EQ -> 2
      sh = 4 * (7 - bf)
      cleared = cpuCr cpu .&. complement (0xF `shiftL` sh)
  in cpu{cpuCr = cleared .|. (f `shiftL` sh)}

-- | Set condition-register field 0 to @bits@ (store-conditional
-- outcome: @EQ=1@ on success, all clear on failure).
setCr0 :: Cpu -> Word32 -> Cpu
setCr0 cpu bits =
  let cleared = cpuCr cpu .&. complement (0xF `shiftL` 28)
  in cpu{cpuCr = cleared .|. (bits `shiftL` 28)}

-- | Clear the load-reserve reservation (any ordinary store does this).
clearRsv :: Cpu -> Cpu
clearRsv cpu = cpu{cpuRsv = Nothing}

-- | Indexed effective address: @base + index@ with @RA=0@ meaning
-- literal zero.
idxEA :: Cpu -> Int -> Int -> Word64
idxEA cpu a b =
  (if a == 0 then 0 else readReg cpu a) + readReg cpu b

-- | Set condition-register field @bf@ to the @FCMPU@ result:
-- @LT=8\/GT=4\/EQ=2@, or unordered @UN=1@ when either operand is @NaN@.
setCrFpu :: Cpu -> Int -> Double -> Double -> Cpu
setCrFpu cpu bf a b =
  let f
        | isNaN a || isNaN b = 1
        | a < b = 8
        | a > b = 4
        | otherwise = 2
      sh = 4 * (7 - bf)
      cleared = cpuCr cpu .&. complement (0xF `shiftL` sh)
  in cpu{cpuCr = cleared .|. (f `shiftL` sh)}

-- | Test condition-register bit @bi@ (@bi = 4*bf+bit@).
crBit :: Cpu -> Int -> Bool
crBit cpu bi =
  let bf = bi `div` 4
      bit = bi `mod` 4
      f = (cpuCr cpu `shiftR` (4 * (7 - bf))) .&. 0xF
  in ((f `shiftR` (3 - bit)) .&. 1) == 1

-- | Run from @entry@ with the given register file and stack pointer.
-- @LR@ starts at the sentinel; branching there finishes the run.
runProc :: Prog -> Word64 -> [(Int, Word64)] -> Word64 -> Int
  -> Either String Cpu
runProc prog entry regs sp fuel = runProcF prog entry regs [] sp fuel

-- | Run from @entry@ with general and floating-point register files.
runProcF :: Prog -> Word64 -> [(Int, Word64)] -> [(Int, Word64)] -> Word64
  -> Int -> Either String Cpu
runProcF prog entry regs fregs sp fuel =
  runProcFMem prog entry regs fregs [] sp fuel

-- | Run with a preloaded 64-bit little-endian data image (@mem@ maps
-- addresses to doublewords, e.g. TOC slots and their targets).
runProcFMem :: Prog -> Word64 -> [(Int, Word64)] -> [(Int, Word64)]
  -> [(Word64, Word64)] -> Word64 -> Int -> Either String Cpu
runProcFMem prog entry regs fregs mem sp fuel = go cpu0 fuel
  where
    cpu0 = (initCpu{cpuPc = entry})
      { cpuR = Map.fromList ((1, sp) : regs)
      , cpuF = Map.fromList fregs
      , cpuLr = sentinelLr
      , cpuMem = foldStrict storeWord Map.empty mem
      }
    storeWord :: Mem -> (Word64, Word64) -> Mem
    storeWord m (a, v) = foldStrict
      (\m' k -> Map.insert (a + k)
        (fromIntegral ((v `shiftR` (8 * fromIntegral k)) .&. 0xFF)) m')
      m
      [0 .. 7]
    go :: Cpu -> Int -> Either String Cpu
    go cpu n
      | n <= 0 = Left "ppc64: fuel exhausted"
      | otherwise = case stepCpu prog cpu of
          Left e -> Left e
          Right (cpu', done) -> if done then Right cpu' else go cpu' (n - 1)

-- | Run with a preloaded 64-bit little-endian data image while
-- tracking the stack span: returns the final CPU, the lowest @%r1@
-- value observed after entry (the stack low-water mark, proving a
-- bounded stack height for tail-call loops), and the executed step
-- count (proving the iteration count). The low-water mark starts at
-- the entry @%r1@ and only moves down.
-- (See Note [PowerPC64 ELFv2 tail-call sibcalls] in
-- Ppc64BinaryEncode.)
runProcFMemSpan :: Prog -> Word64 -> [(Int, Word64)] -> [(Int, Word64)]
  -> [(Word64, Word64)] -> Word64 -> Int
  -> Either String (Cpu, Word64, Int)
runProcFMemSpan prog entry regs fregs mem sp fuel = go cpu0 fuel sp 0
  where
    cpu0 = (initCpu{cpuPc = entry})
      { cpuR = Map.fromList ((1, sp) : regs)
      , cpuF = Map.fromList fregs
      , cpuLr = sentinelLr
      , cpuMem = foldStrict storeWord Map.empty mem
      }
    storeWord :: Mem -> (Word64, Word64) -> Mem
    storeWord m (a, v) = foldStrict
      (\m' k -> Map.insert (a + k)
        (fromIntegral ((v `shiftR` (8 * fromIntegral k)) .&. 0xFF)) m')
      m
      [0 .. 7]
    go :: Cpu -> Int -> Word64 -> Int -> Either String (Cpu, Word64, Int)
    go cpu n lo steps
      | n <= 0 = Left "ppc64: fuel exhausted"
      | otherwise = case stepCpu prog cpu of
          Left e -> Left e
          Right (cpu', done) ->
            let lo' = min lo (readReg cpu' 1)
                steps' = steps + 1
            in if done then Right (cpu', lo', steps') else go cpu' (n - 1) lo' steps'

-- | One step. The 'Bool' is 'True' when the run finished.
stepCpu :: Prog -> Cpu -> Either String (Cpu, Bool)
stepCpu prog cpu = do
  let pc = cpuPc cpu
  op <- decodeAt (progCode prog) pc
  cpu' <- execOp op cpu
  if cpuPc cpu' == sentinelLr
    then Right (cpu', True)
    else Right (cpu', False)

-- | Execute one decoded operation; @cpuPc@ is advanced by 4 unless the
-- operation sets it itself.
execOp :: MicroOp -> Cpu -> Either String Cpu
execOp op cpu = case op of
  MAddi t a si ->
    let base = if a == 0 then 0 else readReg cpu a
    in Right (advance (writeReg cpu t (base + fromIntegral si)))
  MAddis t a si ->
    let base = if a == 0 then 0 else readReg cpu a
        u = fromIntegral (si .&. 0xFFFF) :: Word32
        imm = fromIntegral (fromIntegral (u `shiftL` 16) :: Int32) :: Word64
    in Right (advance (writeReg cpu t (base + imm)))
  MOri t s ui ->
    Right (advance (writeReg cpu t (readReg cpu s .|. fromIntegral ui)))
  MOris t s ui ->
    Right (advance (writeReg cpu t
      (readReg cpu s .|. (fromIntegral ui `shiftL` 16))))
  MAdd t a b ->
    Right (advance (writeReg cpu t (readReg cpu a + readReg cpu b)))
  MSubf t a b ->
    Right (advance (writeReg cpu t (readReg cpu b - readReg cpu a)))
  MMulld t a b ->
    let v = fromIntegral (sx64 (readReg cpu a) * sx64 (readReg cpu b)) :: Word64
    in Right (advance (writeReg cpu t v))
  MDivd t a b ->
    let x = sx64 (readReg cpu a)
        y = sx64 (readReg cpu b)
    in if y == 0
      then Left "ppc64: division by zero"
      else if x == minBound && y == -1
        then Right (advance (writeReg cpu t (fromIntegral (minBound :: Int64))))
        else Right (advance (writeReg cpu t (fromIntegral (x `quot` y))))
  MAnd t s b ->
    Right (advance (writeReg cpu t (readReg cpu s .&. readReg cpu b)))
  MOr t s b ->
    Right (advance (writeReg cpu t (readReg cpu s .|. readReg cpu b)))
  MXor t s b ->
    Right (advance (writeReg cpu t (readReg cpu s `xor` readReg cpu b)))
  MSld t s b ->
    let n = fromIntegral ((readReg cpu b) .&. 63) :: Int
    in Right (advance (writeReg cpu t (readReg cpu s `shiftL` n)))
  MSrd t s b ->
    let n = fromIntegral ((readReg cpu b) .&. 63) :: Int
    in Right (advance (writeReg cpu t (readReg cpu s `shiftR` n)))
  MSrad t s b ->
    let n = fromIntegral ((readReg cpu b) .&. 127) :: Int
        x = sx64 (readReg cpu s)
        v = if n >= 64
          then if x < 0 then maxBound else 0
          else fromIntegral (x `shiftR` n) :: Word64
    in Right (advance (writeReg cpu t v))
  MLd t a d ->
    let base = if a == 0 then 0 else readReg cpu a
        ea = base + fromIntegral d
    in Right (advance (writeReg cpu t (readMem64 cpu ea)))
  MStd s a d ->
    let base = if a == 0 then 0 else readReg cpu a
        ea = base + fromIntegral d
    in Right (advance (clearRsv (writeMem64 cpu ea (readReg cpu s))))
  MStdu s a d ->
    let ea = readReg cpu a + fromIntegral d
    in Right (advance (clearRsv (writeReg (writeMem64 cpu ea (readReg cpu s)) a ea)))
  MLfd t a d ->
    let base = if a == 0 then 0 else readReg cpu a
        ea = base + fromIntegral d
    in Right (advance (writeFReg cpu t (readMem64 cpu ea)))
  MStfd s a d ->
    let base = if a == 0 then 0 else readReg cpu a
        ea = base + fromIntegral d
    in Right (advance (clearRsv (writeMem64 cpu ea (readFReg cpu s))))
  MPldPc t d ->
    let ea = fromIntegral (toInteger (cpuPc cpu) + toInteger d) :: Word64
    in Right (advance8 (writeReg cpu t (readMem64 cpu ea)))
  MPstPc s d ->
    let ea = fromIntegral (toInteger (cpuPc cpu) + toInteger d) :: Word64
    in Right (advance8 (clearRsv (writeMem64 cpu ea (readReg cpu s))))
  MPldWaPc t d ->
    let ea = fromIntegral (toInteger (cpuPc cpu) + toInteger d) :: Word64
        v = fromIntegral (fromIntegral (readMem32 cpu ea) :: Int32) :: Word64
    in Right (advance8 (writeReg cpu t v))
  MLwarx t a b -> do
    let ea = idxEA cpu a b
    if ea `mod` 4 /= 0
      then Left "ppc64: unaligned load-reserve address"
      else Right ()
    let v = fromIntegral (readMem32 cpu ea) :: Word64
    Right (advance ((writeReg cpu t v){cpuRsv = Just (ea, 4)}))
  MLdarx t a b -> do
    let ea = idxEA cpu a b
    if ea `mod` 8 /= 0
      then Left "ppc64: unaligned load-reserve address"
      else Right ()
    Right (advance ((writeReg cpu t (readMem64 cpu ea)){cpuRsv = Just (ea, 8)}))
  MStwcx s a b -> do
    let ea = idxEA cpu a b
    if ea `mod` 4 /= 0
      then Left "ppc64: unaligned store-conditional address"
      else Right ()
    let ok = cpuRsv cpu == Just (ea, 4)
        cpu1 = if ok
          then writeMem32 cpu ea (fromIntegral (readReg cpu s))
          else cpu
    Right (advance ((setCr0 cpu1 (if ok then 2 else 0)){cpuRsv = Nothing}))
  MStdcx s a b -> do
    let ea = idxEA cpu a b
    if ea `mod` 8 /= 0
      then Left "ppc64: unaligned store-conditional address"
      else Right ()
    let ok = cpuRsv cpu == Just (ea, 8)
        cpu1 = if ok
          then writeMem64 cpu ea (readReg cpu s)
          else cpu
    Right (advance ((setCr0 cpu1 (if ok then 2 else 0)){cpuRsv = Nothing}))
  MLqarx t a b -> do
    let ea = idxEA cpu a b
    if ea `mod` 16 /= 0
      then Left "ppc64: unaligned quadword-reserve address"
      else Right ()
    let (lo, hi) = readMem128 cpu ea
        cpu1 = writeReg (writeReg cpu t lo) (t + 1) hi
    Right (advance (cpu1{cpuRsv = Just (ea, 16)}))
  MStqcx s a b -> do
    let ea = idxEA cpu a b
    if ea `mod` 16 /= 0
      then Left "ppc64: unaligned quadword-conditional address"
      else Right ()
    let ok = cpuRsv cpu == Just (ea, 16)
        cpu1 = if ok
          then writeMem128 cpu ea (readReg cpu s, readReg cpu (s + 1))
          else cpu
    Right (advance ((setCr0 cpu1 (if ok then 2 else 0)){cpuRsv = Nothing}))
  MLxv t a d -> do
    let base = if a == 0 then 0 else readReg cpu a
        ea = base + fromIntegral d
    if ea `mod` 16 /= 0
      then Left "ppc64: unaligned VSX quadword address"
      else Right ()
    Right (advance (writeVReg cpu t (readMem128 cpu ea)))
  MStxv s a d -> do
    let base = if a == 0 then 0 else readReg cpu a
        ea = base + fromIntegral d
    if ea `mod` 16 /= 0
      then Left "ppc64: unaligned VSX quadword address"
      else Right ()
    Right (advance (clearRsv (writeMem128 cpu ea (readVReg cpu s))))
  MXvadddp t a b ->
    let (alo, ahi) = readVReg cpu a
        (blo, bhi) = readVReg cpu b
    in Right (advance (writeVReg cpu t (vadd alo blo, vadd ahi bhi)))
  MXvmuldp t a b ->
    let (alo, ahi) = readVReg cpu a
        (blo, bhi) = readVReg cpu b
    in Right (advance (writeVReg cpu t (vmul alo blo, vmul ahi bhi)))
  MXxlxor t a b ->
    let (alo, ahi) = readVReg cpu a
        (blo, bhi) = readVReg cpu b
    in Right (advance (writeVReg cpu t (alo `xor` blo, ahi `xor` bhi)))
  MXxpermdi t a b dm ->
    let (alo, ahi) = readVReg cpu a
        (blo, bhi) = readVReg cpu b
        lo = if dm .&. 1 == 0 then alo else blo
        hi = if dm .&. 2 == 0 then ahi else bhi
    in Right (advance (writeVReg cpu t (lo, hi)))
  MXvmaddadp t a b ->
    let (alo, ahi) = readVReg cpu a
        (blo, bhi) = readVReg cpu b
        (tlo, thi) = readVReg cpu t
    in Right (advance (writeVReg cpu t
      (vfma alo blo tlo, vfma ahi bhi thi)))
  MXvcmpgedp t a b ->
    let (alo, ahi) = readVReg cpu a
        (blo, bhi) = readVReg cpu b
    in Right (advance (writeVReg cpu t (vcmpge alo blo, vcmpge ahi bhi)))
  MXxperm t a b ->
    let (alo, ahi) = readVReg cpu a
        (blo, bhi) = readVReg cpu b
    in Right (advance (writeVReg cpu t (xperm alo ahi blo bhi)))
  MXvbf16ger2 t a b ->
    let (alo, _) = readVReg cpu a
        (blo, _) = readVReg cpu b
        (tlo, thi) = readVReg cpu t
        upd k ew = f32Lane ew (k `mod` 2)
          + bf16BitsToFloat (bf16Lane alo k) * bf16BitsToFloat (bf16Lane blo k)
        nlo = packF32 (upd 0 tlo) (upd 1 tlo)
        nhi = packF32 (upd 2 thi) (upd 3 thi)
    in Right (advance (writeVReg cpu t (nlo, nhi)))
  MXvcvbf16spn t b ->
    let (blo, _) = readVReg cpu b
        nlo = packF32
          (bf16BitsToFloat (bf16Lane blo 0))
          (bf16BitsToFloat (bf16Lane blo 1))
    in Right (advance (writeVReg cpu t (nlo, 0)))
  MLwsync -> Right (advance cpu)
  MHwsync -> Right (advance cpu)
  MIsync -> Right (advance cpu)
  MPopcntd t s ->
    Right (advance (writeReg cpu t (fromIntegral (popCount (readReg cpu s)))))
  MCnttzd t s ->
    Right (advance (writeReg cpu t
      (fromIntegral (countTrailingZeros (readReg cpu s)))))
  MCnttzw t s ->
    let w32 = fromIntegral (readReg cpu s .&. 0xFFFFFFFF) :: Word32
    in Right (advance (writeReg cpu t
      (fromIntegral (countTrailingZeros w32))))
  MBpermd t a b ->
    Right (advance (writeReg cpu t
      (bpermdRef (readReg cpu a) (readReg cpu b))))
  MFrsp t b ->
    let d = castWord64ToDouble (readFReg cpu b)
    in Right (advance (writeFReg cpu t
      (castDoubleToWord64 (float2Double (double2Float d)))))
  MFctiwz t b -> do
    let d = castWord64ToDouble (readFReg cpu b)
    if isNaN d || isInfinite d
      then Left "ppc64: FCTIWZ of NaN or infinity"
      else Right ()
    if d >= 2147483648.0 || d < -2147483648.0
      then Left "ppc64: FCTIWZ out of int32 range"
      else Right ()
    let v = fromIntegral (fromIntegral (truncate d :: Int32) :: Word32) :: Word64
    Right (advance (writeFReg cpu t v))
  MMfvsrd t f -> Right (advance (writeReg cpu t (readFReg cpu f)))
  MMtvsrd f s -> Right (advance (writeFReg cpu f (readReg cpu s)))
  MMtvsrws t s ->
    let w = readReg cpu s .&. 0xFFFFFFFF
        v = w .|. (w `shiftL` 32)
    in Right (advance (writeVReg cpu t (v, v)))
  MMtctr s -> Right (advance cpu{cpuCtr = readReg cpu s})
  MBctr link ->
    let target = cpuCtr cpu
    in if link
      then Right cpu{cpuPc = target, cpuLr = cpuPc cpu + 4}
      else Right cpu{cpuPc = target}
  MFadd t a b -> Right (advance (writeFReg cpu t
    (castDoubleToWord64 (fop a b (+) cpu))))
  MFsub t a b -> Right (advance (writeFReg cpu t
    (castDoubleToWord64 (fop a b (-) cpu))))
  MFmul t a b -> Right (advance (writeFReg cpu t
    (castDoubleToWord64 (fop a b (*) cpu))))
  MFdiv t a b -> Right (advance (writeFReg cpu t
    (castDoubleToWord64 (fop a b (/) cpu))))
  MFcmpu bf a b -> Right (advance
    (setCrFpu cpu bf (castWord64ToDouble (readFReg cpu a))
      (castWord64ToDouble (readFReg cpu b))))
  MFcfid t b ->
    let v = fromIntegral (sx64 (readFReg cpu b)) :: Double
    in Right (advance (writeFReg cpu t (castDoubleToWord64 v)))
  MFctidz t b -> do
    let d = castWord64ToDouble (readFReg cpu b)
    if isNaN d || isInfinite d
      then Left "ppc64: FCTIDZ of NaN or infinity"
      else Right ()
    -- Below @2^63@ every finite double truncates into @int64@ range;
    -- hardware leaves the out-of-range result undefined, so fail closed.
    if d >= 9223372036854775808.0 || d < -9223372036854775808.0
      then Left "ppc64: FCTIDZ out of int64 range"
      else Right ()
    let v = fromIntegral (truncate d :: Integer) :: Word64
    Right (advance (writeFReg cpu t v))
  MCmpd bf a b -> Right (advance (setCr cpu bf (readReg cpu a) (readReg cpu b)))
  MBc bo bi target ->
    if bo /= 4 && bo /= 12 && bo /= 20
      then Left "ppc64: unsupported BC BO"
      else if bo == 20 || (bo == 12 && crBit cpu bi) || (bo == 4 && not (crBit cpu bi))
        then Right cpu{cpuPc = target}
        else Right (advance cpu)
  MB target link ->
    if link
      then Right cpu{cpuPc = target, cpuLr = cpuPc cpu + 4}
      else Right cpu{cpuPc = target}
  MBlr -> Right cpu{cpuPc = cpuLr cpu}
  MMflr t -> Right (advance (writeReg cpu t (cpuLr cpu)))
  MMtlr s -> Right (advance cpu{cpuLr = readReg cpu s})
  where
    advance :: Cpu -> Cpu
    advance c = c{cpuPc = cpuPc c + 4}
    -- | Prefixed pairs occupy two words.
    advance8 :: Cpu -> Cpu
    advance8 c = c{cpuPc = cpuPc c + 8}
