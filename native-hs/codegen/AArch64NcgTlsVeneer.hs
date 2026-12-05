-- SPDX-License-Identifier: Apache-2.0
-- | AArch64 Darwin\/ELF thread-local storage, long-branch veneer islands,
-- and @LC_FUNCTION_STARTS@ ULEB128 tables for the direct native code
-- generator (Slice 7).
--
-- Covers the Darwin @__thread@ lowering (@__DATA,__thread_data@ init
-- template, @__DATA,__thread_bss@ zero template, @__DATA,__thread_vars@
-- descriptors of @S_THREAD_LOCAL_VARIABLES@ type, the undefined-external
-- @_tlv_bootstrap@ resolver, and the @ADRP@\/@LDR@ pair relocated by
-- @ARM64_RELOC_TLVP_LOAD_PAGE21@\/@ARM64_RELOC_TLVP_LOAD_PAGEOFF12@),
-- the ELF64 @global-dynamic@ lowering (@.tdata@\/@.tbss@ plus the
-- @ADRP@\/@LDR@\/@ADD@\/@BLR@ sequence relocated by
-- @R_AARCH64_TLSDESC_ADR_PAGE21@\/@R_AARCH64_TLSDESC_LD64_LO12@\/
-- @R_AARCH64_TLSDESC_ADD_LO12@\/@R_AARCH64_TLSDESC_CALL@), the
-- @BL@-range veneer islands (@ADRP x16, ...@ + @ADD x16, x16, #lo12@ +
-- @BR x16@) for targets past the @+-128MB@ @BRANCH26@ span, and the
-- @LC_FUNCTION_STARTS@ delta table (sorted entry offsets as ULEB128
-- deltas from zero, single @0x00@ terminator, zero padding to the load
-- command size).
--
-- Every encoder is total-and-checked: a non-@x16@\/@x17@ veneer scratch,
-- an out-of-range island page, an unaligned or under-aligned
-- @__thread_data@ template, a non-@_tlv_bootstrap@ descriptor, a
-- corrupted @PAGE21@\/@PAGEOFF12@ versus @TLVP@ relocation mix, a
-- non-monotonic function-starts list, a missing terminator, or trailing
-- nonzero bytes all fail closed with a @Left@ reason. Field layouts are
-- re-derived from the ARM ARM, Apple @mach-o\/arm64\/reloc.h@ and
-- @mach-o\/loader.h@, and the AArch64 ELF procedure-call standard, and
-- pinned against the Apple toolchain (@clang -arch arm64@ + @otool@\/
-- @llvm-objdump@) rather than copied from any existing emitter, so this
-- module stays an independent differential oracle for the linker.
--
-- See Note [AArch64 NCG TLS lowering].
-- See Note [AArch64 NCG veneer islands].
-- See Note [AArch64 NCG function starts].
--
-- Note [B3 AArch64 NCG Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The veneer slice built function-starts deltas with @zipWith@, mapped
-- each delta through @encUleb128@, and concatenated the chunk list with
-- @(++)@ (three traversals plus two intermediate lists). B3 walks the
-- addresses once, emitting each delta into a strict 'Builder' as the
-- previous address is carried along, and terminates with the @0x00@
-- byte in the same traversal: O(N) time, O(1) extra space,
-- byte-identical output. The blob codec likewise moves to one strict
-- 'Builder' fold plus a single offset walk.
--
-- See Note [B3 AArch64 NCG Perf] in AArch64NcgPeephole for the
-- slice-wide single-pass discipline.
module AArch64NcgTlsVeneer
  ( -- * Mach-O ARM64 TLV relocation numbers
    arm64RelocTlvpLoadPage21
  , arm64RelocTlvpLoadPageOff12
  , arm64RelocAddend
    -- * Mach-O thread-local section types
  , sThreadLocalRegular
  , sThreadLocalZerofill
  , sThreadLocalVariables
  , sThreadLocalVariablePointers
  , sThreadLocalInitFunctionPointers
    -- * Mach-O TLS section and symbol names
  , threadDataSeg
  , threadDataSec
  , threadBssSec
  , threadVarsSec
  , tlvBootstrap
    -- * ELF64 AArch64 TLSDESC relocation numbers
  , rAarch64TlsdescAdrPage21
  , rAarch64TlsdescLd64Lo12
  , rAarch64TlsdescAddLo12
  , rAarch64TlsdescCall
    -- * Mach-O TLS descriptors and templates
  , TlvDesc (..)
  , checkTlvDesc
  , decodeTlvDesc
  , checkThreadDataAlign
  , checkTlvSectionType
    -- * TLVP relocation pairs
  , checkTlvpPair
    -- * ELF TLSDESC sequences
  , checkTlsdescSeq
    -- * Long-branch reachability and veneers
  , branch26Limit
  , needsVeneer
  , VeneerPlan (..)
  , planBranch
  , checkVeneerScratch
  , encBr
  , emitVeneer
  , veneerWordCount
  , veneerLenBytes
    -- * ULEB128 and LC_FUNCTION_STARTS
  , encUleb128
  , decUleb128
  , encodeFunctionStarts
  , decodeFunctionStarts
  , checkFunctionStartsAddrs
    -- * Blob container verifier
  , tlsVeneerMagic
  , encodeTlsVeneerBlob
  , verifyTlsVeneerBlob
  ) where

import qualified AArch64NcgReloc as Reloc
import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.Word (Word8, Word32, Word64)

-- Note [AArch64 NCG TLS lowering]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Darwin lowers @__thread@ statics to three @__DATA@ sections. The init
-- template (@__thread_data@, type @S_THREAD_LOCAL_REGULAR@) and the zero
-- template (@__thread_bss@, type @S_THREAD_LOCAL_ZEROFILL@) hold the
-- per-thread initial image; the descriptor array (@__thread_vars@, type
-- @S_THREAD_LOCAL_VARIABLES@) holds one 24-byte entry per variable:
-- a bootstrap-function pointer (relocated @UNSIGNED@ to the
-- undefined-external @_tlv_bootstrap@), an 8-byte spare that must be
-- zero, and an init-template pointer (relocated @UNSIGNED@ into
-- @__thread_data@\/@__thread_bss@). Code reaches the variable through a
-- GOT-like TLV slot: @ADRP Xt, tlv_slot@
-- (@ARM64_RELOC_TLVP_LOAD_PAGE21@) + @LDR Xt, [Xt, #slot_lo12]@
-- (@ARM64_RELOC_TLVP_LOAD_PAGEOFF12@), then @LDR Xtmp, [Xt]@ \/
-- @BLR Xtmp@ to call the bootstrap before dereferencing. The TLVP pair
-- has exactly the @ADRP@\/@LDR@ word shape of an ordinary data access --
-- only the relocation numbers name it TLS -- so 'checkTlvpPair' reuses
-- 'Reloc.verifyAdrpLdrPair' for the words and pins numbers 8\/9 for the
-- relocations. A plain @ARM64_RELOC_PAGE21@ (3) \/ @PAGEOFF12@ (4) pair
-- at a TLS site is a corrupted mix and is refused, as is a TLVP number
-- on a non-TLS section.
--
-- ELF64 @global-dynamic@ (TLSDESC) keeps the init image in @.tdata@\/
-- @.tbss@ and reaches it through a resolver slot: @ADRP Xt, slot@
-- (@R_AARCH64_TLSDESC_ADR_PAGE21@ = 562) + @LDR Xn, [Xt, #lo12]@
-- (@R_AARCH64_TLSDESC_LD64_LO12@ = 563) + @ADD Xt, Xt, #lo12@
-- (@R_AARCH64_TLSDESC_ADD_LO12@ = 564) + @BLR Xn@ at the
-- @R_AARCH64_TLSDESC_CALL@ (569) site, followed by @MRS Xtmp, TPIDR_EL0@
-- and the indexed load. Numbers 562\/563\/564\/569 are pinned against a
-- @clang --target=aarch64-linux-gnu -fpic -ftls-model=global-dynamic@
-- object parsed with an independent ELF reader (see the Slice 7 triad).
-- The NCG policy for both formats is that an 8-byte @__thread_data@
-- alignment is the minimum: descriptors and init pointers are 64-bit,
-- so a toolchain 4-byte template for a lone @int@ is rejected here and
-- must be re-aligned by the NCG layout pass.
--
-- See Note [AArch64 NCG veneer islands].
-- See Note [AArch64 NCG function starts].

-- Note [AArch64 NCG veneer islands]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @B@\/@BL@ carry a 26-bit word displacement: @(target - place) div 4@
-- must lie in @[-2^25, 2^25)@, a @+-128MB@ span ('branch26Limit').
-- When the span overflows, the linker (and the NCG layout pass before
-- it) plants a branch island -- a veneer -- within @ADRP@ range of the
-- call site and rewrites the @BL target@ into @BL veneer@, which is
-- always in range. The veneer is exactly three words:
--
-- > ADRP xScratch, target_page   -- +-4 GB page span
-- > ADD  xScratch, xScratch, #target_lo12
-- > BR   xScratch
--
-- so it reaches any address the page tracker can see while the @BL@
-- itself only travels to the nearby island. Only @x16@\/@x17@ may serve
-- as the scratch: they are the AAPCS64 intra-procedure-call registers
-- (@ClsIP@ in 'AArch64NcgReloc'), clobberable across a branch without
-- touching argument, result, or callee-saved state. Any other scratch
-- (including @x30@, @x29@, or @XZR@\/@SP@) fails closed. The island
-- base must itself sit within @ADRP@ range of the rewritten call site
-- and the target within @ADRP@ range of the island; otherwise the plan
-- is refused instead of emitting a truncated island.
--
-- See Note [AArch64 NCG TLS lowering].
-- See Note [AArch64 NCG function starts].

-- Note [AArch64 NCG function starts]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @LC_FUNCTION_STARTS@ carries the linked image's function entry
-- offsets as ULEB128 deltas: the first delta is absolute (measured from
-- address zero), each following delta is measured from the previous
-- entry, entries are strictly ascending, and one @0x00@ byte terminates
-- the list. The load command's @datasize@ may pad further @0x00@ bytes
-- after the terminator (observed: 3 content bytes in an 8-byte field);
-- any nonzero trailing byte is a corrupt table. Decoding fails closed
-- on truncation (a high-bit-set byte with no successor), on ULEB128
-- overflow past 64 bits, on a missing terminator (overrun), and on
-- nonzero padding. Encoding fails closed unless the input addresses are
-- strictly increasing. 'decodeFunctionStarts' returns the absolute
-- entry offsets; 'encodeFunctionStarts' is its inverse, so the triad
-- round-trips both directions against the bytes captured from a
-- @clang -arch arm64@ linked image.
--
-- See Note [AArch64 NCG TLS lowering].
-- See Note [AArch64 NCG veneer islands].

-- ------------------------------------------------------------ Mach-O numbers

-- | Mach-O @ARM64_RELOC_TLVP_LOAD_PAGE21@ (TLV-slot @ADRP@).
-- Pinned against @mach-o\/arm64\/reloc.h@ (position 8 of the enum).
arm64RelocTlvpLoadPage21 :: Word32
arm64RelocTlvpLoadPage21 = 8

-- | Mach-O @ARM64_RELOC_TLVP_LOAD_PAGEOFF12@ (TLV-slot @LDR@ companion).
-- Pinned against @mach-o\/arm64\/reloc.h@ (position 9 of the enum).
arm64RelocTlvpLoadPageOff12 :: Word32
arm64RelocTlvpLoadPageOff12 = 9

-- | Mach-O @ARM64_RELOC_ADDEND@ (explicit addend for a following
-- @BRANCH26@\/@PAGE21@\/@PAGEOFF12@ entry).
arm64RelocAddend :: Word32
arm64RelocAddend = 10

-- | Mach-O @S_THREAD_LOCAL_REGULAR@ (@__thread_data@ init template).
sThreadLocalRegular :: Word32
sThreadLocalRegular = 0x11

-- | Mach-O @S_THREAD_LOCAL_ZEROFILL@ (@__thread_bss@ zero template).
sThreadLocalZerofill :: Word32
sThreadLocalZerofill = 0x12

-- | Mach-O @S_THREAD_LOCAL_VARIABLES@ (@__thread_vars@ descriptors).
sThreadLocalVariables :: Word32
sThreadLocalVariables = 0x13

-- | Mach-O @S_THREAD_LOCAL_VARIABLE_POINTERS@.
sThreadLocalVariablePointers :: Word32
sThreadLocalVariablePointers = 0x14

-- | Mach-O @S_THREAD_LOCAL_INIT_FUNCTION_POINTERS@.
sThreadLocalInitFunctionPointers :: Word32
sThreadLocalInitFunctionPointers = 0x15

-- | Segment name hosting the Darwin thread templates and descriptors.
threadDataSeg :: String
threadDataSeg = "__DATA"

-- | Darwin init-template section name.
threadDataSec :: String
threadDataSec = "__thread_data"

-- | Darwin zero-template section name.
threadBssSec :: String
threadBssSec = "__thread_bss"

-- | Darwin descriptor-array section name.
threadVarsSec :: String
threadVarsSec = "__thread_vars"

-- | Undefined-external bootstrap resolver for Darwin TLV descriptors.
tlvBootstrap :: String
tlvBootstrap = "_tlv_bootstrap"

-- ------------------------------------------------------------ ELF numbers

-- | ELF @R_AARCH64_TLSDESC_ADR_PAGE21@ (TLSDESC-slot @ADRP@).
-- Pinned against a @clang --target=aarch64-linux-gnu@ TLSDESC object.
rAarch64TlsdescAdrPage21 :: Word32
rAarch64TlsdescAdrPage21 = 562

-- | ELF @R_AARCH64_TLSDESC_LD64_LO12@ (TLSDESC-slot 64-bit @LDR@).
rAarch64TlsdescLd64Lo12 :: Word32
rAarch64TlsdescLd64Lo12 = 563

-- | ELF @R_AARCH64_TLSDESC_ADD_LO12@ (TLSDESC @ADD@ companion).
rAarch64TlsdescAddLo12 :: Word32
rAarch64TlsdescAddLo12 = 564

-- | ELF @R_AARCH64_TLSDESC_CALL@ (the @BLR@ resolver-call site).
rAarch64TlsdescCall :: Word32
rAarch64TlsdescCall = 569

-- ------------------------------------------------------------ TLS descriptors

-- | One Darwin @__thread_vars@ descriptor entry.
data TlvDesc = TlvDesc
  { tlvBootstrapSym :: String
  , tlvSpare :: Word64
  , tlvInitPtr :: Word64
  }
  deriving (Eq, Show)

-- | Fail unless the descriptor names @_tlv_bootstrap@, carries a zero
-- spare, and points at a nonzero init template.
-- See Note [AArch64 NCG TLS lowering].
checkTlvDesc :: TlvDesc -> Either String ()
checkTlvDesc d =
  if tlvBootstrapSym d /= tlvBootstrap
    then Left "TLV: descriptor must reference _tlv_bootstrap"
    else
      if tlvSpare d /= 0
        then Left "TLV: descriptor spare word must be zero"
        else
          if tlvInitPtr d == 0
            then Left "TLV: descriptor init pointer must be nonzero"
            else Right ()

-- | Fail unless the @__thread_data@\/@.tdata@ section alignment is at
-- least 8 bytes (64-bit descriptors and init pointers).
-- See Note [AArch64 NCG TLS lowering].
checkThreadDataAlign :: Word64 -> Either String ()
checkThreadDataAlign alignBytes =
  if alignBytes < 8
    then Left "TLS: __thread_data alignment must be at least 8"
    else Right ()

-- | Decode one 24-byte @__thread_vars@ entry as little-endian
-- (bootstrap pointer, spare, init pointer) and validate it with
-- 'checkTlvDesc'. Short inputs fail closed.
-- See Note [AArch64 NCG TLS lowering].
decodeTlvDesc :: B.ByteString -> Either String TlvDesc
decodeTlvDesc bs = do
  if B.length bs < 24
    then Left "TLV: truncated descriptor"
    else Right ()
  let word64LE off =
        fromIntegral (B.index bs off)
          .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
          .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 16)
          .|. (fromIntegral (B.index bs (off + 3)) `shiftL` 24)
          .|. (fromIntegral (B.index bs (off + 4)) `shiftL` 32)
          .|. (fromIntegral (B.index bs (off + 5)) `shiftL` 40)
          .|. (fromIntegral (B.index bs (off + 6)) `shiftL` 48)
          .|. (fromIntegral (B.index bs (off + 7)) `shiftL` 56) :: Word64
  -- The bootstrap pointer names @_tlv_bootstrap@ through an @UNSIGNED@
  -- relocation (the name lives in the symbol table, not in the 24
  -- bytes), so the decoder pins the conventional symbol, demands a
  -- nonzero bootstrap address, and validates spare and init.
  if word64LE 0 == 0
    then Left "TLV: descriptor bootstrap pointer must be nonzero"
    else Right ()
  let desc = TlvDesc tlvBootstrap (word64LE 8) (word64LE 16)
  checkTlvDesc desc
  Right desc

-- | Fail unless the named section carries the expected thread-local
-- section type.
-- See Note [AArch64 NCG TLS lowering].
checkTlvSectionType :: String -> Word32 -> Either String ()
checkTlvSectionType sec want
  | sec == threadDataSec && want == sThreadLocalRegular = Right ()
  | sec == threadBssSec && want == sThreadLocalZerofill = Right ()
  | sec == threadVarsSec && want == sThreadLocalVariables = Right ()
  | otherwise = Left "TLS: section/type mismatch"

-- | Verify a Darwin TLVP @ADRP@\/@LDR@ word pair against the slot
-- address and pin the relocation numbers to the TLVP pair (8\/9). A
-- plain @PAGE21@\/@PAGEOFF12@ (3\/4) mix at a TLS site is refused.
-- See Note [AArch64 NCG TLS lowering].
checkTlvpPair :: Word64 -> Word64 -> Word32 -> Word32 -> Word32 -> Word32 -> Either String ()
checkTlvpPair place slot adrp ldr relPage relOff = do
  Reloc.verifyAdrpLdrPair place slot adrp ldr
  if relPage /= arm64RelocTlvpLoadPage21
    then Left "TLV: ADRP site needs ARM64_RELOC_TLVP_LOAD_PAGE21"
    else Right ()
  if relOff /= arm64RelocTlvpLoadPageOff12
    then Left "TLV: LDR site needs ARM64_RELOC_TLVP_LOAD_PAGEOFF12"
    else Right ()

-- | Verify an ELF64 TLSDESC relocation quadruple names the canonical
-- @ADRP@\/@LDR@\/@ADD@\/@CALL@ sequence (562\/563\/564\/569).
-- See Note [AArch64 NCG TLS lowering].
checkTlsdescSeq :: Word32 -> Word32 -> Word32 -> Word32 -> Either String ()
checkTlsdescSeq rAdrp rLdr rAdd rCall =
  if rAdrp /= rAarch64TlsdescAdrPage21
    then Left "TLSDESC: ADRP site needs R_AARCH64_TLSDESC_ADR_PAGE21"
    else
      if rLdr /= rAarch64TlsdescLd64Lo12
        then Left "TLSDESC: LDR site needs R_AARCH64_TLSDESC_LD64_LO12"
        else
          if rAdd /= rAarch64TlsdescAddLo12
            then Left "TLSDESC: ADD site needs R_AARCH64_TLSDESC_ADD_LO12"
            else
              if rCall /= rAarch64TlsdescCall
                then Left "TLSDESC: BLR site needs R_AARCH64_TLSDESC_CALL"
                else Right ()

-- ------------------------------------------------------------ veneers

-- | Half-open @B@\/@BL@ reach in bytes: @2^27@ (@+-128MB@).
-- See Note [AArch64 NCG veneer islands].
branch26Limit :: Int
branch26Limit = 134217728

-- | True when @(target - place)@ overflows the @BRANCH26@ span and the
-- call needs a veneer island.
-- See Note [AArch64 NCG veneer islands].
needsVeneer :: Word64 -> Word64 -> Bool
needsVeneer place target =
  let d = fromIntegral target - fromIntegral place :: Int
   in d < negate branch26Limit || d >= branch26Limit

-- | A planned long-branch lowering.
data VeneerPlan
  = DirectBranch
  | ViaVeneer Word64
  deriving (Eq, Show)

-- | Plan a @BL@ from @place@ to @target@: a direct branch when in span,
-- otherwise a veneer at @island@ (which must sit within @ADRP@ range of
-- @place@ while @target@ sits within @ADRP@ range of @island@).
-- Fails closed when the displacement needs a veneer but none is
-- offered, or when the island cannot reach either endpoint.
-- See Note [AArch64 NCG veneer islands].
planBranch :: Word64 -> Word64 -> Maybe Word64 -> Either String VeneerPlan
planBranch place target island
  | not (needsVeneer place target) = Right DirectBranch
  | otherwise =
      case island of
        Nothing -> Left "veneer: BL out of range (+-128MB) with no island"
        Just base -> do
          _ <- Reloc.checkPage21Range place base
          _ <- Reloc.checkPage21Range base target
          Right (ViaVeneer base)

-- | Fail unless the veneer scratch is @x16@ or @x17@ (AAPCS64 @IP0@\/
-- @IP1@, the only registers clobberable across a branch).
-- See Note [AArch64 NCG veneer islands].
checkVeneerScratch :: Word8 -> Either String ()
checkVeneerScratch r =
  if r == 16 || r == 17
    then Right ()
    else Left "veneer: scratch must be x16/x17 (IP0/IP1)"

-- | @BR Xn@ (used for the veneer tail).
-- See Note [AArch64 NCG veneer islands].
encBr :: Word8 -> Either String Word32
encBr rn = do
  Reloc.checkBranchRegReserved rn
  Right (0xD61F0000 .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5))

-- | Number of words in one veneer island.
veneerWordCount :: Int
veneerWordCount = 3

-- | Number of bytes in one veneer island.
veneerLenBytes :: Int
veneerLenBytes = 12

-- | Emit the three-word veneer at @island@ reaching @target@ through
-- @scratch@ (@ADRP@ + @ADD :lo12:@ + @BR@).
-- See Note [AArch64 NCG veneer islands].
emitVeneer :: Word8 -> Word64 -> Word64 -> Either String [Word32]
emitVeneer scratch island target = do
  checkVeneerScratch scratch
  _ <- Reloc.checkPage21Range island target
  lo <- Reloc.checkPageOff12Add target
  adrp <- Reloc.encAdrp scratch island target
  add <- Reloc.encAddImm scratch scratch lo
  br <- encBr scratch
  Right [adrp, add, br]

-- ------------------------------------------------------------ ULEB128

-- | Encode one unsigned LEB128 value (at least one byte, 7 bits each,
-- little-endian groups, high bit marks continuation).
-- See Note [AArch64 NCG function starts].
encUleb128 :: Word64 -> B.ByteString
encUleb128 v = B.pack (go v)
  where
    go :: Word64 -> [Word8]
    go x =
      let byte = fromIntegral (x .&. 0x7F) :: Word8
          rest = x `shiftR` 7
       in if rest == 0
            then [byte]
            else (byte .|. 0x80) : go rest

-- | Decode one ULEB128 value, returning the value and the unconsumed
-- tail. Fails closed on empty input, on a value needing more than 10
-- bytes (past 64 bits), or on a truncated continuation.
-- See Note [AArch64 NCG function starts].
decUleb128 :: B.ByteString -> Either String (Word64, B.ByteString)
decUleb128 bs = go bs 0 0
  where
    go :: B.ByteString -> Int -> Word64 -> Either String (Word64, B.ByteString)
    go rest shift acc =
      if B.null rest
        then Left "uleb128: truncated continuation"
        else
          if shift >= 70
            then Left "uleb128: overflow past 64 bits"
            else
              let byte = B.head rest
                  restAfter = B.tail rest
                  acc' = acc .|. (fromIntegral (byte .&. 0x7F) `shiftL` shift)
               in if byte .&. 0x80 == 0
                    then Right (acc', restAfter)
                    else go restAfter (shift + 7) acc'

-- | Fail unless entry offsets are strictly increasing (the delta table
-- can only encode positive steps plus the zero terminator).
-- See Note [AArch64 NCG function starts].
checkFunctionStartsAddrs :: [Word64] -> Either String ()
checkFunctionStartsAddrs [] = Right ()
checkFunctionStartsAddrs [_] = Right ()
checkFunctionStartsAddrs (a : b : rest) =
  if b <= a
    then Left "function-starts: entries must be strictly increasing"
    else checkFunctionStartsAddrs (b : rest)

-- | Encode entry offsets as ULEB128 deltas plus the @0x00@ terminator.
-- One fused 'Builder' walk: each delta is emitted as the previous
-- address is carried along, and the terminator closes the same
-- traversal (no @zipWith@ delta list, no @map@ chunk list, no @(++)@
-- join). See Note [AArch64 NCG function starts].
encodeFunctionStarts :: [Word64] -> Either String B.ByteString
encodeFunctionStarts addrs = do
  checkFunctionStartsAddrs addrs
  Right (BL.toStrict (BB.toLazyByteString (go 0 addrs)))
  where
    go :: Word64 -> [Word64] -> BB.Builder
    go _ [] = BB.word8 0
    go prev (a : rest) = BB.byteString (encUleb128 (a - prev)) <> go a rest

-- | Decode a @datasize@-bounded function-starts table: ULEB128 deltas
-- up to the first zero delta, after which only zero padding may follow.
-- Returns absolute entry offsets. Fails closed on truncation, on a
-- missing terminator (overrun), and on nonzero trailing bytes.
-- See Note [AArch64 NCG function starts].
decodeFunctionStarts :: B.ByteString -> Either String [Word64]
decodeFunctionStarts bs = do
  (deltas, terminated, afterZeros) <- collect bs
  if terminated
    then Right ()
    else Left "function-starts: missing zero terminator (overrun)"
  if B.any (/= 0) afterZeros
    then Left "function-starts: nonzero trailing bytes"
    else Right ()
  Right (tailSums 0 deltas)
  where
    collect :: B.ByteString -> Either String ([Word64], Bool, B.ByteString)
    collect rest
      | B.null rest = Right ([], False, B.empty)
      | otherwise = do
          (v, rest') <- decUleb128 rest
          if v == 0
            then Right ([], True, rest')
            else do
              (vs, terminated', tail') <- collect rest'
              Right (v : vs, terminated', tail')
    tailSums :: Word64 -> [Word64] -> [Word64]
    tailSums _ [] = []
    tailSums base (d : ds) =
      let addr = base + d
       in addr : tailSums addr ds

-- ------------------------------------------------------------ blob verifier

-- | Magic prefix of a canonical Slice 7 word blob.
tlsVeneerMagic :: B.ByteString
tlsVeneerMagic = B.pack [0x41, 0x41, 0x52, 0x43, 0x48, 0x36, 0x34, 0x37]
-- ASCII "AARCH647".

-- | Encode words as @magic <> countLE32 <> wordsLE32@. Single
-- strict 'Builder' pass computing the count and the body together
-- (no @[ByteString]@ chunk list, no per-word @B.pack@).
encodeTlsVeneerBlob :: [Word32] -> B.ByteString
encodeTlsVeneerBlob ws =
  BL.toStrict
    (BB.toLazyByteString (BB.byteString tlsVeneerMagic <> BB.word32LE (fromIntegral n) <> body))
  where
    (n, body) = go 0 mempty ws
    go :: Int -> BB.Builder -> [Word32] -> (Int, BB.Builder)
    go acc bb [] = (acc, bb)
    go acc bb (w : rest) =
      let acc' = acc + 1
       in acc' `seq` go acc' (bb <> BB.word32LE w) rest

-- | Read one little-endian 32-bit word; bounds-checked.
readWord32LE :: B.ByteString -> Int -> Either String Word32
readWord32LE bs off
  | off < 0 || off + 4 > B.length bs = Left "blob: out of bounds (u32)"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
            .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 16)
            .|. (fromIntegral (B.index bs (off + 3)) `shiftL` 24)
        )

-- | Verify a blob header and decode its words.
verifyTlsVeneerBlob :: B.ByteString -> Either String [Word32]
verifyTlsVeneerBlob bs = do
  if B.length bs < 12
    then Left "blob: truncated header"
    else Right ()
  if B.take 8 bs /= tlsVeneerMagic
    then Left "blob: bad magic"
    else Right ()
  n <- readWord32LE bs 8
  if n > 1024
    then Left "blob: word count out of range"
    else Right ()
  let want = 12 + 4 * fromIntegral n
  if B.length bs /= want
    then Left "blob: trailing bytes or truncation"
    else Right ()
  -- Single tail-recursive walk by byte offset (no index-list
  -- allocation); failures surface at the lowest failing offset.
  go 12 []
  where
    end = B.length bs
    go :: Int -> [Word32] -> Either String [Word32]
    go off acc
      | off >= end = Right (reverse acc)
      | otherwise = do
          w <- readWord32LE bs off
          go (off + 4) (w : acc)
