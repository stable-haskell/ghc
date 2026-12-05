-- SPDX-License-Identifier: Apache-2.0
-- | AArch64 ARMv8.3 pointer authentication, ARMv8.5 branch target
-- identification, ELF @.note.gnu.property@ emission, and Darwin
-- chained-fixup GOT stubs for the direct native code generator (Slice 8).
--
-- Covers the binary hint encoders (@PACIASP@\/@PACIBSP@ sign,
-- @AUTIASP@\/@AUTIBSP@ authenticate, @RETAA@\/@RETAB@ authenticated
-- return, and the four @BTI@ landing-pad variants), the A-key versus
-- B-key pairing rule for signed-return frames, the
-- @DW_CFA_AARCH64_negate_ra_state@ (@0x2d@) marker that a signed frame's
-- @.eh_frame@ instructions must carry, the ELF64 @PT_GNU_PROPERTY@ \/
-- @SHT_NOTE@ @.note.gnu.property@ record
-- (@NT_GNU_PROPERTY_TYPE_0@, @GNU_PROPERTY_AARCH64_FEATURE_1_AND@ with
-- the @BTI@\/@PAC@ bits) aligned strictly to 8-byte ELF64 note records,
-- and the Darwin arm64 chained-fixup GOT pointer model (@__auth_stubs@
-- on arm64e, @__stubs@ on arm64, @__got@ entries as 64-bit rebase\/bind
-- words under @LC_DYLD_CHAINED_FIXUPS@).
--
-- Every encoder is total-and-checked: a mismatched @PACIASP@\/@AUTIBSP@
-- A-key versus B-key pair, an indirect jump target without @BTI j@ or
-- @BTI jc@, a signed-return frame missing
-- @DW_CFA_AARCH64_negate_ra_state@, a misaligned @.note.gnu.property@
-- record, reserved @BTI@ hint bits, reserved feature bits, or an
-- out-of-range chained-fixup bind ordinal all fail closed with a @Left@
-- reason. Field layouts are re-derived from the ARM ARM (hint and
-- authenticated-return encodings), the DWARF for AArch64 specification
-- (the @negate_ra_state@ opcode), the GNU extended-property ABI (note
-- and property numbers), and Apple @mach-o\/loader.h@ (the chained
-- fixups load command), and pinned against the Apple toolchain
-- (@clang -arch arm64@ + @otool -arch arm64 -tvV@) rather than copied
-- from any existing emitter, so this module stays an independent
-- differential oracle for the linker.
--
-- See Note [AArch64 NCG PAC and BTI signing].
-- See Note [AArch64 NCG GNU property notes].
-- See Note [AArch64 NCG chained fixups].
--
-- Note [B3 AArch64 NCG Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The PAC/BTI slice assembled word blobs with per-word @B.pack@ chunks
-- joined by @(++)@ and decoded by mapping a read over an explicitly
-- built index list. B3 moves the blob codec to one strict 'Builder'
-- fold (count plus body in the same traversal) and a single
-- tail-recursive walk by byte offset. The @DW_CFA@ marker scan stays
-- the single-pass 'B.elem' primitive. All words and refusal reasons
-- are unchanged.
--
-- See Note [B3 AArch64 NCG Perf] in AArch64NcgPeephole for the
-- slice-wide single-pass discipline.
module AArch64NcgPacBti
  ( -- * ARMv8.3 pointer-authentication hints
    encPacIasp
  , encPacIbsp
  , encAutIasp
  , encAutIbsp
    -- * Authenticated returns
  , encRetaa
  , encRetab
    -- * ARMv8.5 branch target identification
  , BtiTarget (..)
  , encBti
  , decodeBti
  , checkBtiLanding
    -- * A-key versus B-key pairing
  , PacKey (..)
  , signKey
  , authKey
  , checkSignAuthPair
    -- * .eh_frame signed-frame marker
  , dwCfaAarch64NegateRaState
  , hasNegateRaState
  , checkSignedFrameCfa
    -- * ELF .note.gnu.property
  , ptGnuProperty
  , shtNote
  , ntGnuPropertyType0
  , gnuPropertyAarch64Feature1And
  , gnuPropertyFeatureBti
  , gnuPropertyFeaturePac
  , noteGnuPropertyAlign
  , checkFeatureFlags
  , encodeNoteGnuProperty
  , verifyNoteGnuProperty
    -- * Darwin chained-fixup GOT stubs
  , lcDyldChainedFixups
  , authStubsSegName
  , authStubsSecName
  , arm64StubsSecName
  , gotSegName
  , gotSecName
  , gotEntryBytes
  , maxBindOrdinal
  , ChainedFixup (..)
  , encodeChainedPtr
  , decodeChainedPtr
  , checkBindOrdinal
    -- * Blob container verifier
  , pacBtiMagic
  , encodePacBtiBlob
  , verifyPacBtiBlob
  ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Bits ((.&.), (.|.), complement, shiftL, shiftR)
import Data.Word (Word8, Word32, Word64)

-- Note [AArch64 NCG PAC and BTI signing]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- ARMv8.3 pointer authentication signs the link register on entry and
-- authenticates it on exit. The NCG emits @PACIASP@ (sign @LR@ with the
-- A-key using @SP@ as modifier) in the prologue and either @AUTIASP@
-- plus @RET@ or the single @RETAA@ in the epilogue; the B-key pair
-- (@PACIBSP@\/@AUTIBSP@\/@RETAB@) is reserved for frames whose
-- modifier is the frame pointer rather than @SP@. Mixing the keys --
-- signing with @PACIASP@ but authenticating with @AUTIBSP@, or
-- returning through @RETAB@ -- faults at runtime, so 'checkSignAuthPair'
-- refuses cross-key pairs before any object is written.
--
-- ARMv8.5 branch target identification hardens indirect control flow:
-- every indirect-call or jump target must land on @BTI j@ or @BTI jc@,
-- while direct-branch targets need only @BTI c@ (or no @BTI@ when the
-- page is not guarded). 'checkBtiLanding' enforces exactly that split:
-- an indirect target carrying @BTI None@ or @BTI c@ is refused, as is a
-- direct target carrying a @j@-class pad. Words outside the four
-- assigned @BTI@ hint patterns (for example @0xD503243F@) hit reserved
-- hint bits and are refused by 'decodeBti'.
--
-- A signed-return frame must also record the signing in its unwind
-- description: the DWARF for AArch64 @DW_CFA_AARCH64_negate_ra_state@
-- opcode (@0x2d@) tells the unwinder that @LR@ is signed at this frame.
-- 'checkSignedFrameCfa' requires the marker on signed frames and
-- refuses it on unsigned frames, so a missing marker can never silently
-- unwind through an authenticated return address.
--
-- The six hint\/return words and the four @BTI@ words below are pinned
-- byte-for-byte against @clang -arch arm64@ plus @otool -s@ output (see
-- the Slice 8 triad), not copied from any existing emitter.
--
-- See Note [AArch64 NCG GNU property notes].
-- See Note [AArch64 NCG chained fixups].

-- Note [AArch64 NCG GNU property notes]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- An AArch64 ELF object that uses @BTI@ or @PAC@ must announce it in
-- @.note.gnu.property@ so the static linker can refuse to mix guarded
-- and unguarded objects. The section has type @SHT_NOTE@ (7), travels
-- in a @PT_GNU_PROPERTY@ (@0x6474e550@) program header, and carries one
-- note of type @NT_GNU_PROPERTY_TYPE_0@ (5) named @GNU@: the descriptor
-- is a single property with @pr_type =
-- GNU_PROPERTY_AARCH64_FEATURE_1_AND@ (@0xc0000000@), @pr_datasz = 4@,
-- and a 4-byte flag word where bit 0 announces @BTI@ and bit 1
-- announces @PAC@. Any other flag bit is reserved and refused by
-- 'checkFeatureFlags'.
--
-- ELF64 note records are aligned strictly to 8 bytes here: the 4-byte
-- @GNU\\0@ name pads to 8, the 16-byte descriptor is already a multiple
-- of 8, and the 36-byte record pads with 4 zero bytes to a 40-byte
-- section body. 'verifyNoteGnuProperty' therefore rejects any body
-- whose length is not a multiple of 8, any nonzero padding, any
-- trailing garbage, and any truncated header, name, or descriptor.
--
-- See Note [AArch64 NCG PAC and BTI signing].
-- See Note [AArch64 NCG chained fixups].

-- Note [AArch64 NCG chained fixups]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Modern Darwin binaries bind their GOT through @LC_DYLD_CHAINED_FIXUPS@
-- (@0x80000034@) instead of classic rebase\/bind opcodes. Each @__got@
-- entry is one 64-bit chained pointer: the NCG canonical model used
-- here stores a rebase as bit 63 clear with a 48-bit VM-address target,
-- and a bind as bit 63 set with a 24-bit import ordinal in bits [0:23]
-- and a 32-bit addend in bits [24:55]; bits [56:62] of a bind word are
-- reserved and must be zero. 'checkBindOrdinal' additionally bounds the
-- ordinal against the import table under test, so an out-of-range
-- ordinal fails closed instead of binding the wrong symbol.
--
-- Code reaches the GOT through a stub: @__auth_stubs@ on arm64e (with
-- @BRAA@-family authenticated branches) and @__stubs@ on arm64 (@ADRP
-- x16, got_page@ + @LDR x16, [x16, #got_lo12]@ + @BR x16@, all through
-- @x16@ so no callee-saved register is clobbered). The stub word shapes
-- and the @LC_DYLD_CHAINED_FIXUPS@ command are pinned against
-- @clang -arch arm64@ plus @otool -arch arm64 -tvV@ output (see the
-- Slice 8 triad); the 64-bit word packing above is the NCG canonical
-- model the differential oracle checks, with every reserved bit refused.
--
-- See Note [AArch64 NCG PAC and BTI signing].
-- See Note [AArch64 NCG GNU property notes].

-- ------------------------------------------------------------ PAC hints

-- | @PACIASP@: sign @LR@ with the A-key, @SP@ modifier (@0xD503233F@).
encPacIasp :: Word32
encPacIasp = 0xD503233F

-- | @PACIBSP@: sign @LR@ with the B-key, @SP@ modifier (@0xD503237F@).
encPacIbsp :: Word32
encPacIbsp = 0xD503237F

-- | @AUTIASP@: authenticate @LR@ with the A-key (@0xD50323BF@).
encAutIasp :: Word32
encAutIasp = 0xD50323BF

-- | @AUTIBSP@: authenticate @LR@ with the B-key (@0xD50323FF@).
encAutIbsp :: Word32
encAutIbsp = 0xD50323FF

-- | @RETAA@: return through A-key authenticated @LR@ (@0xD65F0BFF@).
encRetaa :: Word32
encRetaa = 0xD65F0BFF

-- | @RETAB@: return through B-key authenticated @LR@ (@0xD65F0FFF@).
encRetab :: Word32
encRetab = 0xD65F0FFF

-- ------------------------------------------------------------ BTI

-- | The four @BTI@ landing-pad variants.
data BtiTarget
  = BtiNone
  -- ^ Plain @BTI@: guarded page, any branch may land.
  | BtiC
  -- ^ @BTI c@: direct-call landing pad.
  | BtiJ
  -- ^ @BTI j@: indirect-jump landing pad.
  | BtiJc
  -- ^ @BTI jc@: indirect-call or jump landing pad.
  deriving (Eq, Show)

-- | Encode a @BTI@ variant (total: every constructor has a word).
encBti :: BtiTarget -> Word32
encBti BtiNone = 0xD503241F
encBti BtiC = 0xD503245F
encBti BtiJ = 0xD503249F
encBti BtiJc = 0xD50324DF

-- | Decode a @BTI@ word; reserved hint patterns fail closed.
decodeBti :: Word32 -> Either String BtiTarget
decodeBti w
  | w == 0xD503241F = Right BtiNone
  | w == 0xD503245F = Right BtiC
  | w == 0xD503249F = Right BtiJ
  | w == 0xD50324DF = Right BtiJc
  | otherwise = Left "pacbti: reserved BTI hint bits"

-- | Landing-pad policy: indirect targets need @j@-class pads, direct
-- targets need @c@-class pads at most.
checkBtiLanding :: Bool -> BtiTarget -> Either String ()
checkBtiLanding isIndirect target =
  if isIndirect
    then case target of
      BtiJ -> Right ()
      BtiJc -> Right ()
      BtiNone -> Left "pacbti: indirect jump target lacking BTI j"
      BtiC -> Left "pacbti: indirect jump target lacking BTI j"
    else case target of
      BtiNone -> Right ()
      BtiC -> Right ()
      BtiJ -> Left "pacbti: direct target with j-class BTI pad"
      BtiJc -> Left "pacbti: direct target with j-class BTI pad"

-- ------------------------------------------------------------ key pairing

-- | Which pointer-authentication key a word uses.
data PacKey
  = PacKeyA
  | PacKeyB
  deriving (Eq, Show)

-- | Key of a sign (@PACI*@) word.
signKey :: Word32 -> Either String PacKey
signKey w
  | w == encPacIasp = Right PacKeyA
  | w == encPacIbsp = Right PacKeyB
  | otherwise = Left "pacbti: not a PACI sign word"

-- | Key of an authenticate (@AUTI*@, @RETA*@) word.
authKey :: Word32 -> Either String PacKey
authKey w
  | w == encAutIasp = Right PacKeyA
  | w == encAutIbsp = Right PacKeyB
  | w == encRetaa = Right PacKeyA
  | w == encRetab = Right PacKeyB
  | otherwise = Left "pacbti: not an authenticate word"

-- | A sign word and its authenticate word must use the same key.
checkSignAuthPair :: Word32 -> Word32 -> Either String ()
checkSignAuthPair pacWord authWord = do
  sk <- signKey pacWord
  ak <- authKey authWord
  if sk == ak
    then Right ()
    else Left "pacbti: PAC/AUTH A-key vs B-key pair mismatch"

-- ------------------------------------------------------------ .eh_frame

-- | @DW_CFA_AARCH64_negate_ra_state@: the signed-frame CFA opcode.
dwCfaAarch64NegateRaState :: Word8
dwCfaAarch64NegateRaState = 0x2d

-- | True when the CFA instruction bytes carry the marker.
hasNegateRaState :: B.ByteString -> Bool
hasNegateRaState = B.elem dwCfaAarch64NegateRaState

-- | Signed frames must carry the marker; unsigned frames must not.
checkSignedFrameCfa :: Bool -> B.ByteString -> Either String ()
checkSignedFrameCfa frameSigned cfaBytes =
  if frameSigned
    then
      if hasNegateRaState cfaBytes
        then Right ()
        else Left "pacbti: missing DW_CFA_AARCH64_negate_ra_state on signed return frame"
    else
      if hasNegateRaState cfaBytes
        then Left "pacbti: spurious DW_CFA_AARCH64_negate_ra_state on unsigned frame"
        else Right ()

-- ------------------------------------------------------------ ELF notes

-- | @PT_GNU_PROPERTY@: the property program-header type.
ptGnuProperty :: Word32
ptGnuProperty = 0x6474E550

-- | @SHT_NOTE@: the note section type.
shtNote :: Word32
shtNote = 7

-- | @NT_GNU_PROPERTY_TYPE_0@: the property note type.
ntGnuPropertyType0 :: Word32
ntGnuPropertyType0 = 5

-- | @GNU_PROPERTY_AARCH64_FEATURE_1_AND@: the AArch64 feature property.
gnuPropertyAarch64Feature1And :: Word32
gnuPropertyAarch64Feature1And = 0xC0000000

-- | Feature bit 0: the object uses @BTI@.
gnuPropertyFeatureBti :: Word32
gnuPropertyFeatureBti = 0x1

-- | Feature bit 1: the object uses @PAC@.
gnuPropertyFeaturePac :: Word32
gnuPropertyFeaturePac = 0x2

-- | ELF64 note records are aligned strictly to this many bytes.
noteGnuPropertyAlign :: Int
noteGnuPropertyAlign = 8

-- | Only the @BTI@\/@PAC@ flag bits are defined; the rest are reserved.
checkFeatureFlags :: Word32 -> Either String Word32
checkFeatureFlags flags =
  if flags .&. complement (gnuPropertyFeatureBti .|. gnuPropertyFeaturePac) == 0
    then Right flags
    else Left "pacbti: reserved GNU_PROPERTY_AARCH64 feature bits"

-- | Little-endian 32-bit word bytes.
word32LE :: Word32 -> B.ByteString
word32LE w =
  B.pack
    [ fromIntegral (w .&. 0xFF)
    , fromIntegral ((w `shiftR` 8) .&. 0xFF)
    , fromIntegral ((w `shiftR` 16) .&. 0xFF)
    , fromIntegral ((w `shiftR` 24) .&. 0xFF)
    ]

-- | Little-endian decode at an offset (bounds-checked).
getWord32LE :: B.ByteString -> Int -> Either String Word32
getWord32LE bs off
  | off < 0 || off + 4 > B.length bs = Left "pacbti: out of bounds (u32le)"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
            .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 16)
            .|. (fromIntegral (B.index bs (off + 3)) `shiftL` 24)
        )

-- | Encode one @.note.gnu.property@ body for the flag set (40 bytes:
-- 12-byte header, 8-byte padded name, 16-byte descriptor, 4-byte
-- section pad to the 8-byte record alignment).
encodeNoteGnuProperty :: Word32 -> Either String B.ByteString
encodeNoteGnuProperty flags = do
  _ <- checkFeatureFlags flags
  Right
    ( B.concat
        [ word32LE 4
        , word32LE 16
        , word32LE ntGnuPropertyType0
        , B.pack [0x47, 0x4E, 0x55, 0x00, 0x00, 0x00, 0x00, 0x00]
        , word32LE gnuPropertyAarch64Feature1And
        , word32LE 4
        , word32LE flags
        , word32LE 0
        , B.pack [0x00, 0x00, 0x00, 0x00]
        ]
    )

-- | Verify a @.note.gnu.property@ body, returning the flag set.
verifyNoteGnuProperty :: B.ByteString -> Either String Word32
verifyNoteGnuProperty bs = do
  let len = B.length bs
  if len `mod` noteGnuPropertyAlign /= 0
    then Left "pacbti: misaligned .note.gnu.property record"
    else Right ()
  if len < 40
    then Left "pacbti: truncated .note.gnu.property record"
    else Right ()
  namesz <- getWord32LE bs 0
  descsz <- getWord32LE bs 4
  noteType <- getWord32LE bs 8
  if namesz /= 4
    then Left "pacbti: bad .note.gnu.property namesz"
    else Right ()
  if noteType /= ntGnuPropertyType0
    then Left "pacbti: not NT_GNU_PROPERTY_TYPE_0"
    else Right ()
  if descsz /= 16
    then Left "pacbti: bad .note.gnu.property descsz"
    else Right ()
  if B.take 4 (B.drop 12 bs) /= B.pack [0x47, 0x4E, 0x55, 0x00]
    then Left "pacbti: not a GNU note"
    else Right ()
  if B.take 4 (B.drop 16 bs) /= B.pack [0x00, 0x00, 0x00, 0x00]
    then Left "pacbti: nonzero .note.gnu.property name padding"
    else Right ()
  prType <- getWord32LE bs 20
  prDatasz <- getWord32LE bs 24
  flags <- getWord32LE bs 28
  if prType /= gnuPropertyAarch64Feature1And
    then Left "pacbti: not GNU_PROPERTY_AARCH64_FEATURE_1_AND"
    else Right ()
  if prDatasz /= 4
    then Left "pacbti: bad GNU_PROPERTY_AARCH64 pr_datasz"
    else Right ()
  _ <- checkFeatureFlags flags
  if B.take 4 (B.drop 32 bs) /= B.pack [0x00, 0x00, 0x00, 0x00]
    then Left "pacbti: nonzero .note.gnu.property desc padding"
    else Right ()
  let rest = B.drop 36 bs
  if B.any (/= 0) rest
    then Left "pacbti: nonzero .note.gnu.property trailing bytes"
    else Right ()
  Right flags

-- ------------------------------------------------------------ chained fixups

-- | @LC_REQ_DYLD | 0x34@: the chained-fixups load command.
lcDyldChainedFixups :: Word32
lcDyldChainedFixups = 0x80000034

-- | Segment holding authenticated stubs.
authStubsSegName :: String
authStubsSegName = "__TEXT"

-- | Section holding authenticated stubs on arm64e.
authStubsSecName :: String
authStubsSecName = "__auth_stubs"

-- | Section holding plain stubs on arm64.
arm64StubsSecName :: String
arm64StubsSecName = "__stubs"

-- | Segment holding the global offset table.
gotSegName :: String
gotSegName = "__DATA_CONST"

-- | Section holding 64-bit chained GOT pointers.
gotSecName :: String
gotSecName = "__got"

-- | Every @__got@ entry is one 64-bit chained pointer.
gotEntryBytes :: Int
gotEntryBytes = 8

-- | Bind ordinals ride in 24 bits of the chained word.
maxBindOrdinal :: Word32
maxBindOrdinal = 0xFFFFFF

-- | One 64-bit chained GOT pointer.
data ChainedFixup
  = ChainedRebase
      { cfTarget :: Word64
      }
  -- ^ Bit 63 clear: a 48-bit VM-address rebase target.
  | ChainedBind
      { cfOrdinal :: Word32
      , cfAddend :: Word64
      }
  -- ^ Bit 63 set: a 24-bit import ordinal plus a 32-bit addend.
  deriving (Eq, Show)

-- | Pack a chained pointer word (reserved bits fail closed).
encodeChainedPtr :: ChainedFixup -> Either String Word64
encodeChainedPtr fixup =
  case fixup of
    ChainedRebase target ->
      if target .&. complement 0x0000FFFFFFFFFFFF /= 0
        then Left "pacbti: rebase target out of 48-bit range"
        else Right target
    ChainedBind ordinal addend ->
      if ordinal > maxBindOrdinal
        then Left "pacbti: chained fixup target ordinal out of range"
        else
          if addend .&. complement 0xFFFFFFFF /= 0
            then Left "pacbti: chained bind addend out of 32-bit range"
            else
              Right
                ( 0x8000000000000000
                    .|. (addend `shiftL` 24)
                    .|. fromIntegral ordinal
                )

-- | Unpack a chained pointer word (reserved bits fail closed).
decodeChainedPtr :: Word64 -> Either String ChainedFixup
decodeChainedPtr w =
  if w .&. 0x8000000000000000 /= 0
    then
      if (w `shiftR` 56) .&. 0x7F /= 0
        then Left "pacbti: reserved chained bind bits"
        else
          Right
            ( ChainedBind
                { cfOrdinal = fromIntegral (w .&. 0xFFFFFF)
                , cfAddend = (w `shiftR` 24) .&. 0xFFFFFFFF
                }
            )
    else
      if (w `shiftR` 48) /= 0
        then Left "pacbti: rebase target out of 48-bit range"
        else Right (ChainedRebase {cfTarget = w .&. 0x0000FFFFFFFFFFFF})

-- | Bound an import ordinal against the table under test.
checkBindOrdinal :: Word32 -> Word32 -> Either String ()
checkBindOrdinal ordinal tableSize =
  if ordinal > maxBindOrdinal
    then Left "pacbti: chained fixup target ordinal out of range"
    else
      if ordinal >= tableSize
        then Left "pacbti: chained fixup target ordinal out of range"
        else Right ()

-- ------------------------------------------------------------ blob container

-- | Magic heading every Slice 8 canonical blob.
pacBtiMagic :: B.ByteString
pacBtiMagic = B.pack [0x41, 0x41, 0x52, 0x43, 0x48, 0x36, 0x34, 0x38]

-- | Encode a word list as @magic ++ u32le count ++ u32le words@.
-- Single strict 'Builder' pass computing the count and the body
-- together (no @[ByteString]@ chunk list).
encodePacBtiBlob :: [Word32] -> B.ByteString
encodePacBtiBlob ws =
  BL.toStrict
    (BB.toLazyByteString (BB.byteString pacBtiMagic <> BB.word32LE (fromIntegral n) <> body))
  where
    (n, body) = go 0 mempty ws
    go :: Int -> BB.Builder -> [Word32] -> (Int, BB.Builder)
    go acc bb [] = (acc, bb)
    go acc bb (w : rest) =
      let acc' = acc + 1
       in acc' `seq` go acc' (bb <> BB.word32LE w) rest

-- | Verify a blob container, returning the word list.
verifyPacBtiBlob :: B.ByteString -> Either String [Word32]
verifyPacBtiBlob bs = do
  let magicLen = B.length pacBtiMagic
  if B.length bs < magicLen + 4
    then Left "pacbti: truncated blob"
    else Right ()
  if B.take magicLen bs /= pacBtiMagic
    then Left "pacbti: bad blob magic"
    else Right ()
  n <- getWord32LE bs magicLen
  let count = fromIntegral n
      want = magicLen + 4 + 4 * count
  if B.length bs < want
    then Left "pacbti: truncated blob words"
    else Right ()
  if B.length bs /= want
    then Left "pacbti: trailing bytes after blob words"
    else Right ()
  -- Single tail-recursive walk by byte offset (no index-list
  -- allocation); failures surface at the lowest failing offset.
  go (magicLen + 4) []
  where
    end = B.length bs
    go :: Int -> [Word32] -> Either String [Word32]
    go off acc
      | off >= end = Right (reverse acc)
      | otherwise = do
          w <- getWord32LE bs off
          go (off + 4) (w : acc)
