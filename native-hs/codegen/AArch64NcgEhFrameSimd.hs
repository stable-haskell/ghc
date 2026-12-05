-- SPDX-License-Identifier: Apache-2.0
-- | AArch64 @.eh_frame@ CIE\/FDE CFA bytecode, Darwin @__compact_unwind@
-- cross-checks, crypto\/CRC32\/SIMD encoders and SVE frame-save planning
-- for the direct native code generator (Slice 6).
--
-- Covers the version-parameterised AArch64 @CIE@ (@1@ or @3@, augmentation
-- @\"zR\"@, code alignment @4@, data alignment @-8@, return column @30@),
-- the @DW_CFA@ program contract (@def_cfa@ on @x29@, @offset@ for
-- @x19@..@x30@ and @d8@..@d15@, @advance_loc*@ in 4-byte units,
-- @remember@\/@restore_state@, PAC-auth @negate_ra_state@), the
-- zero-padded 8-byte-aligned record framing, the Darwin compact-unwind
-- mapping (@FRAMELESS@\/@DWARF@ emission plus @ARM64_MODE_FRAME@ decode),
-- the crypto extension words (@PMULL@, @AESE@\/@AESD@\/@AESMC@,
-- @CRC32X@\/@CRC32CB@), multi-vector @LD1@\/@ST1@, and the
-- vector-length-agnostic SVE save window (@ADDVL@, @STR P4@..@P15@,
-- @STR Z8@..@Z23@).
--
-- Every encoder is total-and-checked: a mismatched CIE pointer, a
-- non-negative or misaligned CFA save offset, a non-callee-save
-- @DW_CFA_offset@ register, a misplaced @negate_ra_state@, an over-budget
-- SVE spill, a truncated length prefix, or a malformed lane\/immediate
-- field all fail closed with a @Left@ reason. Field layouts are
-- re-derived from the ARM ARM and pinned against the Apple toolchain
-- (@clang -arch arm64@ + @otool@\/@dwarfdump --eh-frame@) rather than
-- copied from any existing emitter, so this module stays an independent
-- differential oracle for the linker.
--
-- See Note [AArch64 NCG Slice 6 eh_frame and SIMD].
module AArch64NcgEhFrameSimd
  ( -- * CIE versions and facts
    CieVersion (..)
  , cieVersionByte
  , cieCodeAlign
  , cieDataAlign
  , cieRaReg
  , CieInfo6 (..)
  , encodeCie6
  , verifyCie6
  , cieRecordBytes6
    -- * DW_CFA opcodes
  , dwCfaDefCfa
  , dwCfaRememberState
  , dwCfaRestoreState
  , dwCfaNegateRaState
  , encDefCfa6
  , encOffset6
  , encAdvance6
  , encRememberState6
  , encRestoreState6
  , encNegateRaState6
    -- * Callee-save DWARF registers
  , dwarfRegOfGp
  , dwarfRegOfFp
  , checkCfaSave6
  , hasBothSaves
    -- * FDE
  , FdeDesc6 (..)
  , FdeInfo6 (..)
  , fdeCiePtr6
  , encodeCfaProgram6
  , encodeFde6
  , verifyFde6
    -- * Darwin compact unwind
  , CuMode6 (..)
  , cuModeFrameless6
  , cuModeDwarf6
  , arm64ModeFrame
  , frameGpBit
  , frameDpBit
  , encCUFrame6
  , decodeCU6
  , compactForFde6
  , crossCheckCompact6
    -- * Crypto and CRC32
  , encPmull
  , encAese
  , encAesd
  , encAesmc
  , encCrc32x
  , encCrc32cb
    -- * Multi-vector LD1/ST1
  , encLd1Multi
  , encSt1Multi
    -- * SVE frame saves
  , encAddvl
  , encStrP
  , encStrZ
  , SvePlan (..)
  , sveFramePlan
  , sveSpillWords
    -- * Blob container verifier
  , ehSimdMagic
  , encodeEhSimdBlob
  , verifyEhSimdBlob
  ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import AArch64NcgAbiOps (NeonWidth, checkQ128)
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import qualified Data.Set as Set
import Data.Word (Word8, Word16, Word32, Word64)

-- Note [AArch64 NCG Slice 6 eh_frame and SIMD]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Slice 6 finishes the AArch64 unwind story started in 'AArch64NcgUnwind'
-- and the vector story started in 'AArch64NcgFrame'\/'AArch64NcgAbiOps'.
-- Three contracts live here.
--
-- 1. @.eh_frame@ records. The NCG emits its own CIE rather than reusing
--    the toolchain default: version @1@ or @3@ (the only versions the
--    unwinder must accept), augmentation @\"zR\"@ with a single
--    @DW_EH_PE_pcrel@ FDE-encoding byte, code alignment @4@ (one AArch64
--    instruction; every @DW_CFA_advance_loc*@ delta is therefore counted
--    in 4-byte units, unlike the toolchain CIE which uses factor @1@),
--    data alignment @-8@ (one saved 64-bit slot), and return column @30@
--    (@x30@\/@LR@). Each record is a @u32@ length prefix followed by the
--    body padded with @DW_CFA_nop@ (@0x00@) so the whole record
--    (prefix included) is a multiple of 8 bytes; the FDE carries a
--    @u64 pc_begin@, a @u32 pc_range@, an empty augmentation body, and a
--    CFI program of @advance; def_cfa x29,N; offsets...; [negate]@. The
--    @x19@..@x30@ saves use the short @DW_CFA_offset@ form while the
--    @d8@..@d15@ saves (DWARF registers @72@..@79@) use
--    @DW_CFA_offset_extended@, since @0x80|reg@ cannot address them. A
--    @DW_CFA_AARCH64_negate_ra_state@ (@0x2d@) terminator is emitted if
--    and only if the frame is PAC-signed, and it must follow at least one
--    save: a signer that authenticates before saving @LR@ has nothing to
--    protect.
--
-- 2. Darwin @__compact_unwind@. Frameless functions map to @FRAMELESS@
--    (@0x02000000 | stackBytes@) and every framed function maps to
--    @DWARF@ mode (@0x03000000 | fdeContentOff@), matching the observed
--    @clang -arch arm64@ relocatable-object layout: the toolchain lowers
--    @.cfi@-described frames to @DWARF@-mode entries, so the NCG never
--    emits @ARM64_MODE_FRAME@ (@0x04000000@) entries. @FRAME@ mode is
--    still decoded (pair-bit payload over the canonical @x19@..@x28@ and
--    @d8@..@d15@ pairs) so the cross-check can recognise and refuse to
--    produce it, and so an unexpected toolchain @FRAME@ entry fails the
--    cross-check loudly instead of being misread as @DWARF@.
--
-- 3. Vector extensions. @PMULL.8H@, @AESE@\/@AESD@\/@AESMC.16B@,
--    @CRC32X@\/@CRC32CB@, and multi-vector @LD1@\/@ST1.16B@ are emitted
--    only in their 128-bit forms (a @W64@ width is refused exactly as in
--    Slice 5); the register-count opcode for @LD1@\/@ST1@ is @7, A, 6,
--    2@ for @1, 2, 3, 4@ registers. SVE stays vector-length-agnostic by
--    counting the spill in predicate widths (@P@ = 1 slot, @Z@ = 8
--    slots) against a byte budget: one @ADDVL SP, SP, #-1@ window holds
--    up to eight @P@ spills, one @ADDVL SP, SP, #-nZ@ window holds up to
--    eight @Z@ spills, and every @STR@ offset rides @MUL VL@ inside
--    @-8@..@7@. Anything wider needs multi-window lowering and fails
--    closed here.
--
-- All three layouts are pinned against @clang -arch arm64@ disassembly
-- (@otool@ words), @dwarfdump --eh-frame@ decoding, and @otool -s __LD
-- __compact_unwind@ section dumps captured on the Apple toolchain, not
-- copied from any existing emitter.

-- ------------------------------------------------------------ CIE

-- | @.eh_frame@ CIE versions emitted by the NCG.
data CieVersion
  = CieV1
  | CieV3
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Version byte carried in the CIE body.
cieVersionByte :: CieVersion -> Word8
cieVersionByte ver =
  case ver of
    CieV1 -> 1
    CieV3 -> 3

-- | Code alignment factor: one 4-byte AArch64 instruction. Advance
-- deltas are therefore counted in instructions, not bytes.
cieCodeAlign :: Word64
cieCodeAlign = 4

-- | Data alignment factor: one saved 64-bit slot.
cieDataAlign :: Int
cieDataAlign = -8

-- | Return-address column: @x30@\/@LR@.
cieRaReg :: Word64
cieRaReg = 30

-- | Parsed CIE facts the verifier pins.
data CieInfo6 = CieInfo6
  { cie6Version :: CieVersion
  , cie6CodeAlign :: Word64
  , cie6DataAlign :: Int
  , cie6RaReg :: Word64
  }
  deriving (Eq, Show)

-- | Augmentation string (NUL-terminated @\"zR\"@).
cieAugment :: B.ByteString
cieAugment = B.pack [0x7A, 0x52, 0x00]

-- | FDE pointer encoding carried as the @R@ augmentation datum:
-- @DW_EH_PE_pcrel@.
cieFdeEncoding :: Word8
cieFdeEncoding = 0x10

-- | Initial CFI instructions: @DW_CFA_def_cfa WSP +0@.
cieInitInsns :: B.ByteString
cieInitInsns = B.pack [0x0C, 0x1F, 0x00]

-- ------------------------------------------------------------ serializers

-- | Little-endian @u16@ serializer.
word16LE :: Word16 -> B.ByteString
word16LE w =
  B.pack
    [ fromIntegral (w .&. 0xFF)
    , fromIntegral ((w `shiftR` 8) .&. 0xFF)
    ]

-- | Little-endian @u32@ serializer.
word32LE :: Word32 -> B.ByteString
word32LE w =
  B.pack
    [ fromIntegral (w .&. 0xFF)
    , fromIntegral ((w `shiftR` 8) .&. 0xFF)
    , fromIntegral ((w `shiftR` 16) .&. 0xFF)
    , fromIntegral ((w `shiftR` 24) .&. 0xFF)
    ]

-- | Little-endian @u64@ serializer.
word64LE :: Word64 -> B.ByteString
word64LE w =
  B.pack
    [ fromIntegral (w .&. 0xFF)
    , fromIntegral ((w `shiftR` 8) .&. 0xFF)
    , fromIntegral ((w `shiftR` 16) .&. 0xFF)
    , fromIntegral ((w `shiftR` 24) .&. 0xFF)
    , fromIntegral ((w `shiftR` 32) .&. 0xFF)
    , fromIntegral ((w `shiftR` 40) .&. 0xFF)
    , fromIntegral ((w `shiftR` 48) .&. 0xFF)
    , fromIntegral ((w `shiftR` 56) .&. 0xFF)
    ]

-- | ULEB128 serializer.
uleb :: Word64 -> B.ByteString
uleb v =
  if v < 128
    then B.singleton (fromIntegral v)
    else B.cons (fromIntegral (v .&. 0x7F) .|. 0x80) (uleb (v `shiftR` 7))

-- | SLEB128 serializer for small (but general) signed values.
sleb :: Int -> B.ByteString
sleb v = go v
  where
    go x =
      let byte = x .&. 0x7F
          signSet = (byte .&. 0x40) /= 0
          shifted = x `shiftR` 7
       in if (shifted == 0 && not signSet) || (shifted == -1 && signSet)
            then B.singleton (fromIntegral byte)
            else B.cons (fromIntegral (byte .|. 0x80)) (go shifted)

-- | Pad a record body (without its length prefix) with @DW_CFA_nop@
-- bytes so prefix plus body is a multiple of 8 bytes.
padRecord :: B.ByteString -> B.ByteString
padRecord body =
  let total = 4 + B.length body
      pad = (8 - (total `mod` 8)) `mod` 8
   in B.append body (B.pack (takeZeros pad))
  where
    takeZeros n =
      if n <= 0
        then []
        else 0 : takeZeros (n - 1)

-- | Encode one CIE record (length prefix plus padded body).
encodeCie6 :: CieVersion -> B.ByteString
encodeCie6 ver =
  let codeA = uleb cieCodeAlign
      dataA = sleb cieDataAlign
      retR = uleb cieRaReg
      verExtra =
        case ver of
          CieV1 -> B.empty
          CieV3 -> B.pack [0x08, 0x00]
      body =
        B.concat
          [ word32LE 0
          , B.singleton (cieVersionByte ver)
          , cieAugment
          , verExtra
          , codeA
          , dataA
          , retR
          , B.singleton 0x01
          , B.singleton cieFdeEncoding
          , cieInitInsns
          ]
      padded = padRecord body
   in B.concat [word32LE (fromIntegral (B.length padded)), padded]

-- | Total CIE record bytes (prefix included): 24 for either version.
cieRecordBytes6 :: CieVersion -> Word32
cieRecordBytes6 ver = fromIntegral (B.length (encodeCie6 ver))

-- ------------------------------------------------------------ readers

-- | Bounds-checked @u32@ little-endian read.
readU32LE :: B.ByteString -> Int -> Either String Word32
readU32LE bs off
  | off < 0 || off + 4 > B.length bs = Left "ehframe6: out of bounds (u32)"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
            .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 16)
            .|. (fromIntegral (B.index bs (off + 3)) `shiftL` 24)
        )

-- | Bounds-checked @u16@ little-endian read.
readU16LE :: B.ByteString -> Int -> Either String Word16
readU16LE bs off
  | off < 0 || off + 2 > B.length bs = Left "ehframe6: out of bounds (u16)"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
        )

-- | Bounds-checked @u64@ little-endian read.
readU64LE :: B.ByteString -> Int -> Either String Word64
readU64LE bs off
  | off < 0 || off + 8 > B.length bs = Left "ehframe6: out of bounds (u64)"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
            .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 16)
            .|. (fromIntegral (B.index bs (off + 3)) `shiftL` 24)
            .|. (fromIntegral (B.index bs (off + 4)) `shiftL` 32)
            .|. (fromIntegral (B.index bs (off + 5)) `shiftL` 40)
            .|. (fromIntegral (B.index bs (off + 6)) `shiftL` 48)
            .|. (fromIntegral (B.index bs (off + 7)) `shiftL` 56)
        )

-- | Bounds-checked ULEB128 read; returns the value and next offset.
readUleb :: B.ByteString -> Int -> Either String (Word64, Int)
readUleb bs off = go off 0 0
  where
    go pos shift acc
      | shift >= 64 = Left "ehframe6: ULEB128 overflow"
      | pos >= B.length bs = Left "ehframe6: truncated ULEB128"
      | otherwise =
          let byte = B.index bs pos
              acc2 = acc .|. (fromIntegral (byte .&. 0x7F) `shiftL` shift)
           in if byte .&. 0x80 == 0
                then Right (acc2, pos + 1)
                else go (pos + 1) (shift + 7) acc2

-- | Bounds-checked SLEB128 read; returns the value and next offset.
readSleb :: B.ByteString -> Int -> Either String (Int, Int)
readSleb bs off = go off 0 0
  where
    go pos shift acc
      | shift >= 64 = Left "ehframe6: SLEB128 overflow"
      | pos >= B.length bs = Left "ehframe6: truncated SLEB128"
      | otherwise =
          let byte = B.index bs pos
              acc2 = acc .|. (fromIntegral (byte .&. 0x7F) `shiftL` shift)
           in if byte .&. 0x80 == 0
                then
                  if shift < 64 && byte .&. 0x40 /= 0
                    then Right (acc2 - (1 `shiftL` (shift + 7)), pos + 1)
                    else Right (acc2, pos + 1)
                else go (pos + 1) (shift + 7) acc2

-- | Verify a CIE record and report its version and alignment facts.
verifyCie6 :: B.ByteString -> Either String CieInfo6
verifyCie6 bs = do
  if B.length bs < 4
    then Left "ehframe6: truncated CIE length prefix"
    else Right ()
  declared <- readU32LE bs 0
  if fromIntegral declared /= B.length bs - 4
    then Left "ehframe6: CIE length mismatch or trailing bytes"
    else Right ()
  if (4 + (fromIntegral declared :: Int)) `mod` 8 /= 0
    then Left "ehframe6: CIE record is not 8-byte aligned"
    else Right ()
  if B.length bs < 12
    then Left "ehframe6: truncated CIE header"
    else Right ()
  ident <- readU32LE bs 4
  if ident /= 0
    then Left "ehframe6: bad CIE id"
    else Right ()
  verByte <- Right (B.index bs 8)
  ver <-
    if verByte == 1
      then Right CieV1
      else
        if verByte == 3
          then Right CieV3
          else Left "ehframe6: unsupported CIE version (want 1 or 3)"
  if B.take 3 (B.drop 9 bs) /= cieAugment
    then Left "ehframe6: unsupported augmentation (want zR)"
    else Right ()
  let afterAug = 12
  afterVer <-
    case ver of
      CieV1 -> Right afterAug
      CieV3 -> do
        if B.length bs < afterAug + 2
          then Left "ehframe6: truncated CIE v3 header"
          else Right ()
        if B.index bs afterAug /= 0x08
          then Left "ehframe6: CIE v3 address size is not 8"
          else Right ()
        if B.index bs (afterAug + 1) /= 0x00
          then Left "ehframe6: CIE v3 segment size is not 0"
          else Right ()
        Right (afterAug + 2)
  (codeAlign, p1) <- readUleb bs afterVer
  if codeAlign /= cieCodeAlign
    then Left "ehframe6: unsupported code alignment (want 4)"
    else Right ()
  (dataAlign, p2) <- readSleb bs p1
  if dataAlign /= cieDataAlign
    then Left "ehframe6: unsupported data alignment (want -8)"
    else Right ()
  (retReg, p3) <- readUleb bs p2
  if retReg /= cieRaReg
    then Left "ehframe6: unsupported return column (want 30)"
    else Right ()
  (augLen, p4) <- readUleb bs p3
  if augLen /= 1
    then Left "ehframe6: unsupported augmentation length"
    else Right ()
  if p4 >= B.length bs
    then Left "ehframe6: truncated augmentation data"
    else Right ()
  if B.index bs p4 /= cieFdeEncoding
    then Left "ehframe6: unsupported FDE pointer encoding"
    else Right ()
  let rest = B.drop (p4 + 1) bs
  if B.length rest < 3
    then Left "ehframe6: truncated initial instructions"
    else Right ()
  if B.take 3 rest /= cieInitInsns
    then Left "ehframe6: unexpected initial instructions"
    else Right ()
  if B.any (/= 0) (B.drop 3 rest)
    then Left "ehframe6: CIE padding is not zero"
    else Right ()
  Right (CieInfo6 ver codeAlign dataAlign retReg)

-- ------------------------------------------------------------ DW_CFA opcodes

-- | @DW_CFA_def_cfa@.
dwCfaDefCfa :: Word8
dwCfaDefCfa = 0x0C

-- | @DW_CFA_remember_state@.
dwCfaRememberState :: Word8
dwCfaRememberState = 0x0A

-- | @DW_CFA_restore_state@.
dwCfaRestoreState :: Word8
dwCfaRestoreState = 0x0B

-- | @DW_CFA_AARCH64_negate_ra_state@: PAC-authenticate @LR@ on return.
dwCfaNegateRaState :: Word8
dwCfaNegateRaState = 0x2D

-- | @DW_CFA_def_cfa reg, off@: CFA is @reg + off@.
encDefCfa6 :: Word64 -> Word64 -> B.ByteString
encDefCfa6 reg off =
  B.concat [B.singleton dwCfaDefCfa, uleb reg, uleb off]

-- | A 5-bit general register field.
checkReg5 :: String -> Word8 -> Either String Word32
checkReg5 what r =
  if r > 31
    then Left (what ++ ": register out of range")
    else Right (fromIntegral r)

-- | DWARF register number of a callee-saved GPR: @x19@..@x30@ number
-- themselves.
dwarfRegOfGp :: Word8 -> Either String Word64
dwarfRegOfGp r =
  if r >= 19 && r <= 30
    then Right (fromIntegral r)
    else Left "cfa6: DW_CFA_offset of non-callee-save GPR (want x19..x30)"

-- | DWARF register number of a callee-saved FPR: @d8@..@d15@ are V
-- registers @64+8@..@64+15@.
dwarfRegOfFp :: Word8 -> Either String Word64
dwarfRegOfFp r =
  if r >= 8 && r <= 15
    then Right (64 + fromIntegral r)
    else Left "cfa6: DW_CFA_offset of non-callee-save FPR (want d8..d15)"

-- | Validate one CFA-relative save: a callee-saved DWARF register with a
-- negative 8-aligned offset inside the frame.
checkCfaSave6 :: Word32 -> (Word64, Int) -> Either String ()
checkCfaSave6 cfaOff (reg, negOff) = do
  if (reg >= 19 && reg <= 30) || (reg >= 72 && reg <= 79)
    then Right ()
    else Left "cfa6: DW_CFA_offset of non-callee-save register"
  if negOff >= 0 || negOff `mod` 8 /= 0
    then Left "cfa6: illegal CFA negative stack offset (want negative 8-aligned)"
    else Right ()
  if fromIntegral (negate negOff) > cfaOff
    then Left "cfa6: save offset outside the frame"
    else Right ()

-- | Encode one @DW_CFA_offset@ for a validated save: the short
-- @0x80|reg@ form for @x19@..@x30@, @DW_CFA_offset_extended@ (@0x05@)
-- for @d8@..@d15@ whose numbers do not fit the short form.
encOffset6 :: Word32 -> Word64 -> Int -> Either String B.ByteString
encOffset6 cfaOff reg negOff = do
  checkCfaSave6 cfaOff (reg, negOff)
  let factor = fromIntegral (negate negOff `div` 8) :: Word64
  if reg < 64
    then Right (B.cons (0x80 .|. fromIntegral reg) (uleb factor))
    else Right (B.concat [B.singleton 0x05, uleb reg, uleb factor])

-- | Encode a @DW_CFA_advance_loc*@ prefix for a byte delta: the delta
-- must be a whole number of 4-byte instructions, then the shortest of
-- @advance_loc@, @advance_loc1@, @advance_loc2@, @advance_loc4@ wins.
encAdvance6 :: Word32 -> Either String B.ByteString
encAdvance6 bytes = do
  if bytes `mod` 4 /= 0
    then Left "cfa6: advance is not a multiple of code alignment 4"
    else Right ()
  let units = bytes `div` 4
  if units <= 63
    then Right (B.singleton (0x40 .|. fromIntegral units))
    else
      if units <= 255
        then Right (B.pack [0x02, fromIntegral units])
        else
          if units <= 65535
            then Right (B.cons 0x03 (word16LE (fromIntegral units)))
            else Right (B.cons 0x04 (word32LE units))

-- | @DW_CFA_remember_state@.
encRememberState6 :: B.ByteString
encRememberState6 = B.singleton dwCfaRememberState

-- | @DW_CFA_restore_state@.
encRestoreState6 :: B.ByteString
encRestoreState6 = B.singleton dwCfaRestoreState

-- | @DW_CFA_AARCH64_negate_ra_state@.
encNegateRaState6 :: B.ByteString
encNegateRaState6 = B.singleton dwCfaNegateRaState

-- ------------------------------------------------------------ FDE

-- | An FDE for one frame: @pcBegin@ (unlinked: function offset),
-- @pcRange@ (function length), @CFA = x29 + cfaOff@, CFA-relative
-- (negative, 8-aligned) GPR and FPR saves, the prologue @advance@ in
-- bytes, and whether @LR@ is PAC-signed (controls @negate_ra_state@).
data FdeDesc6 = FdeDesc6
  { fdePcBegin :: Word64
  , fdePcRange :: Word32
  , fdeCfaOff :: Word32
  , fdeGpSaves :: [(Word8, Int)]
  , fdeFpSaves :: [(Word8, Int)]
  , fdeAdvance :: Word32
  , fdeSigned :: Bool
  }
  deriving (Eq, Show)

-- | Facts re-derived from FDE bytes by 'verifyFde6'.
data FdeInfo6 = FdeInfo6
  { fi6Range :: Word32
  , fi6Advance :: Word32
  , fi6CfaReg :: Word64
  , fi6CfaOff :: Word64
  , fi6Saves :: [(Word64, Int)]
  , fi6Negate :: Bool
  }
  deriving (Eq, Show)

-- Note [B3 AArch64 NCG Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The SIMD frame lowering and the FDE walker carried the same
-- quadratic habits as the scalar unwinder: @cfiDefs6 st ++ [(reg,
-- off)]@ appended per CFI rule (O(N^2) over an N-rule program),
-- @x29offs6@ filtered and @lastOff6@ scanned in two more passes, and
-- FP/LR presence ran two 'elemDwarf6' linear scans. B3 accumulates
-- walker rules in reverse (O(1) cons) and reverses once in
-- 'verifyFde6'; the frame-rule lookup fuses into one 'lastX29Off6'
-- traversal; presence checks build one strict 'Set' per list in a
-- single pass. Emission uses strict 'Builder' folds (no
-- @[ByteString]@ chunk lists), the SVE spill concatenates chunks once,
-- and blob decoders walk bytes by offset. All words, records, and
-- refusal reasons are unchanged.
--
-- See Note [B3 AArch64 NCG Perf] in AArch64NcgPeephole for the
-- slice-wide single-pass discipline.

-- | True iff both registers occur in a save list: one strict pass
-- building a 'Set' instead of two linear scans.
hasBothSaves :: (Ord r) => r -> r -> [(r, a)] -> Bool
hasBothSaves r1 r2 saves =
  let regs = Set.fromList (map fst saves)
   in Set.member r1 regs && Set.member r2 regs

-- | Map GPR saves to DWARF saves, validating the register class.
dwarfGpSaves :: [(Word8, Int)] -> Either String [(Word64, Int)]
dwarfGpSaves saves =
  case saves of
    [] -> Right []
    ((r, o) : rest) -> do
      dr <- dwarfRegOfGp r
      more <- dwarfGpSaves rest
      Right ((dr, o) : more)

-- | Map FPR saves to DWARF saves, validating the register class.
dwarfFpSaves :: [(Word8, Int)] -> Either String [(Word64, Int)]
dwarfFpSaves saves =
  case saves of
    [] -> Right []
    ((r, o) : rest) -> do
      dr <- dwarfRegOfFp r
      more <- dwarfFpSaves rest
      Right ((dr, o) : more)

-- | The CIE-pointer field value when the FDE directly follows the
-- canonical CIE record: the FDE's @cie_pointer@ is the CIE's size.
fdeCiePtr6 :: CieVersion -> Word32
fdeCiePtr6 ver = cieRecordBytes6 ver

-- | Encode the CFI program @advance; def_cfa x29,N; offsets...;
-- [negate]@: @negate_ra_state@ is emitted if and only if the frame is
-- PAC-signed, and always after at least one save.
encodeCfaProgram6 :: FdeDesc6 -> Either String B.ByteString
encodeCfaProgram6 desc = do
  if fdeCfaOff desc < 16 || fdeCfaOff desc `mod` 16 /= 0
    then Left "fde6: CFA offset must be a 16-aligned frame size"
    else Right ()
  gpDwarf <- dwarfGpSaves (fdeGpSaves desc)
  fpDwarf <- dwarfFpSaves (fdeFpSaves desc)
  mapM_ (checkCfaSave6 (fdeCfaOff desc)) gpDwarf
  mapM_ (checkCfaSave6 (fdeCfaOff desc)) fpDwarf
  if null (fdeGpSaves desc) && null (fdeFpSaves desc)
    then Right ()
    else
      if hasBothSaves (29 :: Word8) 30 (fdeGpSaves desc)
        then Right ()
        else Left "fde6: FP/LR saves are missing"
  adv <- encAdvance6 (fdeAdvance desc)
  let defcfa = encDefCfa6 29 (fromIntegral (fdeCfaOff desc))
  gpOffs <- mapM (\(dr, o) -> encOffset6 (fdeCfaOff desc) dr o) gpDwarf
  fpOffs <- mapM (\(dr, o) -> encOffset6 (fdeCfaOff desc) dr o) fpDwarf
  let neg =
        if fdeSigned desc
          then [encNegateRaState6]
          else []
      -- Single 'Builder' fold over the offset chunks (no @(++)@
      -- chains over per-save lists): byte-identical to the old
      -- @B.concat ([adv, defcfa] ++ gpOffs ++ fpOffs ++ neg)@.
      prog =
        BL.toStrict
          (BB.toLazyByteString
            (BB.byteString adv <> BB.byteString defcfa <> foldMap BB.byteString gpOffs <> foldMap BB.byteString fpOffs <> foldMap BB.byteString neg))
  Right prog

-- | Encode one FDE record: length prefix, CIE pointer, @u64 pc_begin@,
-- @u32 pc_range@, empty augmentation body, then the CFI program, padded
-- with @DW_CFA_nop@ to 8-byte alignment.
encodeFde6 :: FdeDesc6 -> Word32 -> Either String B.ByteString
encodeFde6 desc ciePtr = do
  if fdePcRange desc == 0
    then Left "fde6: empty PC range"
    else Right ()
  prog <- encodeCfaProgram6 desc
  let body =
        B.concat
          [ word32LE ciePtr
          , word64LE (fdePcBegin desc)
          , word32LE (fdePcRange desc)
          , B.singleton 0x00
          , prog
          ]
      padded = padRecord body
  Right (B.concat [word32LE (fromIntegral (B.length padded)), padded])

-- ------------------------------------------------------------ CFI walk

-- | Walker state: total advance in bytes, every @DW_CFA_def_cfa@ rule,
-- every save, PAC-negate flag, remember-state depth, whether a
-- @def_cfa@ has been seen, and the save count. Rule lists accumulate in
-- reverse during the walk (O(1) cons per rule) and are reversed once by
-- 'verifyFde6', so consumers still observe program order.
data CfiState6 = CfiState6
  { cfiAdv6 :: Word32
  , cfiDefs6 :: [(Word64, Word64)]
  , cfiSaves6 :: [(Word64, Int)]
  , cfiNegate6 :: Bool
  , cfiDepth6 :: Int
  , cfiDefSeen6 :: Bool
  }
  deriving (Eq, Show)

-- | Empty walker state.
emptyCfi6 :: CfiState6
emptyCfi6 = CfiState6 0 [] [] False 0 False

-- | Add a byte advance, failing on @Word32@ overflow.
addAdvance6 :: CfiState6 -> Word32 -> Either String CfiState6
addAdvance6 st delta =
  if delta > 0xFFFFFFFF - cfiAdv6 st
    then Left "fde6: advance overflows the PC range"
    else
      Right
        ( CfiState6
            (cfiAdv6 st + delta)
            (cfiDefs6 st)
            (cfiSaves6 st)
            (cfiNegate6 st)
            (cfiDepth6 st)
            (cfiDefSeen6 st)
        )

-- | Walk one CFI program; unknown opcodes and misplaced PAC
-- terminators fail closed.
walkCfi6
  :: B.ByteString -> Int -> Int -> Bool -> CfiState6 -> Either String CfiState6
walkCfi6 bs pos end expectSigned st
  | pos == end = Right st
  | pos > end = Left "fde6: CFI overrun"
  | otherwise = do
      let op = B.index bs pos
      if op == 0x00
        then walkCfi6 bs (pos + 1) end expectSigned st
        else
          if op >= 0x40 && op <= 0x7F
            then do
              st2 <- addAdvance6 st (fromIntegral (op - 0x40) * 4)
              walkCfi6 bs (pos + 1) end expectSigned st2
            else
              if op == 0x02
                then do
                  if pos + 1 >= end
                    then Left "fde6: truncated advance_loc1"
                    else Right ()
                  let delta = fromIntegral (B.index bs (pos + 1)) * 4 :: Word32
                  st2 <- addAdvance6 st delta
                  walkCfi6 bs (pos + 2) end expectSigned st2
                else
                  if op == 0x03
                    then do
                      loc <- readU16LE bs (pos + 1)
                      if pos + 3 > end
                        then Left "fde6: truncated advance_loc2"
                        else Right ()
                      st2 <- addAdvance6 st (fromIntegral loc * 4)
                      walkCfi6 bs (pos + 3) end expectSigned st2
                    else
                      if op == 0x04
                        then do
                          loc <- readU32LE bs (pos + 1)
                          if pos + 5 > end
                            then Left "fde6: truncated advance_loc4"
                            else Right ()
                          if loc > 0x3FFFFFFF
                            then Left "fde6: advance_loc4 overflows the PC range"
                            else Right ()
                          st2 <- addAdvance6 st (loc * 4)
                          walkCfi6 bs (pos + 5) end expectSigned st2
                        else
                          if op == 0x0C
                            then do
                              (reg, p1) <- readUleb bs (pos + 1)
                              (off, p2) <- readUleb bs p1
                              if p2 > end
                                then Left "fde6: truncated def_cfa"
                                else Right ()
                              walkCfi6 bs p2 end expectSigned
                                ( CfiState6
                                    (cfiAdv6 st)
                                    ((reg, off) : cfiDefs6 st)
                                    (cfiSaves6 st)
                                    (cfiNegate6 st)
                                    (cfiDepth6 st)
                                    True
                                )
                            else
                              if op == 0x05
                                then do
                                  (reg, p1) <- readUleb bs (pos + 1)
                                  (factor, p2) <- readUleb bs p1
                                  if p2 > end
                                    then Left "fde6: truncated offset_extended"
                                    else Right ()
                                  recordSave6 bs p2 end expectSigned st reg factor
                                else
                                  if op >= 0x80
                                    then do
                                      let reg = fromIntegral (op .&. 0x3F) :: Word64
                                      (factor, p1) <- readUleb bs (pos + 1)
                                      if p1 > end
                                        then Left "fde6: truncated offset"
                                        else Right ()
                                      recordSave6 bs p1 end expectSigned st reg factor
                                    else
                                      if op == 0x0A
                                        then
                                          walkCfi6 bs (pos + 1) end expectSigned
                                            ( CfiState6
                                                (cfiAdv6 st)
                                                (cfiDefs6 st)
                                                (cfiSaves6 st)
                                                (cfiNegate6 st)
                                                (cfiDepth6 st + 1)
                                                (cfiDefSeen6 st)
                                            )
                                        else
                                          if op == 0x0B
                                            then do
                                              if cfiDepth6 st <= 0
                                                then Left "fde6: restore_state without remember_state"
                                                else Right ()
                                              walkCfi6 bs (pos + 1) end expectSigned
                                                ( CfiState6
                                                    (cfiAdv6 st)
                                                    (cfiDefs6 st)
                                                    (cfiSaves6 st)
                                                    (cfiNegate6 st)
                                                    (cfiDepth6 st - 1)
                                                    (cfiDefSeen6 st)
                                                )
                                            else
                                              if op == 0x2D
                                                then do
                                                  if not (cfiDefSeen6 st)
                                                    then Left "fde6: invalid PAC negate_ra_state ordering (before def_cfa)"
                                                    else Right ()
                                                  if null (cfiSaves6 st)
                                                    then Left "fde6: invalid PAC negate_ra_state ordering (no saved LR)"
                                                    else Right ()
                                                  if not expectSigned
                                                    then Left "fde6: invalid PAC negate_ra_state ordering (unsigned frame)"
                                                    else Right ()
                                                  walkCfi6 bs (pos + 1) end expectSigned
                                                    ( CfiState6
                                                        (cfiAdv6 st)
                                                        (cfiDefs6 st)
                                                        (cfiSaves6 st)
                                                        True
                                                        (cfiDepth6 st)
                                                        (cfiDefSeen6 st)
                                                    )
                                                else
                                                  if op >= 0xC0 || op == 0x06
                                                    then do
                                                      p1 <-
                                                        if op == 0x06
                                                          then do
                                                            (_, q) <- readUleb bs (pos + 1)
                                                            if q > end
                                                              then Left "fde6: truncated restore_extended"
                                                              else Right q
                                                          else Right (pos + 1)
                                                      walkCfi6 bs p1 end expectSigned st
                                                    else Left "fde6: unknown CFI opcode"

-- | Record one @DW_CFA_offset@ save: the CFA rule must already be
-- established and the factor must be a live in-frame slot.
recordSave6
  :: B.ByteString
  -> Int
  -> Int
  -> Bool
  -> CfiState6
  -> Word64
  -> Word64
  -> Either String CfiState6
recordSave6 bs p1 end expectSigned st reg factor = do
  if not (cfiDefSeen6 st)
    then Left "fde6: DW_CFA_offset before DW_CFA_def_cfa"
    else Right ()
  if factor == 0 || factor > 0x1FFFFFFF
    then Left "fde6: offset factor out of range"
    else Right ()
  let negOff = negate (fromIntegral factor * 8)
  walkCfi6 bs p1 end expectSigned
    ( CfiState6
        (cfiAdv6 st)
        (cfiDefs6 st)
        ((reg, negOff) : cfiSaves6 st)
        (cfiNegate6 st)
        (cfiDepth6 st)
        (cfiDefSeen6 st)
    )

-- | Most recent @x29@-based @DW_CFA_def_cfa@ offset, if any: fuses
-- the old @x29offs6@ filter and @lastOff6@ scan into one strict
-- tail-recursive traversal.
lastX29Off6 :: [(Word64, Word64)] -> Maybe Word64
lastX29Off6 = go Nothing
  where
    go :: Maybe Word64 -> [(Word64, Word64)] -> Maybe Word64
    go acc [] = acc
    go acc ((r, o) : rest) =
      if r == 29
        then go (Just o) rest
        else go acc rest

-- | Most recent offset, if any. Later rules (such as an epilogue switch
-- back to @def_cfa sp+0@) never erase the frame rule the saves are
-- validated against.
-- | Verify FDE bytes against the NCG contract and report the facts.
verifyFde6 :: Word32 -> Bool -> B.ByteString -> Either String FdeInfo6
verifyFde6 expectCie expectSigned bs = do
  if B.length bs < 4
    then Left "fde6: truncated FDE length prefix"
    else Right ()
  declared <- readU32LE bs 0
  if fromIntegral declared /= B.length bs - 4
    then Left "fde6: FDE length mismatch or trailing bytes"
    else Right ()
  if (4 + (fromIntegral declared :: Int)) `mod` 8 /= 0
    then Left "fde6: FDE record is not 8-byte aligned"
    else Right ()
  if B.length bs < 21
    then Left "fde6: truncated FDE header"
    else Right ()
  cieOff <- readU32LE bs 4
  if cieOff /= expectCie
    then Left "fde6: mismatched .eh_frame CIE pointer"
    else Right ()
  _ <- readU64LE bs 8
  range <- readU32LE bs 16
  if range == 0
    then Left "fde6: empty PC range"
    else Right ()
  if B.index bs 20 /= 0x00
    then Left "fde6: unsupported augmentation data"
    else Right ()
  let end = B.length bs
  st <- walkCfi6 bs 21 end expectSigned emptyCfi6
  if cfiDepth6 st /= 0
    then Left "fde6: unbalanced remember_state"
    else Right ()
  if cfiAdv6 st > range
    then Left "fde6: advance overshoots the PC range"
    else Right ()
  -- The walker accumulates in reverse; one @reverse@ per list restores
  -- program order for validation (O(N) total, no quadratic append).
  let defs = reverse (cfiDefs6 st)
      saves = reverse (cfiSaves6 st)
  case lastX29Off6 defs of
    Nothing -> Left "fde6: missing x29-based DW_CFA_def_cfa"
    Just off -> do
      if off < 16 || off `mod` 16 /= 0
        then Left "fde6: CFA offset must be a 16-aligned frame size"
        else Right ()
      mapM_ (checkCfaSave6 (fromIntegral off)) saves
      if null saves
        then Right (FdeInfo6 range (cfiAdv6 st) 29 off saves (cfiNegate6 st))
        else
          if hasBothSaves (29 :: Word64) 30 saves
            then Right (FdeInfo6 range (cfiAdv6 st) 29 off saves (cfiNegate6 st))
            else Left "fde6: FP/LR saves are missing"

-- ------------------------------------------------------------ Darwin compact unwind

-- | Darwin compact-unwind mode emitted by the NCG.
data CuMode6
  = CuFrameless6
  | CuDwarf6
  | CuFrame6
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | @UNWIND_ARM64_MODE_FRAMELESS@: @0x02000000 | stackBytes@.
cuModeFrameless6 :: Word32
cuModeFrameless6 = 0x02000000

-- | @UNWIND_ARM64_MODE_DWARF@: @0x03000000 | fdeContentOff@.
cuModeDwarf6 :: Word32
cuModeDwarf6 = 0x03000000

-- | @UNWIND_ARM64_MODE_FRAME@: framed functions described inline. The
-- NCG never emits this mode (framed functions go through @DWARF@ mode
-- backed by the FDE), but the decoder recognises it so an unexpected
-- toolchain @FRAME@ entry fails the cross-check instead of aliasing a
-- @DWARF@ entry.
arm64ModeFrame :: Word32
arm64ModeFrame = 0x04000000

-- | Compact-unwind mode mask.
cuModeMask6 :: Word32
cuModeMask6 = 0x0F000000

-- | @UNWIND_ARM64_FRAME_*@ pair bit for one canonical GPR pair.
frameGpBit :: Word8 -> Word8 -> Either String Word32
frameGpBit a b =
  if a == 19 && b == 20
    then Right 0x00000001
    else
      if a == 21 && b == 22
        then Right 0x00000002
        else
          if a == 23 && b == 24
            then Right 0x00000004
            else
              if a == 25 && b == 26
                then Right 0x00000008
                else
                  if a == 27 && b == 28
                    then Right 0x00000010
                    else Left "compact6: FRAME pair is not a canonical x19..x28 pair"

-- | @UNWIND_ARM64_FRAME_*@ pair bit for one canonical FPR pair.
frameDpBit :: Word8 -> Word8 -> Either String Word32
frameDpBit a b =
  if a == 8 && b == 9
    then Right 0x00000020
    else
      if a == 10 && b == 11
        then Right 0x00000040
        else
          if a == 12 && b == 13
            then Right 0x00000080
            else
              if a == 14 && b == 15
                then Right 0x00000100
                else Left "compact6: FRAME pair is not a canonical d8..d15 pair"

-- | Bitwise OR over a list of pair bits.
orBits6 :: [Word32] -> Word32
orBits6 bits =
  case bits of
    [] -> 0
    (b : rest) -> b .|. orBits6 rest

-- | Map GPR pairs to their @FRAME@ payload bits.
frameGpBits :: [(Word8, Word8)] -> Either String [Word32]
frameGpBits pairs =
  case pairs of
    [] -> Right []
    ((a, b) : rest) -> do
      bit <- frameGpBit a b
      more <- frameGpBits rest
      Right (bit : more)

-- | Map FPR pairs to their @FRAME@ payload bits.
frameDpBits :: [(Word8, Word8)] -> Either String [Word32]
frameDpBits pairs =
  case pairs of
    [] -> Right []
    ((a, b) : rest) -> do
      bit <- frameDpBit a b
      more <- frameDpBits rest
      Right (bit : more)

-- | Encode an @ARM64_MODE_FRAME@ entry for canonical callee-saved
-- pairs. The NCG itself never emits this mode; the encoder exists so
-- the cross-check can name the exact @FRAME@ word a frame would carry.
encCUFrame6 :: [(Word8, Word8)] -> [(Word8, Word8)] -> Either String Word32
encCUFrame6 gpPairs dpPairs = do
  if null gpPairs && null dpPairs
    then Left "compact6: FRAME entry with no saved pairs"
    else Right ()
  gp <- frameGpBits gpPairs
  dp <- frameDpBits dpPairs
  Right (arm64ModeFrame .|. orBits6 (gp ++ dp))

-- | Decode a compact encoding. Only the @FRAMELESS@, @DWARF@ and
-- @FRAME@ modes are recognised.
decodeCU6 :: Word32 -> Either String (CuMode6, Word32)
decodeCU6 word =
  let mode = word .&. cuModeMask6
   in if mode == cuModeFrameless6
        then Right (CuFrameless6, word .&. 0x00FFFFFF)
        else
          if mode == cuModeDwarf6
            then Right (CuDwarf6, word .&. 0x00FFFFFF)
            else
              if mode == arm64ModeFrame
                then Right (CuFrame6, word .&. 0x00FFFFFF)
                else Left "compact6: unsupported mode (want FRAMELESS/DWARF/FRAME)"

-- | Map an FDE descriptor to its compact-unwind word: frameless
-- functions (no saves) get @FRAMELESS@ with the frame size, framed
-- functions get @DWARF@ mode referencing the FDE content offset.
compactForFde6 :: FdeDesc6 -> Word32 -> Either String Word32
compactForFde6 desc fdeOff =
  if null (fdeGpSaves desc) && null (fdeFpSaves desc)
    then do
      if fdeCfaOff desc > 0x00FFFFFF
        then Left "compact6: frameless stack size exceeds 24 bits"
        else Right ()
      Right (cuModeFrameless6 .|. fdeCfaOff desc)
    else do
      if fdeOff > 0x00FFFFFF
        then Left "compact6: DWARF FDE offset exceeds 24 bits"
        else Right ()
      Right (cuModeDwarf6 .|. fdeOff)

-- | Cross-check an FDE descriptor against a compact-unwind word and the
-- FDE content offset it should reference.
crossCheckCompact6 :: FdeDesc6 -> Word32 -> Word32 -> Either String ()
crossCheckCompact6 desc cuWord fdeOff = do
  want <- compactForFde6 desc fdeOff
  if want /= cuWord
    then Left "compact6: compact/FDE cross-check mismatch"
    else Right ()

-- ------------------------------------------------------------ crypto and CRC32

-- | @PMULL Vd.8H, Vn.8B, Vm.8B@: carryless polynomial multiply of eight
-- byte lanes into eight halfword lanes.
encPmull :: Word8 -> Word8 -> Word8 -> Either String Word32
encPmull vd vn vm = do
  d <- checkReg5 "PMULL" vd
  n <- checkReg5 "PMULL" vn
  m <- checkReg5 "PMULL" vm
  Right
    ( 0x0E000000
        .|. (1 `shiftL` 21)
        .|. (m `shiftL` 16)
        .|. (0x38 `shiftL` 10)
        .|. (n `shiftL` 5)
        .|. d
    )

-- | Shared AES-round shape: @0x4E28__00 | (vn << 5) | vd@ with the
-- per-round opcode byte pinned by the toolchain.
aesRound :: Word32 -> Word8 -> Word8 -> Either String Word32
aesRound base vd vn = do
  d <- checkReg5 "AES" vd
  n <- checkReg5 "AES" vn
  Right (base .|. (n `shiftL` 5) .|. d)

-- | @AESE Vd.16B, Vn.16B@: one AES encryption round.
encAese :: Word8 -> Word8 -> Either String Word32
encAese = aesRound 0x4E284800

-- | @AESD Vd.16B, Vn.16B@: one AES decryption round.
encAesd :: Word8 -> Word8 -> Either String Word32
encAesd = aesRound 0x4E285800

-- | @AESMC Vd.16B, Vn.16B@: AES MixColumns.
encAesmc :: Word8 -> Word8 -> Either String Word32
encAesmc = aesRound 0x4E286800

-- | @CRC32X Wd, Wn, Xm@: 64-bit CRC-32 checksum update.
encCrc32x :: Word8 -> Word8 -> Word8 -> Either String Word32
encCrc32x wd wn xm = do
  d <- checkReg5 "CRC32X" wd
  n <- checkReg5 "CRC32X" wn
  m <- checkReg5 "CRC32X" xm
  Right
    ( 0x9AC00000
        .|. (m `shiftL` 16)
        .|. (0x13 `shiftL` 10)
        .|. (n `shiftL` 5)
        .|. d
    )

-- | @CRC32CB Wd, Wn, Wm@: byte CRC-32C (Castagnoli) checksum update.
encCrc32cb :: Word8 -> Word8 -> Word8 -> Either String Word32
encCrc32cb wd wn wm = do
  d <- checkReg5 "CRC32CB" wd
  n <- checkReg5 "CRC32CB" wn
  m <- checkReg5 "CRC32CB" wm
  Right
    ( 0x1AC00000
        .|. (m `shiftL` 16)
        .|. (0x14 `shiftL` 10)
        .|. (n `shiftL` 5)
        .|. d
    )

-- ------------------------------------------------------------ multi-vector LD1/ST1

-- | Register-count opcode for @LD1@\/@ST1@ multiple structures: @1@,
-- @2@, @3@, @4@ registers map to @7, 0xA, 6, 2@.
multiOpcode :: String -> Int -> Either String Word32
multiOpcode what nRegs =
  if nRegs == 1
    then Right 7
    else
      if nRegs == 2
        then Right 0x0A
        else
          if nRegs == 3
            then Right 6
            else
              if nRegs == 4
                then Right 2
                else Left (what ++ ": register count out of range (want 1..4)")

-- | Shared multi-structure shape: 128-bit vectors (@Q = 1@), @L@
-- selects load\/store, the count opcode rides at bits @15:12@, and the
-- vector run @vt..vt+nRegs-1@ must not wrap past @v31@.
multiMem :: String -> Word32 -> NeonWidth -> Int -> Word8 -> Word8 -> Either String Word32
multiMem what l w nRegs vt xn = do
  q <- checkQ128 what w
  opc <- multiOpcode what nRegs
  t <- checkReg5 what vt
  n <- checkReg5 what xn
  if fromIntegral vt + nRegs > 32
    then Left (what ++ ": vector run overruns v31")
    else Right ()
  Right
    ( (q `shiftL` 30)
        .|. (0x0C `shiftL` 24)
        .|. (l `shiftL` 22)
        .|. (opc `shiftL` 12)
        .|. (n `shiftL` 5)
        .|. t
    )

-- | @LD1 {Vt.16B-Vt+n.16B}, [Xn]@: load @1@..@4@ consecutive vectors.
encLd1Multi :: NeonWidth -> Int -> Word8 -> Word8 -> Either String Word32
encLd1Multi = multiMem "LD1M" 1

-- | @ST1 {Vt.16B-Vt+n.16B}, [Xn]@: store @1@..@4@ consecutive vectors.
encSt1Multi :: NeonWidth -> Int -> Word8 -> Word8 -> Either String Word32
encSt1Multi = multiMem "ST1M" 0

-- ------------------------------------------------------------ SVE frame saves

-- | SVE @ADDVL@ immediate range: @-32@..@31@ vector lengths.
checkAddvlImm :: Int -> Either String Int
checkAddvlImm imm =
  if imm >= -32 && imm <= 31
    then Right imm
    else Left "ADDVL: immediate out of range (want -32..31)"

-- | @ADDVL Xd, Xn, #imm@: advance by a signed count of vector lengths.
encAddvl :: Word8 -> Word8 -> Int -> Either String Word32
encAddvl xd xn imm = do
  d <- checkReg5 "ADDVL" xd
  n <- checkReg5 "ADDVL" xn
  k <- checkAddvlImm imm
  Right (0x04205000 .|. (n `shiftL` 16) .|. ((fromIntegral (k .&. 0x3F)) `shiftL` 5) .|. d)

-- | A predicate register field; @p16@ and above do not exist.
checkPredReg :: String -> Word8 -> Either String Word32
checkPredReg what r =
  if r > 15
    then Left (what ++ ": predicate register out of range")
    else Right (fromIntegral r)

-- | @MUL VL@ scaled offset range: @-8@..@7@.
checkSveOff :: String -> Int -> Either String Int
checkSveOff what off =
  if off >= -8 && off <= 7
    then Right off
    else Left (what ++ ": MUL VL offset out of range (want -8..7)")

-- | Shared predicated-store shape: @isZ@ selects the @Z@ (@VL@-scaled)
-- versus @P@ (@VL\/8@-scaled) form, negative offsets set the sign block
-- at bits @21:16@, and the low three offset bits ride at @12:10@.
sveStore :: String -> Word32 -> Word8 -> Word8 -> Int -> Either String Word32
sveStore what isZ pt rn off = do
  t <- checkReg5 what pt
  n <- checkReg5 what rn
  k <- checkSveOff what off
  let neg = if k < 0 then 0x3F0000 else 0
  Right
    ( 0xE5800000
        .|. (isZ `shiftL` 14)
        .|. neg
        .|. ((fromIntegral (k .&. 7)) `shiftL` 10)
        .|. (n `shiftL` 5)
        .|. t
    )

-- | @STR Pt, [Rn, #off, MUL VL]@: store one predicate register.
encStrP :: Word8 -> Word8 -> Int -> Either String Word32
encStrP pt rn off = do
  _ <- checkPredReg "STR.P" pt
  sveStore "STR.P" 0 pt rn off

-- | @STR Zt, [Rn, #off, MUL VL]@: store one vector register.
encStrZ :: Word8 -> Word8 -> Int -> Either String Word32
encStrZ zt rn off = do
  _ <- checkReg5 "STR.Z" zt
  sveStore "STR.Z" 1 zt rn off

-- | A planned SVE spill: the predicate and vector registers to save
-- (strictly ascending) and the counted size in predicate widths.
data SvePlan = SvePlan
  { svePreds :: [Word8]
  , sveZregs :: [Word8]
  , sveNeedSlots :: Int
  }
  deriving (Eq, Show)

-- | Fail unless the register list is strictly ascending.
checkAsc6 :: String -> [Word8] -> Either String ()
checkAsc6 what regs =
  case regs of
    [] -> Right ()
    [_] -> Right ()
    (a : b : rest) ->
      if a < b
        then checkAsc6 what (b : rest)
        else Left (what ++ ": registers are not strictly ascending")

-- | Fail unless every predicate is a frame predicate (@P4@..@P15@).
checkFramePreds :: [Word8] -> Either String ()
checkFramePreds regs =
  case regs of
    [] -> Right ()
    (r : rest) ->
      if r >= 4 && r <= 15
        then checkFramePreds rest
        else Left "sve: predicate spill outside P4..P15"

-- | Fail unless every vector is a frame vector (@Z8@..@Z23@).
checkFrameZregs :: [Word8] -> Either String ()
checkFrameZregs regs =
  case regs of
    [] -> Right ()
    (r : rest) ->
      if r >= 8 && r <= 23
        then checkFrameZregs rest
        else Left "sve: Z spill outside Z8..Z23"

-- | Count list elements in one strict tail-recursive traversal (the
-- old @1 + countRegs rest@ built a thunk chain over the list).
countRegs :: [Word8] -> Int
countRegs = go 0
  where
    go :: Int -> [Word8] -> Int
    go acc [] = acc
    go acc (_ : rest) =
      let acc' = acc + 1
       in acc' `seq` go acc' rest

-- | Plan a vector-length-agnostic spill: @P@ registers cost one
-- predicate slot each, @Z@ registers cost eight. The budget must be
-- 16-byte aligned; a spill that does not fit, an empty save, or a
-- window wider than one @P@ block or eight @Z@ registers fails closed.
sveFramePlan :: Int -> [Word8] -> [Word8] -> Either String SvePlan
sveFramePlan budgetBytes preds zregs = do
  if budgetBytes <= 0
    then Left "sve: non-positive stack budget"
    else Right ()
  if budgetBytes `mod` 16 /= 0
    then Left "sve: budget is not 16-byte aligned"
    else Right ()
  checkAsc6 "sve-preds" preds
  checkAsc6 "sve-zregs" zregs
  checkFramePreds preds
  checkFrameZregs zregs
  let nP = countRegs preds
      nZ = countRegs zregs
  if nP == 0 && nZ == 0
    then Left "sve: empty SVE save"
    else Right ()
  if nP > 8
    then Left "sve: predicate window exceeds one VL (multi-window lowering not emitted)"
    else Right ()
  if nZ > 8
    then Left "sve: Z window exceeds eight VL (multi-window lowering not emitted)"
    else Right ()
  let need = nP + 8 * nZ
  if need * 8 > budgetBytes
    then Left "sve: spill exceeding aligned stack budget"
    else Right ()
  Right (SvePlan preds zregs need)

-- | Emit the spill word sequence: @ADDVL SP, SP, #-1@ plus @STR P@
-- for a predicate window, then @ADDVL SP, SP, #-nZ@ plus @STR Z@ for a
-- vector window. Every offset stays inside @-8@..@7@ by construction:
-- predicate @i@ sits at @i - 8@ (bottom of the one-VL window), vector
-- @j@ sits at @j - nZ@.
sveSpillWords :: SvePlan -> Either String [Word32]
sveSpillWords plan = do
  let preds = svePreds plan
      zregs = sveZregs plan
      nZ = countRegs zregs
  predAlloc <-
    case preds of
      [] -> Right []
      (_ : _) -> do
        w <- encAddvl 31 31 (-1)
        Right [w]
  predStores <- predStores6 preds 0
  zAlloc <-
    case zregs of
      [] -> Right []
      (_ : _) -> do
        w <- encAddvl 31 31 (negate nZ)
        Right [w]
  zStores <- zStores6 zregs 0 nZ
  -- Single chunk concatenation (no left-nested @(++)@ chain copying
  -- the predicate prefix once per chunk).
  Right (concat [predAlloc, predStores, zAlloc, zStores])

-- | @STR P@ words for predicates at ascending unit offsets.
predStores6 :: [Word8] -> Int -> Either String [Word32]
predStores6 regs i =
  case regs of
    [] -> Right []
    (r : rest) -> do
      w <- encStrP r 31 (i - 8)
      more <- predStores6 rest (i + 1)
      Right (w : more)

-- | @STR Z@ words for vectors at ascending @MUL VL@ offsets.
zStores6 :: [Word8] -> Int -> Int -> Either String [Word32]
zStores6 regs j nZ =
  case regs of
    [] -> Right []
    (r : rest) -> do
      w <- encStrZ r 31 (j - nZ)
      more <- zStores6 rest (j + 1) nZ
      Right (w : more)

-- ------------------------------------------------------------ blob verifier

-- | Magic prefix of a canonical Slice 6 word blob.
ehSimdMagic :: B.ByteString
ehSimdMagic = B.pack [0x41, 0x41, 0x52, 0x43, 0x48, 0x36, 0x34, 0x36]
-- ASCII "AARCH646".

-- | Encode words as @magic <> countLE32 <> wordsLE32@. Single
-- strict 'Builder' pass computing the count and the body together
-- (no @[ByteString]@ chunk list).
encodeEhSimdBlob :: [Word32] -> B.ByteString
encodeEhSimdBlob ws =
  BL.toStrict
    (BB.toLazyByteString (BB.byteString ehSimdMagic <> BB.word32LE (fromIntegral n) <> body))
  where
    (n, body) = go 0 mempty ws
    go :: Int -> BB.Builder -> [Word32] -> (Int, BB.Builder)
    go acc bb [] = (acc, bb)
    go acc bb (w : rest) =
      let acc' = acc + 1
       in acc' `seq` go acc' (bb <> BB.word32LE w) rest

-- | Verify a blob header and decode its words.
verifyEhSimdBlob :: B.ByteString -> Either String [Word32]
verifyEhSimdBlob bs = do
  if B.length bs < 12
    then Left "blob: truncated header"
    else Right ()
  if B.take 8 bs /= ehSimdMagic
    then Left "blob: bad magic"
    else Right ()
  n <- readU32LE bs 8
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
          w <- readU32LE bs off
          go (off + 4) (w : acc)
