-- SPDX-License-Identifier: Apache-2.0
-- | Structured @.eh_frame@ DWARF CFI and Darwin @__compact_unwind_@
-- verification for the direct native code generator.
--
-- Covers the object-format mapping (Mach-O @__TEXT,__eh_frame@ plus
-- @__LD,__compact_unwind@ versus ELF64 @.eh_frame@ with no compact
-- unwind), the pinned AArch64 @CIE@ (@zR@, @code_align = 1@,
-- @data_align = -8@, return register 30), @FDE@ construction and parsing
-- for FP-based frames, and the 32-bit Darwin compact encodings the NCG
-- emits (@FRAMELESS@ stack sizes and @DWARF@-mode FDE references).
--
-- The NCG never emits @FRAME@-mode compact entries: every framed function
-- goes through @DWARF@ mode backed by the @FDE@, matching the observed
-- Apple toolchain behavior (@clang -arch arm64@ lowers @.cfi_*@ frames to
-- @DWARF@-mode entries, reserving @FRAMELESS@ for frameless functions).
-- Decoding a @FRAME@-mode word therefore fails closed.
--
-- Every reader is bounds-checked: truncated @CIE@\/@FDE@ blobs, bad
-- magic, overshooting advances, out-of-frame save offsets, and unknown
-- CFI opcodes all fail closed with a @Left@ reason. Layouts are pinned
-- against @clang@\/@dwarfdump@\/@objdump@ artifacts rather than copied
-- from any existing emitter, so this module stays an independent
-- differential oracle for the linker.
--
-- See Note [AArch64 NCG unwind info].
module AArch64NcgUnwind
  ( -- * Object formats
    ObjFmt (..)
  , ehFrameSec
  , ehFrameSeg
  , hasCompactUnwind
  , compactSegSec
  , cuEntryBytes
    -- * CIE
  , CieInfo (..)
  , encodeCie
  , verifyCie
    -- * FDE
  , FdeDesc (..)
  , FdeInfo (..)
  , fdeCieOff
  , encodeFde
  , verifyFde
  , lastX29Off
    -- * Darwin compact unwind
  , CuMode (..)
  , encCUFrameless
  , encCUDwarf
  , decodeCU
    -- * Blob container verifier
  , uwMagic
  , encodeUwBlob
  , verifyUwBlob
  ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import qualified Data.Set as Set
import Data.Word (Word8, Word32, Word64)

-- Note [AArch64 NCG unwind info]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Unwind info has two consumers. The ELF64 consumer reads @.eh_frame@
-- (CIE + FDEs with DWARF call-frame instructions). The Darwin consumer
-- reads @__LD,__compact_unwind@ first: 32-byte entries of @(funcoff u32,
-- reserved u32, payload u32, mode u32, personality u64, lsda u64)@ whose
-- effective 32-bit @encoding@ (@mode .|. payload@) is either @FRAMELESS@
-- (@0x02000000 | stackBytes@) or @DWARF@ mode (@0x03000000 |
-- fdeContentOff@, the section offset of the FDE body in
-- @__TEXT,__eh_frame@), matching the observed @clang -arch arm64@
-- relocatable-object layout. The NCG's contract: frameless functions get
-- a @FRAMELESS@ entry, framed functions get a @DWARF@ entry plus a
-- matching @FDE@ whose CFI program is @advance prologue; def_cfa x29,N;
-- offsets...@ (a trailing epilogue @def_cfa sp+0@ is accepted but never
-- erases the frame rule the saves are validated against). @verifyFde@
-- re-derives that contract from raw bytes, so a truncated or mutated
-- entry can never silently pass.

-- ------------------------------------------------------------ object formats

-- | Target object format for unwind emission.
data ObjFmt
  = ObjMachO
  | ObjElf64
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | @eh_frame@ section name per format.
ehFrameSec :: ObjFmt -> String
ehFrameSec fmt =
  case fmt of
    ObjMachO -> "__eh_frame"
    ObjElf64 -> ".eh_frame"

-- | Segment (Mach-O) holding @eh_frame@; ELF has no segments here.
ehFrameSeg :: ObjFmt -> Maybe String
ehFrameSeg fmt =
  case fmt of
    ObjMachO -> Just "__TEXT"
    ObjElf64 -> Nothing

-- | Only Mach-O carries compact unwind; ELF relies on @.eh_frame@ alone.
hasCompactUnwind :: ObjFmt -> Bool
hasCompactUnwind fmt =
  case fmt of
    ObjMachO -> True
    ObjElf64 -> False

-- | Darwin compact-unwind @(segment, section)@.
compactSegSec :: (String, String)
compactSegSec = ("__LD", "__compact_unwind")

-- | Relocatable-object compact-unwind entry size in bytes
-- (@u32 funcoff, u32 encoding, u64 personality, u64 lsda@).
cuEntryBytes :: Int
cuEntryBytes = 32

-- ------------------------------------------------------------ CIE

-- | Parsed CIE facts the verifier pins.
data CieInfo = CieInfo
  { cieCodeAlign :: Word64
  , cieDataAlign :: Int
  , cieRetReg :: Word64
  }
  deriving (Eq, Show)

-- | The pinned AArch64 CIE: DWARF32, version 1, augmentation @zR\0@,
-- code-alignment 1, data-alignment -8, return column 30, FDE-encoding
-- @DW_EH_PE_pcrel|absptr@ (8-byte @pc_begin@), initial @def_cfa sp+0@.
-- Byte-identical to the @clang -arch arm64@ CIE for @.cfi_startproc@ code.
encodeCie :: B.ByteString
encodeCie =
  B.pack
    [ 0x10, 0x00, 0x00, 0x00
    , 0x00, 0x00, 0x00, 0x00
    , 0x01
    , 0x7A, 0x52, 0x00
    , 0x01
    , 0x78
    , 0x1E
    , 0x01
    , 0x10
    , 0x0C, 0x1F, 0x00
    ]

-- | Verify a CIE blob and report its alignment\/return-column facts.
verifyCie :: B.ByteString -> Either String CieInfo
verifyCie bs = do
  if B.length bs /= 20
    then Left "cie: truncated (want exactly 20 bytes)"
    else Right ()
  len <- readU32LE bs 0
  if len /= 16
    then Left "cie: bad length"
    else Right ()
  ident <- readU32LE bs 4
  if ident /= 0
    then Left "cie: bad CIE id"
    else Right ()
  if B.index bs 8 /= 0x01
    then Left "cie: unsupported version"
    else Right ()
  if B.take 3 (B.drop 9 bs) /= B.pack [0x7A, 0x52, 0x00]
    then Left "cie: unsupported augmentation"
    else Right ()
  (codeAlign, p1) <- readUleb bs 12
  if codeAlign /= 1
    then Left "cie: unsupported code alignment"
    else Right ()
  (dataAlign, p2) <- readSleb bs p1
  if dataAlign /= -8
    then Left "cie: unsupported data alignment"
    else Right ()
  (retReg, p3) <- readUleb bs p2
  if retReg /= 30
    then Left "cie: unsupported return column"
    else Right ()
  (augLen, p4) <- readUleb bs p3
  if augLen /= 1
    then Left "cie: unsupported augmentation length"
    else Right ()
  if p4 >= B.length bs
    then Left "cie: truncated augmentation data"
    else Right ()
  if B.index bs p4 /= 0x10
    then Left "cie: unsupported FDE pointer encoding"
    else Right ()
  if B.drop (p4 + 1) bs /= B.pack [0x0C, 0x1F, 0x00]
    then Left "cie: unexpected initial instructions"
    else Right ()
  Right (CieInfo codeAlign dataAlign retReg)

-- ------------------------------------------------------------ FDE

-- | FDE content offset: the @cie_pointer@ field value when the @FDE@
-- directly follows the 20-byte 'encodeCie' (field at 24, CIE at 0).
fdeCieOff :: Word32
fdeCieOff = 24

-- | An FDE for one FP-based frame: @pcBegin@ (unlinked: function offset),
-- @pcRange@ (function length), @CFA = x29 + cfaOff@, CFA-relative
-- (negative, 8-aligned) save offsets, and the prologue @advance@ in bytes.
data FdeDesc = FdeDesc
  { fdePcBegin :: Word64
  , fdePcRange :: Word32
  , fdeCfaOff :: Word32
  , fdeSaves :: [(Word8, Int)]
  , fdeAdvance :: Word32
  }
  deriving (Eq, Show)

-- | Facts re-derived from FDE bytes by 'verifyFde'.
data FdeInfo = FdeInfo
  { fiRange :: Word32
  , fiAdvance :: Word32
  , fiCfaReg :: Word64
  , fiCfaOff :: Word64
  , fiSaves :: [(Word8, Int)]
  }
  deriving (Eq, Show)

-- | CFA register mandated by the NCG contract (frame pointer).
cfaFrameReg :: Word64
cfaFrameReg = 29

-- | Validate one CFA-relative save: a real register, a negative 8-aligned
-- offset inside the frame.
checkCfaSave :: Word32 -> (Word8, Int) -> Either String ()
checkCfaSave cfaOff (reg, negOff) = do
  if reg > 30
    then Left "fde: save of reserved register (SP/ZR has no CFA slot)"
    else Right ()
  if negOff >= 0 || negOff `mod` 8 /= 0
    then Left "fde: save offset must be negative and 8-aligned"
    else Right ()
  if fromIntegral (negate negOff) > cfaOff
    then Left "fde: save offset outside the frame"
    else Right ()

-- | Encode the @DW_CFA_advance_loc@ prefix for a byte delta.
encodeAdvance :: Word32 -> Either String B.ByteString
encodeAdvance adv =
  if adv <= 63
    then Right (B.singleton (0x40 .|. fromIntegral adv))
    else
      if adv <= 255
        then Right (B.pack [0x02, fromIntegral adv])
        else Left "fde: prologue advance exceeds advance_loc1 range"

-- | Little-endian serializers.
word32LE :: Word32 -> B.ByteString
word32LE w =
  B.pack
    [ fromIntegral (w .&. 0xFF)
    , fromIntegral ((w `shiftR` 8) .&. 0xFF)
    , fromIntegral ((w `shiftR` 16) .&. 0xFF)
    , fromIntegral ((w `shiftR` 24) .&. 0xFF)
    ]

-- | Little-endian 64-bit serializer.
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

-- | Encode one FDE: header, @DW_CFA_advance_loc@, @DW_CFA_def_cfa@,
-- then one @DW_CFA_offset@ per save (factor = -off\/8).
encodeFde :: FdeDesc -> Either String B.ByteString
encodeFde desc = do
  if fdePcRange desc == 0
    then Left "fde: empty PC range"
    else Right ()
  if fdeCfaOff desc < 16 || fdeCfaOff desc `mod` 16 /= 0
    then Left "fde: CFA offset must be a 16-aligned frame size"
    else Right ()
  mapM_ (checkCfaSave (fdeCfaOff desc)) (fdeSaves desc)
  adv <- encodeAdvance (fdeAdvance desc)
  let cfa = B.concat [B.singleton 0x0C, uleb cfaFrameReg, uleb (fromIntegral (fdeCfaOff desc))]
      -- One strict 'Builder' fold over the saves (no @[ByteString]@
      -- chunk list): byte-identical to the old @B.concat . map@.
      offs =
        BL.toStrict
          (BB.toLazyByteString
            (foldr (\(reg, negOff) rest -> BB.word8 (0x80 .|. reg) <> BB.byteString (uleb (fromIntegral (negate negOff `div` 8))) <> rest) mempty (fdeSaves desc)))
      cfi = B.concat [adv, cfa, offs]
      body =
        B.concat
          [ word32LE fdeCieOff
          , word64LE (fdePcBegin desc)
          , word32LE (fdePcRange desc)
          , B.singleton 0x00
          , cfi
          ]
  Right (B.concat [word32LE (fromIntegral (B.length body)), body])

-- ------------------------------------------------------------ readers

-- | Bounds-checked @u32@ little-endian read.
readU32LE :: B.ByteString -> Int -> Either String Word32
readU32LE bs off
  | off < 0 || off + 4 > B.length bs = Left "unwind: out of bounds (u32)"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
            .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 16)
            .|. (fromIntegral (B.index bs (off + 3)) `shiftL` 24)
        )

-- | Bounds-checked @u64@ little-endian read.
readU64LE :: B.ByteString -> Int -> Either String Word64
readU64LE bs off
  | off < 0 || off + 8 > B.length bs = Left "unwind: out of bounds (u64)"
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

-- | Bounds-checked ULEB128 read; returns the value and the next offset.
readUleb :: B.ByteString -> Int -> Either String (Word64, Int)
readUleb bs off = go off 0 0
  where
    go pos shift acc
      | shift >= 64 = Left "unwind: ULEB128 overflow"
      | pos >= B.length bs = Left "unwind: truncated ULEB128"
      | otherwise =
          let byte = B.index bs pos
              acc2 = acc .|. (fromIntegral (byte .&. 0x7F) `shiftL` shift)
           in if byte .&. 0x80 == 0
                then Right (acc2, pos + 1)
                else go (pos + 1) (shift + 7) acc2

-- | Bounds-checked SLEB128 read; returns the value and the next offset.
readSleb :: B.ByteString -> Int -> Either String (Int, Int)
readSleb bs off = go off 0 0
  where
    go pos shift acc
      | shift >= 64 = Left "unwind: SLEB128 overflow"
      | pos >= B.length bs = Left "unwind: truncated SLEB128"
      | otherwise =
          let byte = B.index bs pos
              acc2 = acc .|. (fromIntegral (byte .&. 0x7F) `shiftL` shift)
           in if byte .&. 0x80 == 0
                then
                  if shift < 64 && byte .&. 0x40 /= 0
                    then Right (acc2 - (1 `shiftL` (shift + 7)), pos + 1)
                    else Right (acc2, pos + 1)
                else go (pos + 1) (shift + 7) acc2

-- ------------------------------------------------------------ CFI walk

-- Note [B3 AArch64 NCG Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The CFI walker used to append each rule with @(++)@ onto the
-- accumulator (@cfiDefs st ++ [(reg, off)]@): O(N^2) over an N-rule
-- program. B3 accumulates in reverse (O(1) cons per rule) and reverses
-- each list once in 'verifyFde', so the walk is O(N) time with O(1)
-- extra space per rule and the validated rule order is unchanged. The
-- frame-rule lookup fuses the old @x29offs@ filter plus @lastOff@ scan
-- into one 'lastX29Off' traversal, and the FP/LR presence check uses
-- one strict 'Set' built in a single pass instead of two 'elemOf'
-- linear scans. Per-save emission below uses a strict 'Builder' fold
-- (no @[ByteString]@ chunk list) and the blob codec walks bytes by
-- offset (no index-list allocation).
--
-- See Note [B3 AArch64 NCG Perf] in AArch64NcgPeephole for the
-- slice-wide single-pass discipline.

-- | Walker state: total advance, every @DW_CFA_def_cfa@ rule, and every
-- save. Rule lists accumulate in reverse during the walk (O(1) cons
-- per rule) and are reversed once by 'verifyFde', so consumers still
-- observe program order.
data CfiState = CfiState
  { cfiAdvance :: Word32
  , cfiDefs :: [(Word64, Word64)]
  , cfiSaves :: [(Word8, Int)]
  }
  deriving (Eq, Show)

-- | Empty walker state.
emptyCfi :: CfiState
emptyCfi = CfiState 0 [] []

-- | Walk one CFI program; unknown opcodes fail closed.
walkCfi :: B.ByteString -> Int -> Int -> CfiState -> Either String CfiState
walkCfi bs pos end st
  | pos == end = Right st
  | pos > end = Left "fde: CFI overrun"
  | otherwise = do
      let op = B.index bs pos
      if op == 0x00
        then walkCfi bs (pos + 1) end st
        else
          if op >= 0x40 && op <= 0x7F
            then
              walkCfi
                bs
                (pos + 1)
                end
                st {cfiAdvance = cfiAdvance st + fromIntegral (op - 0x40)}
            else
              if op == 0x02
                then do
                  if pos + 1 >= end
                    then Left "fde: truncated advance_loc1"
                    else Right ()
                  let delta = fromIntegral (B.index bs (pos + 1)) :: Word32
                  walkCfi
                    bs
                    (pos + 2)
                    end
                    st {cfiAdvance = cfiAdvance st + delta}
                else
                  if op == 0x0C
                    then do
                      (reg, p1) <- readUleb bs (pos + 1)
                      (uceOff, p2) <- readUleb bs p1
                      if p2 > end
                        then Left "fde: truncated def_cfa"
                        else Right ()
                      walkCfi
                        bs
                        p2
                        end
                        st {cfiDefs = (reg, uceOff) : cfiDefs st}
                    else
                      if op >= 0x80
                        then do
                          let reg = op .&. 0x3F
                          (factor, p1) <- readUleb bs (pos + 1)
                          if p1 > end
                            then Left "fde: truncated offset"
                            else Right ()
                          if reg > 30
                            then Left "fde: offset of reserved register"
                            else Right ()
                          if factor == 0 || factor > 0xFFFFFF
                            then Left "fde: offset factor out of range"
                            else Right ()
                          let negOff = negate (fromIntegral factor * 8)
                          walkCfi
                            bs
                            p1
                            end
                            st {cfiSaves = (reg, negOff) : cfiSaves st}
                        else Left "fde: unknown CFI opcode"

-- | Verify FDE bytes against the NCG contract and report the facts.
verifyFde :: B.ByteString -> Either String FdeInfo
verifyFde bs = do
  if B.length bs < 21
    then Left "fde: truncated header"
    else Right ()
  len <- readU32LE bs 0
  if fromIntegral len /= B.length bs - 4
    then Left "fde: length mismatch or trailing bytes"
    else Right ()
  cieOff <- readU32LE bs 4
  if cieOff /= fdeCieOff
    then Left "fde: bad CIE pointer"
    else Right ()
  _ <- readU64LE bs 8
  range <- readU32LE bs 16
  if range == 0
    then Left "fde: empty PC range"
    else Right ()
  if B.index bs 20 /= 0x00
    then Left "fde: unsupported augmentation data"
    else Right ()
  let end = B.length bs
  st <- walkCfi bs 21 end emptyCfi
  if cfiAdvance st > range
    then Left "fde: advance overshoots the PC range"
    else Right ()
  -- The walker accumulates in reverse; one @reverse@ per list restores
  -- program order for validation (O(N) total, no quadratic append).
  let defs = reverse (cfiDefs st)
      saves = reverse (cfiSaves st)
  case lastX29Off defs of
    Nothing -> Left "fde: missing x29-based DW_CFA_def_cfa"
    Just off -> do
      if off < 16 || off `mod` 16 /= 0
        then Left "fde: CFA offset must be a 16-aligned frame size"
        else Right ()
      mapM_ (checkCfaSave (fromIntegral off)) saves
      let savedRegs = Set.fromList (map fst saves)
      if Set.member 29 savedRegs && Set.member 30 savedRegs
        then Right (FdeInfo range (cfiAdvance st) 29 off saves)
        else Left "fde: FP/LR saves are missing"

-- | Most recent x29-based @DW_CFA_def_cfa@ offset, if any: fuses the
-- old @x29offs@ filter and @lastOff@ scan into one traversal. Later
-- rules (such as the epilogue's switch back to @def_cfa sp+0@) never
-- erase the frame rule the saves are validated against.
lastX29Off :: [(Word64, Word64)] -> Maybe Word64
lastX29Off = go Nothing
  where
    go :: Maybe Word64 -> [(Word64, Word64)] -> Maybe Word64
    go acc [] = acc
    go acc ((r, o) : rest) =
      if r == cfaFrameReg
        then go (Just o) rest
        else go acc rest

-- ------------------------------------------------------------ compact unwind

-- | Darwin compact-unwind mode emitted by the NCG.
data CuMode
  = CuFrameless
  | CuDwarf
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | @FRAMELESS@ encoding: @0x02000000 | stackBytes@ (24-bit size).
encCUFrameless :: Word32 -> Either String Word32
encCUFrameless stackBytes =
  if stackBytes > 0xFFFFFF
    then Left "compact: frameless stack size exceeds 24 bits"
    else Right (0x02000000 .|. stackBytes)

-- | @DWARF@-mode encoding: @0x03000000 | fdeContentOff@, the section
-- offset of the FDE body backing this function.
encCUDwarf :: Word32 -> Either String Word32
encCUDwarf fdeOff =
  if fdeOff > 0xFFFFFF
    then Left "compact: DWARF FDE offset exceeds 24 bits"
    else Right (0x03000000 .|. fdeOff)

-- | Decode a compact encoding. @FRAME@ mode (and any other mode) fails
-- closed: the NCG describes framed functions with @DWARF@-mode entries.
decodeCU :: Word32 -> Either String (CuMode, Word32)
decodeCU word =
  let mode = word .&. 0x0F000000
   in if mode == 0x02000000
        then Right (CuFrameless, word .&. 0x00FFFFFF)
        else
          if mode == 0x03000000
            then Right (CuDwarf, word .&. 0x00FFFFFF)
            else Left "compact: unsupported mode (only FRAMELESS/DWARF are emitted)"

-- ------------------------------------------------------------ blob verifier

-- | Magic prefix of a canonical unwind word blob.
uwMagic :: B.ByteString
uwMagic = B.pack [0x41, 0x41, 0x52, 0x43, 0x48, 0x36, 0x34, 0x32]
-- ASCII "AARCH642".

-- | Encode words as @magic <> countLE32 <> wordsLE32@. Single
-- strict 'Builder' pass computing the count and the body together
-- (no @[ByteString]@ chunk list).
encodeUwBlob :: [Word32] -> B.ByteString
encodeUwBlob ws =
  BL.toStrict
    (BB.toLazyByteString (BB.byteString uwMagic <> BB.word32LE (fromIntegral n) <> body))
  where
    (n, body) = go 0 mempty ws
    go :: Int -> BB.Builder -> [Word32] -> (Int, BB.Builder)
    go acc bb [] = (acc, bb)
    go acc bb (w : rest) =
      let acc' = acc + 1
       in acc' `seq` go acc' (bb <> BB.word32LE w) rest

-- | Verify a blob header and decode its words.
verifyUwBlob :: B.ByteString -> Either String [Word32]
verifyUwBlob bs = do
  if B.length bs < 12
    then Left "blob: truncated header"
    else Right ()
  if B.take 8 bs /= uwMagic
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
