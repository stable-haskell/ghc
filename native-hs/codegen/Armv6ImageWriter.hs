-- SPDX-License-Identifier: Apache-2.0
-- | ARMv6 32-bit (@armv6-linux-gnueabihf@ hard-float EABI \/ VFPv2)
-- ELF image-writer and linker depth.
--
-- The ARMv6 legality guard lives in 'Armv6Config' (refuses the ARMv7-only
-- @MOVW@\/@MOVT@\/@SDIV@\/@UDIV@ opcodes) and the generic A32 relocation
-- math lives in 'Arm32RelocEncode' (branch ranges, MOV halves,
-- literal-pool bounds) and 'Arm32ElfInterwork' (AAELF32 application,
-- ARM-\>Thumb veneers). This module is the ARMv6-specific image depth on
-- top of those layers:
--
-- * hard-float EABI flags: @EF_ARM_EABI_VER5 | EF_ARM_ABI_FLOAT_HARD@
--   (@0x05000400@); images carrying only @0x05000000@ are softfp and are
--   refused (ABI mix fails closed);
-- * the @.ARM.attributes@ section bytes pinning @Tag_CPU_arch = ARMv6@
--   with VFPv2 (D0-D15) and hard-float @Tag_ABI_VFP_args@, plus a total
--   parser that refuses corrupt\/truncated\/wrong-arch blobs;
-- * the ARMv6 linker: @R_ARM_CALL@\/@R_ARM_JUMP24@\/@R_ARM_REL32@\/
--   @R_ARM_ABS32@ applied through 'Arm32ElfInterwork', with the ARMv6
--   rule that @R_ARM_MOVW_*@\/@R_ARM_MOVT_*@ have no encoding and fail
--   closed pointing at the literal pool ('Arm32RelocEncode'); Thumb
--   targets take an ARM-\>Thumb (Thumb-1, @BX@-compatible) veneer,
--   out-of-range branches take a branch veneer, and data relocations
--   carrying the Thumb bit are a veneer mismatch and fail closed;
-- * the triple-alias normaliser: the task names
--   @armv6-linux-gnueabihf@ while the NCG descriptor uses
--   @armv6l-linux-gnueabihf@; both spellings normalise to the same
--   architecture key (@arm@ \> @qemu-arm@), and anything else fails
--   closed instead of guessing an emulator.
--
-- With no arguments the companion check suite runs the internal @+@ \/
-- @-@ \/ regression triad; see 'Armv6ImageWriterCheck'.
--
-- Note [ARMv6 hard-float image contract]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- ARM1176JZF-S class core: pure ARM state plus Thumb-1 interworking
-- (no Thumb-2), VFPv2 with 16 double registers (D0-D15, no NEON), and
-- hard-float AAPCS-VFP. The three image facts pin that contract:
-- @e_flags = 0x05000400@, @Tag_CPU_arch = 6@, @Tag_ABI_VFP_args = 1@.
-- A blob or header disagreeing with any of them is refused, never
-- silently accepted as ARMv6.
module Armv6ImageWriter
  ( efArmEabiVer5
  , efArmAbiFloatHard
  , armv6EFlagsHard
  , verifyArmv6Eflags
  , armv6TripleFull
  , armv6TripleShort
  , armv6TripleAliases
  , normalizeArmv6Triple
  , tagCpuArch
  , tagCpuArchProfile
  , tagArmIsaUse
  , tagThumbIsaUse
  , tagVfpArch
  , tagAbiAlignNeeded
  , tagAbiAlignPreserved
  , tagAbiVfpArgs
  , ArmAttributes (..)
  , armv6Attributes
  , armAttributesBytes
  , parseArmAttributes
  , checkRelocV6
  , needsVeneerV6
  , genArmV6BranchVeneer
  , genArmToThumbVeneerV6
  , V6LinkOut (..)
  , linkRelocV6
  , emitArmv6ExecHeader
  , verifyArmv6ExecHeader
  ) where

import qualified Data.ByteString as B
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.Word (Word8, Word32)

import Arm32ElfInterwork (SymInfo (..), applyReloc, LinkResult (..))
import Arm32Instr (RelocKind (..))
import Arm32RelocEncode (branchRangeBytes)

-- Note [B3 Codegen Atoms Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- O(N log N) slice (@perf/native-codegen-atoms-b3@): this writer was
-- audited and needs no complexity change. Headers splice fixed-size
-- fragments; ULEB128 attribute payloads assemble through one
-- 'concatMap' with a single 'B.pack'; tag lookup threads the small
-- attribute table only. No 'nub', no repeated symbol scan, and no
-- append-in-a-loop appear on any path.
-- See Note [B3 Codegen Atoms Perf].

-- ---------------------------------------------------------------------------
-- EABI flags
-- ---------------------------------------------------------------------------

-- | @EF_ARM_EABI_VER5@: the base AAPCS EABI version marker.
efArmEabiVer5 :: Word32
efArmEabiVer5 = 0x05000000

-- | @EF_ARM_ABI_FLOAT_HARD@: hard-float (VFP argument passing) marker.
efArmAbiFloatHard :: Word32
efArmAbiFloatHard = 0x00000400

-- | ARMv6 hard-float image flags: @EF_ARM_EABI_VER5 | EF_ARM_ABI_FLOAT_HARD@.
armv6EFlagsHard :: Word32
armv6EFlagsHard = efArmEabiVer5 .|. efArmAbiFloatHard

-- | Accept exactly the hard-float flags; softfp (@VER5@ alone) and any
-- other combination fail closed (ABI mix, never silent).
verifyArmv6Eflags :: Word32 -> Either String ()
verifyArmv6Eflags flags
  | flags == armv6EFlagsHard = Right ()
  | flags == efArmEabiVer5 =
      Left "armv6: softfp e_flags 0x05000000 refused (hard-float ABI requires EF_ARM_ABI_FLOAT_HARD)"
  | otherwise =
      Left ("armv6: bad e_flags 0x" ++ hexWord flags ++ " (want 0x05000400)")

-- | Lowercase hex without prefix (diagnostics only).
hexWord :: Word32 -> String
hexWord w = pad 8 (go w "")
  where
    go :: Word32 -> String -> String
    go 0 acc = if null acc then "0" else acc
    go n acc =
      -- Total: explicit nibble-to-digit mapping (no partial '(!!)'
      -- over the digit string; the mask keeps the index in 0..15).
      let d = hexDigit (n .&. 0xF)
      in go (n `shiftR` 4) (d : acc)
    -- | Total hex digit for a masked nibble; the fallback is
    -- unreachable after the 4-bit mask and fails closed to '0'.
    hexDigit :: Word32 -> Char
    hexDigit 0 = '0'
    hexDigit 1 = '1'
    hexDigit 2 = '2'
    hexDigit 3 = '3'
    hexDigit 4 = '4'
    hexDigit 5 = '5'
    hexDigit 6 = '6'
    hexDigit 7 = '7'
    hexDigit 8 = '8'
    hexDigit 9 = '9'
    hexDigit 10 = 'a'
    hexDigit 11 = 'b'
    hexDigit 12 = 'c'
    hexDigit 13 = 'd'
    hexDigit 14 = 'e'
    hexDigit 15 = 'f'
    hexDigit _ = '0'
    pad :: Int -> String -> String
    pad n s = replicate (n - length s) '0' ++ s

-- ---------------------------------------------------------------------------
-- Triple aliases
-- ---------------------------------------------------------------------------

-- Note [ARMv6 triple aliases]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Two spellings name the same 32-bit hard-float ARMv6 target: the NCG
-- descriptor's @armv6l-linux-gnueabihf@ (with the @l@ endian marker) and
-- the testsuite shorthand @armv6-linux-gnueabihf@. Both normalise to the
-- @arm@ architecture key (the @qemu-arm@ route). Anything else is
-- refused: guessing an emulator for an unknown triple would mis-execute
-- the image.

-- | Canonical NCG triple (with endian marker).
armv6TripleFull :: String
armv6TripleFull = "armv6l-linux-gnueabihf"

-- | Testsuite shorthand triple (no endian marker).
armv6TripleShort :: String
armv6TripleShort = "armv6-linux-gnueabihf"

-- | Both accepted spellings.
armv6TripleAliases :: [String]
armv6TripleAliases = [armv6TripleFull, armv6TripleShort]

-- | Normalise a target triple to the @qemu-arm@ architecture key.
-- 'Right' @"arm" for either alias, 'Left' naming the triple otherwise.
normalizeArmv6Triple :: String -> Either String String
normalizeArmv6Triple t
  | t == armv6TripleFull || t == armv6TripleShort = Right "arm"
  | otherwise = Left ("armv6: unknown triple " ++ show t ++ " (want armv6l-linux-gnueabihf)")

-- ---------------------------------------------------------------------------
-- .ARM.attributes
-- ---------------------------------------------------------------------------

-- | Attribute tags (ARM ABI addenda,ULEB128-encoded in the section).
tagCpuArch, tagCpuArchProfile, tagArmIsaUse, tagThumbIsaUse :: Word32
tagCpuArch = 6
tagCpuArchProfile = 7
tagArmIsaUse = 8
tagThumbIsaUse = 9

-- | VFP and ABI tags.
tagVfpArch, tagAbiAlignNeeded, tagAbiAlignPreserved, tagAbiVfpArgs :: Word32
tagVfpArch = 10
tagAbiAlignNeeded = 24
tagAbiAlignPreserved = 25
tagAbiVfpArgs = 28

-- | Decoded ARMv6 attribute facts.
data ArmAttributes = ArmAttributes
  { attrCpuArch :: !Word32
  , attrVfpArch :: !Word32
  , attrHardFloat :: !Bool
  } deriving (Eq, Show)

-- | The ARMv6 attribute facts: CPU arch 6, VFPv2, hard-float ABI.
armv6Attributes :: ArmAttributes
armv6Attributes = ArmAttributes 6 2 True

-- | ULEB128 encode (one word).
uleb :: Word32 -> [Word8]
uleb w
  | w < 128 = [fromIntegral w]
  | otherwise = (fromIntegral (w .&. 0x7F) .|. 0x80) : uleb (w `shiftR` 7)

-- | ULEB128 decode at an offset; fails closed on truncation\/overflow.
ulebAt :: B.ByteString -> Int -> Either String (Word32, Int)
ulebAt bs off = go off 0 0
  where
    go :: Int -> Word32 -> Int -> Either String (Word32, Int)
    go i acc shift
      | i >= B.length bs = Left "arm.attributes: truncated ULEB128"
      | shift >= 35 = Left "arm.attributes: ULEB128 overflow"
      | otherwise =
          let b = B.index bs i
              acc' = acc .|. (fromIntegral (b .&. 0x7F) `shiftL` shift)
          in if b .&. 0x80 == 0
             then Right (acc', i + 1)
             else go (i + 1) acc' (shift + 7)

-- | Little-endian u32 at an offset; fails closed out of bounds.
u32At :: B.ByteString -> Int -> Either String Word32
u32At bs off
  | off < 0 || off + 4 > B.length bs =
      Left "arm.attributes: out of bounds (u32)"
  | otherwise =
      Right (fromIntegral (B.index bs off)
        .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
        .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 16)
        .|. (fromIntegral (B.index bs (off + 3)) `shiftL` 24))

-- | Encode the @.ARM.attributes@ section bytes for the ARMv6 contract.
--
-- Layout (ARM ABI addenda §2): @'A'@, u32 vendor length, @"aeabi\\0"@,
-- ULEB @Tag_File@ (1), u32 file length, then ULEB tag\/value pairs:
-- CPU_arch=6, CPU_arch_profile=0, ARM_ISA_use=1, THUMB_ISA_use=1
-- (Thumb-1), VFP_arch=2 (VFPv2), ABI_align_needed=1,
-- ABI_align_preserved=1, ABI_VFP_args=1 (hard).
armAttributesBytes :: B.ByteString
armAttributesBytes = B.pack (0x41 : vendorLen ++ aeabi ++ [1] ++ fileLen ++ attrs)
  where
    attrs :: [Word8]
    attrs = concatMap (\(t, v) -> uleb t ++ uleb v)
      [ (tagCpuArch, 6)
      , (tagCpuArchProfile, 0)
      , (tagArmIsaUse, 1)
      , (tagThumbIsaUse, 1)
      , (tagVfpArch, 2)
      , (tagAbiAlignNeeded, 1)
      , (tagAbiAlignPreserved, 1)
      , (tagAbiVfpArgs, 1)
      ]
    fileLen :: [Word8]
    fileLen = u32 (length attrs)
    vendorBodyLen :: Int
    vendorBodyLen = 6 + 1 + 4 + length attrs
    vendorLen :: [Word8]
    vendorLen = u32 vendorBodyLen
    aeabi :: [Word8]
    aeabi = [0x61, 0x65, 0x61, 0x62, 0x69, 0x00]
    u32 :: Int -> [Word8]
    u32 n = [ fromIntegral (n .&. 0xFF)
            , fromIntegral ((n `shiftR` 8) .&. 0xFF)
            , fromIntegral ((n `shiftR` 16) .&. 0xFF)
            , fromIntegral ((n `shiftR` 24) .&. 0xFF)
            ]

-- | Parse and validate @.ARM.attributes@ bytes. Accepts exactly the
-- ARMv6 contract; corrupt, truncated, wrong-vendor, or non-ARMv6
-- (arch tag /= 6, soft-float VFP-args) blobs fail closed.
parseArmAttributes :: B.ByteString -> Either String ArmAttributes
parseArmAttributes bs = do
  if B.length bs < 10
    then Left "arm.attributes: truncated section"
    else Right ()
  if B.index bs 0 /= 0x41
    then Left "arm.attributes: bad format version (want 'A')"
    else Right ()
  vendorLen <- u32At bs 1
  let end = 5 + fromIntegral vendorLen
  if end /= B.length bs
    then Left "arm.attributes: vendor length mismatch"
    else Right ()
  if B.take 6 (B.drop 5 bs) /= B.pack [0x61, 0x65, 0x61, 0x62, 0x69, 0x00]
    then Left "arm.attributes: bad vendor (want aeabi)"
    else Right ()
  (fileTag, p1) <- ulebAt bs 11
  if fileTag /= 1
    then Left "arm.attributes: want Tag_File subsection"
    else Right ()
  fileLen <- u32At bs p1
  let attrs0 = p1 + 4
      attrsEnd = attrs0 + fromIntegral fileLen
  if attrsEnd /= B.length bs
    then Left "arm.attributes: file length mismatch"
    else Right ()
  pairs <- parsePairs attrs0 attrsEnd
  arch <- require tagCpuArch pairs
  if arch /= 6
    then Left ("arm.attributes: Tag_CPU_arch=" ++ show arch ++ " refused (want ARMv6=6)")
    else Right ()
  vfp <- require tagVfpArch pairs
  vfpArgs <- require tagAbiVfpArgs pairs
  if vfpArgs /= 1
    then Left "arm.attributes: soft-float ABI_VFP_args refused (want hard-float=1)"
    else Right ()
  Right (ArmAttributes arch vfp (vfpArgs == 1))
  where
    parsePairs :: Int -> Int -> Either String [(Word32, Word32)]
    parsePairs off stop
      | off == stop = Right []
      | off > stop = Left "arm.attributes: overran file subsection"
      | otherwise = do
          (t, p1) <- ulebAt bs off
          (v, p2) <- ulebAt bs p1
          rest <- parsePairs p2 stop
          Right ((t, v) : rest)
    require :: Word32 -> [(Word32, Word32)] -> Either String Word32
    require t pairs = case lookup t pairs of
      Just v -> Right v
      Nothing -> Left ("arm.attributes: missing tag " ++ show t)

-- ---------------------------------------------------------------------------
-- ARMv6 relocation gate
-- ---------------------------------------------------------------------------

-- | ARMv6 relocation admissibility. @R_ARM_CALL@, @R_ARM_JUMP24@,
-- @R_ARM_REL32@ and @R_ARM_ABS32@ link through 'linkRelocV6';
-- @R_ARM_MOVW_*@\/@R_ARM_MOVT_*@ have no ARMv6 encoding (ARMv6T2\/ARMv7+
-- extension) and fail closed pointing at the literal-pool path.
checkRelocV6 :: RelocKind -> Either String ()
checkRelocV6 k = case k of
  RK_CALL -> Right ()
  RK_JUMP24 -> Right ()
  RK_REL32 -> Right ()
  RK_ABS32 -> Right ()
  RK_MOVW_ABS_NC -> movRefuse "R_ARM_MOVW_ABS_NC"
  RK_MOVT_ABS -> movRefuse "R_ARM_MOVT_ABS"
  RK_MOVW_PREL_NC -> movRefuse "R_ARM_MOVW_PREL_NC"
  RK_MOVT_PREL -> movRefuse "R_ARM_MOVT_PREL"
  where
    movRefuse :: String -> Either String ()
    movRefuse name =
      Left ("armv6: " ++ name ++ " refused (no MOVW/MOVT on ARMv6; use literal pool)")

-- | True iff a branch from @place@ to @target@ needs a linker veneer:
-- misaligned targets always do (they fail closed at link time), and
-- out-of-range distances do (the 24-bit field cannot reach them).
needsVeneerV6 :: Word32 -> Word32 -> Bool
needsVeneerV6 place target =
  let dist :: Integer
      dist = toInteger target - toInteger place
  in dist `mod` 4 /= 0 || dist > toInteger branchRangeBytes || dist < negate (toInteger branchRangeBytes)

-- | ARM-state branch veneer: @ldr pc, [pc, #-4]@ plus the absolute
-- target word. Two words, 8 bytes; the state bit rides in bit 0 for
-- Thumb targets (see 'genArmToThumbVeneerV6').
genArmV6BranchVeneer :: Word32 -> [Word32]
genArmV6BranchVeneer target = [0xE51FF004, target]

-- | ARM-\>Thumb interworking veneer for ARMv6 (Thumb-1 targets): the
-- same @ldr pc@ trampoline with the Thumb bit set. No Thumb-2
-- instructions are used anywhere on this path.
genArmToThumbVeneerV6 :: Word32 -> [Word32]
genArmToThumbVeneerV6 target = [0xE51FF004, target .|. 1]

-- | Outcome of one ARMv6 link step.
data V6LinkOut
  = V6Patched !Word32 -- ^ Final word for the relocation site
  | V6Veneer ![Word32] -- ^ Veneer words the caller must emit + branch to
  | V6Error !String -- ^ Unrepresentable relocation (loud failure)
  deriving (Eq, Show)

-- | Link one relocation for ARMv6. @place@ is P, @addend@ the SIGNED
-- addend, @site@ the existing site word, @(symAddr, symThumb)@ the
-- target. Branch math is exactly @((S + A) - P)@ with the ARM PC+8 bias
-- owned by the producer's addend (AAELF32 4.6.1.1, as in
-- 'Arm32ElfInterwork'); data relocations carrying the Thumb bit are a
-- veneer mismatch and fail closed.
linkRelocV6
  :: RelocKind -> Word32 -> Bool -> Word32 -> Int -> Word32 -> V6LinkOut
linkRelocV6 kind symAddr symThumb place addend site =
  case checkRelocV6 kind of
    Left err -> V6Error err
    Right () -> case kind of
      RK_ABS32
        | symThumb -> V6Error "armv6: R_ARM_ABS32 with Thumb target refused (veneer mismatch)"
        | otherwise -> out (applyReloc kind sym place addend site)
      RK_REL32
        | symThumb -> V6Error "armv6: R_ARM_REL32 with Thumb target refused (veneer mismatch)"
        | otherwise -> out (applyReloc kind sym place addend site)
      RK_CALL -> branch (applyReloc kind sym place addend site)
      RK_JUMP24 -> branch (applyReloc kind sym place addend site)
      _ -> V6Error "armv6: MOVW/MOVT unreachable (refused above)"
  where
    sym :: SymInfo
    sym = SymInfo symAddr symThumb
    out :: LinkResult -> V6LinkOut
    out (Patched w) = V6Patched w
    out NeedsVeneer = V6Veneer (genArmToThumbVeneerV6 symAddr)
    out (RelocError e) = V6Error ("armv6: " ++ e)
    branch :: LinkResult -> V6LinkOut
    branch (Patched w) = V6Patched w
    branch NeedsVeneer = V6Veneer (genArmToThumbVeneerV6 symAddr)
    branch (RelocError e)
      | e == "branch target not word-aligned" = V6Error ("armv6: " ++ e)
      | otherwise = V6Veneer (genArmV6BranchVeneer (symAddr + fromIntegral addend))

-- ---------------------------------------------------------------------------
-- Minimal ELF32 ET_EXEC header emission + verification
-- ---------------------------------------------------------------------------

-- | Emit a minimal 52-byte ELF32 @ET_EXEC@ header for ARMv6 hard-float:
-- magic, class\/data\/version, @ET_EXEC@ (2), @EM_ARM@ (40), version 1,
-- @e_entry@, @e_phoff@ = 52, no section headers, @e_flags@ hard,
-- @e_ehsize@ = 52. Program headers and sections are out of scope for
-- this depth slice (see 'Elf32Writer' for full PIE layout); the header
-- pins the identity every downstream check keys on.
emitArmv6ExecHeader :: Word32 -> B.ByteString
emitArmv6ExecHeader entry = B.pack bytes
  where
    w :: Word32 -> [Word8]
    w n = [ fromIntegral (n .&. 0xFF)
          , fromIntegral ((n `shiftR` 8) .&. 0xFF)
          , fromIntegral ((n `shiftR` 16) .&. 0xFF)
          , fromIntegral ((n `shiftR` 24) .&. 0xFF)
          ]
    h :: Word32 -> [Word8]
    h n = [ fromIntegral (n .&. 0xFF), fromIntegral ((n `shiftR` 8) .&. 0xFF) ]
    bytes :: [Word8]
    bytes =
      [0x7F, 0x45, 0x4C, 0x46, 0x01, 0x01, 0x01, 0x00] ++
      replicate 8 0x00 ++
      h 2 ++ h 40 ++ w 1 ++ w entry ++ w 52 ++
      w 0 ++ w armv6EFlagsHard ++ h 52 ++ h 32 ++ h 0 ++ h 0 ++ h 0 ++ h 0

-- | Verify a 52-byte ARMv6 @ET_EXEC@ header: magic, class\/data,
-- @ET_EXEC@\/@EM_ARM@, hard-float flags, @e_ehsize@. Anything else
-- fails closed naming the field.
verifyArmv6ExecHeader :: B.ByteString -> Either String Word32
verifyArmv6ExecHeader bs = do
  if B.length bs < 52
    then Left "armv6: truncated ELF header"
    else Right ()
  if B.take 4 bs /= B.pack [0x7F, 0x45, 0x4C, 0x46]
    then Left "armv6: bad ELF magic"
    else Right ()
  if B.index bs 4 /= 1
    then Left "armv6: want ELFCLASS32"
    else Right ()
  if B.index bs 5 /= 1
    then Left "armv6: want ELFDATA2LSB"
    else Right ()
  typ <- u16At 16
  if typ /= 2
    then Left "armv6: want ET_EXEC"
    else Right ()
  mach <- u16At 18
  if mach /= 40
    then Left "armv6: want EM_ARM"
    else Right ()
  flags <- u32At bs 36
  verifyArmv6Eflags flags
  ehsize <- u16At 40
  if ehsize /= 52
    then Left "armv6: bad e_ehsize"
    else Right ()
  u32At bs 24
  where
    u16At :: Int -> Either String Word32
    u16At off
      | off + 2 > B.length bs = Left "armv6: out of bounds (u16)"
      | otherwise = Right (fromIntegral (B.index bs off)
          .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8))
