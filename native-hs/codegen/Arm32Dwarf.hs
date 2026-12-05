-- SPDX-License-Identifier: Apache-2.0
-- | ARMv7-A DWARF register numbers and @.cfi_*@ frame emitters.
--
-- DWARF register-number assignment follows the DWARF for the ARM
-- Architecture specification:
--
-- * core registers @r0@..@r15@ map to DWARF numbers @0@..@15@;
-- * VFP double-precision registers @d0@..@d31@ map to @256@..@287@;
-- * the return-address column is @r14@ (DWARF number 14).
--
-- The emitters in this module produce GNU @as@ @.cfi_*@ directives for
-- A32 procedures. The CFA is defined as @sp + offset@ on entry to
-- @.cfi_startproc@; callees report saved registers with
-- @.cfi_offset@ against the same numbering.
module Arm32Dwarf
  ( dwarfRegGpr
  , dwarfRegDReg
  , dwarfReturnAddress
  , CfiDirective (..)
  , cfiStartProc
  , cfiDefCfa
  , cfiDefCfaOffset
  , cfiOffset
  , cfiEndProc
  , pprCfi
  , framePrologue
  ) where

import Arm32Regs (DReg (..), Gpr (..))

-- | DWARF register number of a core register @r0@..@r15@: the identity map.
-- Returns 'Nothing' for out-of-range register numbers.
dwarfRegGpr :: Gpr -> Maybe Int
dwarfRegGpr (Gpr n)
  | n >= 0 && n <= 15 = Just n
  | otherwise = Nothing

-- | DWARF register number of a VFP register @d0@..@d31@: @256 + n@.
-- Returns 'Nothing' for out-of-range register numbers.
dwarfRegDReg :: DReg -> Maybe Int
dwarfRegDReg (DReg n)
  | n >= 0 && n <= 31 = Just (256 + n)
  | otherwise = Nothing

-- | DWARF return-address column: @r14@, i.e. number 14.
dwarfReturnAddress :: Int
dwarfReturnAddress = 14

-- | A single @.cfi_*@ assembler directive.
data CfiDirective
  = CfiStartProc
  | CfiDefCfa Int Int
  -- ^ @.cfi_def_cfa reg, off@: CFA is @reg + off@, both in DWARF numbering.
  | CfiDefCfaOffset Int
  -- ^ @.cfi_def_cfa_offset off@: CFA offset relative to the CFA register.
  | CfiOffset Int Int
  -- ^ @.cfi_offset reg, off@: register @reg@ (DWARF number) is saved at
  -- @CFA + off@.
  | CfiEndProc
  deriving (Eq, Show)

-- | @.cfi_startproc@.
cfiStartProc :: CfiDirective
cfiStartProc = CfiStartProc

-- | @.cfi_def_cfa dwarfReg, 0@: CFA tracks the DWARF register @dwarfReg@.
cfiDefCfa :: Gpr -> CfiDirective
cfiDefCfa r = case dwarfRegGpr r of
  Just n -> CfiDefCfa n 0
  Nothing -> error ("Arm32Dwarf.cfiDefCfa: bad register r" ++ show (gprNum r))

-- | @.cfi_def_cfa_offset off@.
cfiDefCfaOffset :: Int -> CfiDirective
cfiDefCfaOffset = CfiDefCfaOffset

-- | @.cfi_offset reg, off@ for a saved core register.
cfiOffset :: Gpr -> Int -> CfiDirective
cfiOffset r off = case dwarfRegGpr r of
  Just n -> CfiOffset n off
  Nothing -> error ("Arm32Dwarf.cfiOffset: bad register r" ++ show (gprNum r))

-- | @.cfi_endproc@.
cfiEndProc :: CfiDirective
cfiEndProc = CfiEndProc

-- | Render one directive as a GNU @as@ line.
--
-- See Note [B3 Arm32 NCG Perf].
pprCfi :: CfiDirective -> String
pprCfi d = renderCfi d ""

-- | Difference-list renderer: field fragments are consed onto the
-- continuation instead of concatenating three intermediate 'String's
-- with left-nested @(++)@ per directive.
--
-- Note [B3 Arm32 NCG Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~
-- Assembly emission walks every procedure's prologue directives once
-- per object; the pre-B3 'pprCfi' built each directive line from up to
-- three heap 'String's joined by left-nested @(++)@ (re-traversing the
-- fixed prefix per field). This core threads a 'ShowS' continuation so
-- each directive renders in a single pass with O(1) amortised cons per
-- field. Output is byte-identical: 'pprCfi' is this core applied to the
-- empty continuation, and 'framePrologue' is unchanged.
renderCfi :: CfiDirective -> String -> String
renderCfi d = case d of
  CfiStartProc -> ("\t.cfi_startproc" ++)
  CfiDefCfa reg off -> ("\t.cfi_def_cfa " ++) . shows reg . (", " ++) . shows off
  CfiDefCfaOffset off -> ("\t.cfi_def_cfa_offset " ++) . shows off
  CfiOffset reg off -> ("\t.cfi_offset " ++) . shows reg . (", " ++) . shows off
  CfiEndProc -> ("\t.cfi_endproc" ++)

-- | Standard A32 frame prologue directives: CFA is @sp@ on entry, then
-- @push {r11, lr}@ moves the CFA by 8 and both saved registers are
-- reported at their CFA-relative slots (@r11@ at -8, @lr@ at -4).
framePrologue :: [CfiDirective]
framePrologue =
  [ CfiStartProc
  , CfiDefCfa 13 0
  , CfiDefCfaOffset 8
  , CfiOffset 11 (-8)
  , CfiOffset 14 (-4)
  ]
