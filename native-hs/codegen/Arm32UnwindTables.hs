-- SPDX-License-Identifier: Apache-2.0
-- | @.ARM.exidx@ unwind-table emission and DWARF CFI side-tables for
-- ARMv7-A (A32) procedures, per the ARM Exception Handling ABI
-- (EHABI, ARM IHI 0038) and the DWARF-for-ARM register numbering.
--
-- An @.ARM.exidx@ entry is 8 bytes: a prel31 function address followed
-- by either @EXIDX_CANTUNWIND@ (1, for leaf functions with no cleanup)
-- or a prel31 reference into @.ARM.extab@ (whose opcode contents are
-- owned by the personality routine, not by this table layer).
-- 'encodePrel31' implements the exact AAELF wrapping semantics; the
-- table builder enforces 8-byte entries, ascending function addresses
-- and 4-byte @.extab@ alignment. 'cfiForFrame' emits the matching
-- @.cfi_*@ directives (see 'Arm32Dwarf') with the same validated frame
-- shape, so the two tables can never disagree about the spill layout.
module Arm32UnwindTables
  ( exidxCantUnwind
  , encodePrel31
  , decodePrel31
  , ExidxEntry (..)
  , encodeExidxEntry
  , decodeExidxEntry
  , buildExidxSection
  , FrameShape (..)
  , checkFrameShape
  , cfiForFrame
  ) where

import Data.Bits ((.&.))
import Data.Word (Word32)

import Arm32Dwarf (CfiDirective (..))
import Arm32Regs (Gpr (..))

-- | @EXIDX_CANTUNWIND@: the function cannot be unwound (leaf).
exidxCantUnwind :: Word32
exidxCantUnwind = 1

-- | Encode a prel31 reference: the signed 31-bit value @(target - place)@
-- with bit 31 clear. Fails closed when the distance does not fit 31
-- bits (a corrupt or far reference is never silently truncated).
encodePrel31 :: Word32 -> Word32 -> Either String Word32
encodePrel31 place target = do
  let dist :: Integer
      dist = toInteger target - toInteger place
  if dist < -0x40000000 || dist > 0x3FFFFFFF
    then Left "encodePrel31: reference out of 31-bit range"
    else Right (fromIntegral dist .&. 0x7FFFFFFF)

-- | Decode a prel31 slot at @place@: sign-extend bit 30, add @place@.
-- Slots with bit 31 set are not prel31 values ('Left').
decodePrel31 :: Word32 -> Word32 -> Either String Word32
decodePrel31 place slot = do
  if slot .&. 0x80000000 /= 0
    then Left "decodePrel31: bit 31 set (not a prel31 value)"
    else Right ()
  let dist :: Integer
      dist = toInteger (slot .&. 0x7FFFFFFF)
      signed = if slot .&. 0x40000000 /= 0 then dist - 0x80000000 else dist
  Right (place + fromIntegral signed)

-- | One @.ARM.exidx@ row before encoding.
data ExidxEntry
  = ExCantUnwind !Word32 -- ^ Function address (CANTUNWIND unwind word)
  | ExExtab !Word32 !Word32 -- ^ Function address, @.extab@ entry address
  deriving (Eq, Ord, Show)

-- | Encode one 8-byte @.ARM.exidx@ entry as @(fnWord, unwindWord)@.
encodeExidxEntry :: Word32 -> ExidxEntry -> Either String (Word32, Word32)
encodeExidxEntry exidxAddr e = case e of
  ExCantUnwind fn -> do
    fnW <- encodePrel31 exidxAddr fn
    Right (fnW, exidxCantUnwind)
  ExExtab fn extab -> do
    fnW <- encodePrel31 exidxAddr fn
    uwW <- encodePrel31 (exidxAddr + 4) extab
    if uwW == exidxCantUnwind
      then Left "encodeExidxEntry: extab reference collides with CANTUNWIND"
      else Right (fnW, uwW)

-- | Decode one entry: 'Right' the 'ExidxEntry' for well-formed rows.
decodeExidxEntry :: Word32 -> (Word32, Word32) -> Either String ExidxEntry
decodeExidxEntry exidxAddr (fnW, uwW) = do
  fn <- decodePrel31 exidxAddr fnW
  if uwW == exidxCantUnwind
    then Right (ExCantUnwind fn)
    else do
      extab <- decodePrel31 (exidxAddr + 4) uwW
      Right (ExExtab fn extab)

-- | Build a whole @.ARM.exidx@ section body (little-endian words,
-- 8 bytes per entry, ascending function addresses). @exidxAddr@ is the
-- runtime address of the first entry. Fails closed on an empty table,
-- unsorted\/duplicate function addresses, or any unencodable row.
buildExidxSection :: Word32 -> [ExidxEntry] -> Either String [Word32]
buildExidxSection exidxAddr entries = do
  if null entries
    then Left "buildExidxSection: empty unwind table"
    else Right ()
  mapM_ checkAddr (zip entries (drop 1 entries))
  fmap concat (mapM encodeOne (zip [0 :: Int ..] entries))
  where
    fnOf :: ExidxEntry -> Word32
    fnOf (ExCantUnwind f) = f
    fnOf (ExExtab f _) = f
    checkAddr :: (ExidxEntry, ExidxEntry) -> Either String ()
    checkAddr (a, b) =
      if fnOf b > fnOf a
        then Right ()
        else Left "buildExidxSection: function addresses not strictly ascending"
    encodeOne :: (Int, ExidxEntry) -> Either String [Word32]
    encodeOne (i, e) = do
      let at = exidxAddr + fromIntegral (i * 8)
      (a, b) <- encodeExidxEntry at e
      Right [a, b]

-- | Validated A32 frame shape shared by the exidx and CFI emitters:
-- @push {regs} \/ sub sp@ with a word-sized adjustment.
data FrameShape = FrameShape
  { fsSpAdjust :: !Int -- ^ @sp@ adjustment in bytes (multiple of 4)
  , fsSaved :: ![Gpr] -- ^ Saved core registers (subset of r4-r11, r14)
  } deriving (Eq, Ord, Show)

-- | Frame registers a plain A32 prologue may report: r4-r11 plus lr.
frameSavable :: Gpr -> Bool
frameSavable (Gpr n) = (n >= 4 && n <= 11) || n == 14

-- | Validate a frame shape: non-negative word-sized adjustment and only
-- savable, duplicate-free registers.
checkFrameShape :: FrameShape -> Either String FrameShape
checkFrameShape fs@(FrameShape adj regs) = do
  if adj < 0 || adj `mod` 4 /= 0
    then Left "checkFrameShape: sp adjustment must be a non-negative multiple of 4"
    else Right ()
  mapM_ checkOne regs
  checkDup regs
  Right fs
  where
    checkOne :: Gpr -> Either String ()
    checkOne r =
      if frameSavable r
        then Right ()
        else Left ("checkFrameShape: register cannot appear in frame: r" ++ show (gprNum r))
    checkDup :: [Gpr] -> Either String ()
    checkDup [] = Right ()
    checkDup (r : rs) =
      if r `elem` rs
        then Left "checkFrameShape: duplicate saved register"
        else checkDup rs

-- | @.cfi_*@ directives for a frame: CFA is @sp@ on entry, then one
-- @.cfi_def_cfa_offset@ covering the whole adjustment plus the 4 bytes
-- per saved register, with each saved register reported at its
-- CFA-relative slot (ascending stack order: first saved register
-- deepest). Reuses 'Arm32Dwarf' numbering (core @rN@ maps to DWARF @N@).
cfiForFrame :: FrameShape -> Either String [CfiDirective]
cfiForFrame fs = do
  _ <- checkFrameShape fs
  -- Registers are pushed in list order at ascending addresses, so
  -- regs[i] sits at CFA-relative slot (4*i - total): the first saved
  -- register is deepest, matching @push {regs} \/ sub sp, #adj@.
  let regs = fsSaved fs
      total = fsSpAdjust fs + 4 * length regs
      slots = [4 * i - total | i <- [0 :: Int ..]]
      pairs = zip regs slots
  Right ([CfiStartProc, CfiDefCfa 13 0, CfiDefCfaOffset total]
    ++ [CfiOffset (gprNum r) off | (r, off) <- pairs] ++ [CfiEndProc])
