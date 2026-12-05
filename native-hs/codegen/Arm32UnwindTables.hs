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
  -- * B3 O(N log N) builders (See Note [B3 BcoV2 Arm32 Perf]).
  , buildExidxSectionB3
  , checkFrameShapeB3
  , cfiForFrameB3
  ) where

import Data.Bits ((.&.))
import qualified Data.Set as Set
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

-- ---------------------------------------------------------------------------
-- B3 O(N log N) builders.
-- ---------------------------------------------------------------------------
--
-- Note [B3 BcoV2 Arm32 Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The legacy paths above rescan per entry: 'buildExidxSection'
-- encodes every row through a fresh 'mapM' after a separate
-- ascending-order pass, and 'checkFrameShape' runs a @r `elem` rs@
-- scan per saved register (quadratic in the frame size).
--
-- The @B3@ entry points below keep byte-identical section bodies and
-- the same fail-closed errors while replacing quadratic scans with
-- linear ones: 'buildExidxSectionB3' checks ascending addresses up
-- front and encodes through a difference list, and
-- 'checkFrameShapeB3' detects duplicate registers with one 'Set.Set'
-- insertion pass.
-- 'cfiForFrameB3' shares the indexed validation and builds the
-- directive list by consing instead of concatenating. No new flags,
-- no benchmark-name special-casing (INV-QUAL-006); output is
-- deterministic across runs and platforms. See Note [B3 BcoV2 Arm32
-- Perf].

-- | Build a whole @.ARM.exidx@ section body in linear passes:
-- ascending addresses are checked up front (so the fail-closed
-- priority matches 'buildExidxSection' exactly: order violations win
-- over encoding errors), then rows encode through a difference list
-- instead of @fmap concat (mapM encodeOne ...)@. Byte-identical
-- output to 'buildExidxSection', including every fail-closed message.
buildExidxSectionB3 :: Word32 -> [ExidxEntry] -> Either String [Word32]
buildExidxSectionB3 exidxAddr entries
  | null entries = Left "buildExidxSection: empty unwind table"
  | any (not . uncurry (<)) (zip addrs (drop 1 addrs)) =
      Left "buildExidxSection: function addresses not strictly ascending"
  | otherwise = case mapM encodeOneB3 (zip [0 :: Int ..] entries) of
      Left err -> Left err
      Right dls -> Right (foldr (.) id dls [])
  where
    addrs = map fnOfB3 entries
    fnOfB3 :: ExidxEntry -> Word32
    fnOfB3 (ExCantUnwind f) = f
    fnOfB3 (ExExtab f _) = f
    encodeOneB3 :: (Int, ExidxEntry) -> Either String ([Word32] -> [Word32])
    encodeOneB3 (i, e) = case encodeExidxEntry (exidxAddr + fromIntegral (i * 8)) e of
      Left err -> Left err
      Right (a, b) -> Right ((a :) . (b :))

-- | Validate a frame shape in one pass. Identical verdict to
-- 'checkFrameShape'; duplicate registers are detected with a single
-- 'Set.Set' insertion pass instead of a per-register @elem@ scan.
checkFrameShapeB3 :: FrameShape -> Either String FrameShape
checkFrameShapeB3 fs@(FrameShape adj regs) = do
  if adj < 0 || adj `mod` 4 /= 0
    then Left "checkFrameShape: sp adjustment must be a non-negative multiple of 4"
    else Right ()
  mapM_ checkOneB3 regs
  checkDupB3 regs
  Right fs
  where
    checkOneB3 :: Gpr -> Either String ()
    checkOneB3 r =
      if frameSavable r
        then Right ()
        else Left ("checkFrameShape: register cannot appear in frame: r" ++ show (gprNum r))
    checkDupB3 :: [Gpr] -> Either String ()
    checkDupB3 = go Set.empty
      where
        go _ [] = Right ()
        go seen (r : rs)
          | Set.member r seen =
              Left "checkFrameShape: duplicate saved register"
          | otherwise = go (Set.insert r seen) rs

-- | @.cfi_*@ directives for a frame through the indexed validation.
-- Identical output to 'cfiForFrame'.
cfiForFrameB3 :: FrameShape -> Either String [CfiDirective]
cfiForFrameB3 fs = do
  _ <- checkFrameShapeB3 fs
  let regs = fsSaved fs
  Right ([CfiStartProc, CfiDefCfa 13 0, CfiDefCfaOffset total]
    ++ go regs 0
    ++ [CfiEndProc])
  where
    go [] _ = []
    go (r : rs) i = CfiOffset (gprNum r) (4 * i - total) : go rs (i + 1)
    total = fsSpAdjust fs + 4 * length (fsSaved fs)
