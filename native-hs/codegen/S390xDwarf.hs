-- SPDX-License-Identifier: Apache-2.0
-- | Deterministic big-endian @.eh_frame@ emission and verification for
-- the s390x NCG.
--
-- The section carries one CIE followed by one FDE per function. Every
-- record length is 32-bit (no @DWARF64@), every record including its
-- length prefix is a multiple of 8 bytes, and all multi-byte fields
-- are big-endian. The CFI contract is small and fixed:
--
-- * code alignment factor @2@ (halfword instruction units),
-- * data alignment factor @-8@ (stack grows down 8 bytes at a time),
-- * return-address column @14@ (@%r14@, the link register),
-- * every FDE program opens with @DW_CFA_def_cfa %r15, frameSize@, so
--   the CFA is the caller's stack pointer, and callee-saved registers
--   are described with @DW_CFA_offset_extended_sf@ in factored units.
--
-- Slice 4 adds 'prologueProgram': the exact pairing of the
-- @STMG %r6,%r15,48(%r15)@ \/@STD %fN@ register-save prologue with
-- its CFI rules (GPR columns @0@..@15@ at @48+8(N-6)@, FPR columns
-- @16+N@ at @160+8(N-8)@; caller-saved, duplicate, or uncovered
-- slots fail closed).
--
-- 'emitEhFrame' is total over well-formed inputs; 'verifyEhFrame' is
-- the fail-closed gate (truncation, bad CIE constants, FDEs outside
-- @.text@, unsorted or overlapping ranges, malformed CFI programs).
-- See Note [s390x CFI contract] for the rationale.
--
-- Slice 9 adds @DW_CFA_val_offset@ ('valOffsetOp') and
-- @DW_CFA_expression@ ('expressionOp') rules for vector spill slots the
-- factored @offset_sf@ form cannot name, plus the linked multi-object
-- path: 'linkEhFrame' merges per-slice @.eh_frame@ sections that share
-- the single leading CIE, and 'verifyLinkedEhFrame' verifies the merge
-- with FDE CIE-pointer bounds checked against that shared CIE.
-- See Note [s390x shared-CIE linked eh_frame].
--
-- Slice 10 adds the dynamic CFA expression subset: @DW_CFA_def_cfa_expression@
-- ('defCfaExpressionOp') re-anchors the CFA with a location block for
-- frames the factored @DW_CFA_def_cfa@ offset cannot name, the
-- @DW_OP_breg15@\/@DW_OP_constu@\/@DW_OP_plus@\/@DW_OP_deref@ block
-- builders ('dwarfExprBreg', 'dwarfExprConstu', 'dwarfExprPlus',
-- 'dwarfExprDeref', 'cfaExprBlock'), and the fail-closed block parser
-- ('decodeDwarfExpr' over 'DwarfExprOp', 'decodeDefCfaExpr').
-- See Note [s390x dynamic CFA expressions].
module S390xDwarf
  ( codeAlignFactor
  , dataAlignFactor
  , returnAddrColumn
  , encodeUleb
  , encodeSleb
  , decodeUleb
  , decodeSleb
  , frameProgram
  , prologueProgram
  , variadicPrologueProgram
  , valOffsetOp
  , expressionOp
  , defCfaExpressionOp
  , cfaExprBlock
  , dwarfExprBreg
  , dwarfExprConstu
  , dwarfExprPlus
  , dwarfExprDeref
  , DwarfExprOp (..)
  , decodeDwarfExpr
  , decodeDefCfaExpr
  , decodeExtraOps
  , cieRecord
  , fdeRecord
  , emitEhFrame
  , verifyEhFrame
  , linkEhFrame
  , verifyLinkedEhFrame
  , decodeProgram
  , checkProgram
  , checkFrameRestore
  , verifyMultiFdeRestore
  ) where

import Data.Bits (shiftL, shiftR, testBit, (.&.), (.|.))
import Data.Int (Int64)
import Data.List (sortBy)
import qualified Data.Set as Set
import Data.Word (Word8, Word32, Word64)

import S390xBinaryEncode
  (FReg (..), Reg (..), argFPRs, argGPRs, saveAreaBytes, slotArgFPR
  , slotArgGPR, slotSavedFPR, slotSavedGPR)

-- | Code alignment factor: halfword instruction units.
codeAlignFactor :: Word64
codeAlignFactor = 2

-- | Data alignment factor: the stack grows down 8 bytes at a time.
dataAlignFactor :: Int64
dataAlignFactor = -8

-- | Return-address column: @%r14@, the link register that @BRASL@
-- stores into.
returnAddrColumn :: Word64
returnAddrColumn = 14

-- | Unsigned LEB128 encoding.
encodeUleb :: Word64 -> [Word8]
encodeUleb n
  | n < 128 = [fromIntegral n]
  | otherwise = (fromIntegral (n .&. 0x7F) .|. 0x80) : encodeUleb (n `shiftR` 7)

-- | Decode unsigned LEB128, returning the value and bytes consumed.
-- Fails closed on truncation and on values that do not fit 64 bits.
decodeUleb :: [Word8] -> Either String (Word64, Int)
decodeUleb = go 0 0 0
  where
    go :: Word64 -> Int -> Int -> [Word8] -> Either String (Word64, Int)
    go _ _ _ [] = Left "s390x-dwarf: truncated ULEB128"
    go acc shift count (b : bs)
      | shift > 63 = Left "s390x-dwarf: ULEB128 overflow"
      | shift == 63 && (b .&. 0x7E) /= 0 = Left "s390x-dwarf: ULEB128 overflow"
      | otherwise =
          let acc' = acc .|. (fromIntegral (b .&. 0x7F) `shiftL` shift)
              count' = count + 1
          in if b .&. 0x80 == 0
             then Right (acc', count')
             else go acc' (shift + 7) count' bs

-- | Signed LEB128 encoding.
encodeSleb :: Int64 -> [Word8]
encodeSleb n = go n
  where
    go :: Int64 -> [Word8]
    go v =
      let b = fromIntegral (v .&. 0x7F) :: Word8
          signBit = b .&. 0x40
          v' = v `shiftR` 7
          done = (v' == 0 && signBit == 0) || (v' == -1 && signBit /= 0)
      in if done then [b] else (b .|. 0x80) : go v'

-- | Decode signed LEB128, returning the value and bytes consumed.
-- Fails closed on truncation and on values outside 'Int64'. Payload
-- bits accumulate in an 'Integer' so a hostile 10-byte encoding
-- cannot silently wrap before the range check.
decodeSleb :: [Word8] -> Either String (Int64, Int)
decodeSleb bs = case collect 0 0 0 bs of
  Left err -> Left err
  Right (bits, nbits, count) ->
    let v = if nbits == 0 || not (bits `testBit` (nbits - 1))
            then bits
            else bits - (1 `shiftL` nbits)
    in if v < toInteger (minBound :: Int64) || v > toInteger (maxBound :: Int64)
       then Left "s390x-dwarf: SLEB128 overflow"
       else Right (fromInteger v, count)
  where
    collect :: Integer -> Int -> Int -> [Word8]
            -> Either String (Integer, Int, Int)
    collect _ _ _ [] = Left "s390x-dwarf: truncated SLEB128"
    collect acc nbits count (b : rest)
      | nbits >= 70 = Left "s390x-dwarf: SLEB128 overflow"
      | otherwise =
          let acc' = acc .|. (toInteger (b .&. 0x7F) `shiftL` nbits)
              count' = count + 1
          in if b .&. 0x80 == 0
             then Right (acc', nbits + 7, count')
             else collect acc' (nbits + 7) count' rest

-- | Big-endian 32-bit field.
be32 :: Word32 -> [Word8]
be32 w =
  [ fromIntegral (w `shiftR` 24)
  , fromIntegral ((w `shiftR` 16) .&. 0xFF)
  , fromIntegral ((w `shiftR` 8) .&. 0xFF)
  , fromIntegral (w .&. 0xFF)
  ]

-- | Big-endian 64-bit field.
be64 :: Word64 -> [Word8]
be64 v = [ fromIntegral (v `shiftR` n) | n <- [56, 48, 40, 32, 24, 16, 8, 0] ]

-- | Build the CFI program for a frame of @frameSize@ bytes with the
-- given callee-saved registers. Each saved entry is @(reg,
-- cfaOffset)@ where @cfaOffset@ is the signed byte offset from the
-- CFA (negative: the slot sits below the caller's stack pointer, at
-- most @frameSize@ bytes down). Emits @DW_CFA_def_cfa %r15,
-- frameSize@ followed by one @DW_CFA_offset_extended_sf@ per saved
-- register. Fails closed on a non-positive or unaligned frame size, a
-- bad register, an unaligned CFA offset, or a slot outside the frame.
frameProgram :: Int -> [(Int, Int)] -> Either String [Word8]
frameProgram frameSize saved = do
  if frameSize <= 0 || frameSize `mod` 8 /= 0
    then Left "s390x-dwarf: frame size must be a positive multiple of 8"
    else Right ()
  regs <- mapM checkSaved saved
  Right (cfa ++ concat regs)
  where
    cfa = 0x0C : encodeUleb 15 ++ encodeUleb (fromIntegral frameSize)
    checkSaved (r, off)
      | r < 0 || r > 15 = Left "s390x-dwarf: saved register out of range"
      | off `mod` 8 /= 0 = Left "s390x-dwarf: CFA offset not a multiple of 8"
      | off >= 0 || off < negate frameSize =
          Left "s390x-dwarf: CFA offset outside frame"
      | otherwise =
          -- Actual offset = factored * dataAlignFactor, so with the
          -- @-8@ factor the factored value is @off div (-8)@.
          Right (0x11 : encodeUleb (fromIntegral r)
            ++ encodeSleb (fromIntegral (off `div` (-8))))

-- | Exact register-save prologue program: @DW_CFA_def_cfa %r15,
-- frameSize@ followed by one @DW_CFA_offset_extended_sf@ per saved
-- register, each paired with its exact ABI slot — GPR @rN@ at
-- @48+8(N-6)@ (callee-saved @%r6@..@%r15@ only) and FPR @fN@ at
-- @160+8(N-8)@ (callee-saved @%f8@..@%f15@ only, DWARF column @16+N@).
-- This is the CFI half of the @STMG %r6,%r15,48(%r15)@ \/
-- @STD %fN@ prologue pair: every rule's factored offset is re-derived
-- here from the slot the store actually wrote, so a prologue and its
-- program agree exactly or the emission fails closed. Fails closed on
-- a non-positive or unaligned frame size, a caller-saved or duplicate
-- register (including odd caller-saved FPRs such as @%f1@, which the
-- ABI never spills), or a slot the frame does not cover.
prologueProgram :: Int -> [Reg] -> [FReg] -> Either String [Word8]
-- Note [B3 Multi-Arch NCG Perf]
-- Single-pass O(N log N) multi-arch NCG emission: every encoder in this
-- slice replaces quadratic @(++)@\/'nub'\/'elem' scans and repeated chunk
-- copying with 'Data.ByteString.Builder' single-pass folds and strict
-- 'Map'\/'IntMap'\/'Set' indexes. Here the duplicate-register and
-- duplicate-column checks build one 'Set' per list (O(N log N)) instead
-- of the quadratic @length (nub xs)@ \/ @`notElem`@ scans, and the
-- column-membership probe reuses the same index.
prologueProgram frameSize gprs fprs = do
  if frameSize <= 0 || frameSize `mod` 8 /= 0
    then Left "s390x-dwarf: frame size must be a positive multiple of 8"
    else Right ()
  if Set.size (Set.fromList gprNums) /= length gprNums
    then Left "s390x-dwarf: duplicate saved GPR"
    else Right ()
  if Set.size (Set.fromList fprNums) /= length fprNums
    then Left "s390x-dwarf: duplicate saved FPR"
    else Right ()
  gRules <- mapM gprRule gprs
  fRules <- mapM fprRule fprs
  Right (cfa ++ concat gRules ++ concat fRules)
  where
    cfa = 0x0C : encodeUleb 15 ++ encodeUleb (fromIntegral frameSize)
    gprNums = map regNum gprs
    fprNums = map fRegNum fprs
    checkSlot :: Int -> Either String ()
    checkSlot slot
      | slot < 0 || slot + 8 > frameSize =
          Left "s390x-dwarf: CFA offset outside frame"
      | otherwise = Right ()
    gprRule r = case slotSavedGPR r of
      Nothing -> Left "s390x-dwarf: GPR is not callee-saved"
      Just slot -> do
        checkSlot slot
        Right (rule (fromIntegral (regNum r)) (slot - frameSize))
    fprRule f = case slotSavedFPR f of
      Nothing -> Left "s390x-dwarf: FPR is not callee-saved"
      Just slot -> do
        checkSlot slot
        Right (rule (16 + fromIntegral (fRegNum f)) (slot - frameSize))
    rule col off =
      0x11 : encodeUleb col ++ encodeSleb (fromIntegral (off `div` (-8)))

-- | Variadic register-save prologue program: @DW_CFA_def_cfa %r15,
-- frameSize@ followed by one @DW_CFA_offset_extended_sf@ per incoming
-- argument register — GPR @%rN@ at @8+8(N-2)@ for @%r2@..@%r6@ and FPR
-- @%fN@ at @128+8k@ (DWARF column @16+N@) for @%f0@, @%f2@, @%f4@,
-- @%f6@ — each paired with its exact ABI spill slot. This is the CFI
-- half of the 'S390xBinaryEncode.variadicPrologue' spill: a prologue
-- and its program agree exactly or the emission fails closed. Fails
-- closed when the frame drops below the 160-byte backchain ABI minimum
-- (the spill would alias the back chain), on a misaligned frame, or on
-- a slot the frame does not cover.
variadicPrologueProgram :: Int -> Either String [Word8]
variadicPrologueProgram frameSize = do
  if frameSize < saveAreaBytes
    then Left "s390x-dwarf: variadic frame below 160B backchain ABI minimum"
    else Right ()
  if frameSize `mod` 8 /= 0
    then Left "s390x-dwarf: frame size must be a positive multiple of 8"
    else Right ()
  gRules <- mapM gprRule (zip argGPRs [0 ..])
  fRules <- mapM fprRule (zip argFPRs [0 ..])
  Right (cfa ++ concat gRules ++ concat fRules)
  where
    cfa = 0x0C : encodeUleb 15 ++ encodeUleb (fromIntegral frameSize)
    checkSlot :: Int -> Either String ()
    checkSlot slot
      | slot < 0 || slot + 8 > frameSize =
          Left "s390x-dwarf: CFA offset outside frame"
      | otherwise = Right ()
    gprRule (r, k) = case slotArgGPR k of
      Nothing -> Left "s390x-dwarf: GPR is not an incoming argument"
      Just slot -> do
        checkSlot slot
        Right (rule (fromIntegral (regNum r)) (slot - frameSize))
    fprRule (f, k) = case slotArgFPR k of
      Nothing -> Left "s390x-dwarf: FPR is not an incoming argument"
      Just slot -> do
        checkSlot slot
        Right (rule (16 + fromIntegral (fRegNum f)) (slot - frameSize))
    rule col off =
      0x11 : encodeUleb col ++ encodeSleb (fromIntegral (off `div` (-8)))

-- | @DW_CFA_val_offset@ rule: @DW_CFA_val_offset col, off@
-- (opcode @0x14@, both operands ULEB128). The offset is a plain byte
-- offset, not factored: the subset requires an 8-aligned offset within
-- 1 MiB so the rule always names a stack slot. Fails closed on
-- misaligned or out-of-range offsets.
valOffsetOp :: Word64 -> Word64 -> Either String [Word8]
valOffsetOp col off
  | off `mod` 8 /= 0 =
      Left "s390x-dwarf: DW_CFA_val_offset not a multiple of 8"
  | off > 0x100000 =
      Left "s390x-dwarf: DW_CFA_val_offset out of range"
  | otherwise = Right (0x14 : encodeUleb col ++ encodeUleb off)

-- | @DW_CFA_expression@ rule: @DW_CFA_expression col, block@ (opcode
-- @0x10@, ULEB128 column, ULEB128 block length, block bytes). The
-- subset caps the block at 32 bytes so every expression in an FDE
-- program stays auditable. Fails closed on empty or oversized blocks.
expressionOp :: Word64 -> [Word8] -> Either String [Word8]
expressionOp col blk
  | null blk = Left "s390x-dwarf: empty DWARF expression block"
  | length blk > 32 =
      Left "s390x-dwarf: DWARF expression block too long"
  | otherwise =
      Right (0x10 : encodeUleb col ++ encodeUleb (fromIntegral (length blk)) ++ blk)

-- Note [s390x dynamic CFA expressions]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A factored @DW_CFA_def_cfa %r15, frameSize@ names the CFA as a
-- register plus a factored offset, which is exact for fixed frames but
-- cannot name a CFA the unwinder must compute (a probed STG\/FFI frame
-- whose size is only known at link time, or a frame the relaxation
-- pass resized). @DW_CFA_def_cfa_expression@ (opcode @0x0F@, ULEB128
-- block length, block bytes) re-anchors the CFA with a DWARF location
-- block instead; the Slice 10 subset caps the block at 32 bytes like
-- @DW_CFA_expression@, and both share the fail-closed expression
-- parser ('decodeDwarfExpr'). The canonical block for a frame of
-- @frameSize@ bytes ('cfaExprBlock') pushes @%r15@ (@DW_OP_breg15@ =
-- @0x7F@, SLEB128 offset 0), pushes the size (@DW_OP_constu@ = @0x10@,
-- ULEB128 value) and adds (@DW_OP_plus@ = @0x22@); @DW_OP_deref@
-- (@0x06@) names an indirection the dynamic shape may need. Opcodes
-- come from the DWARF location-expression table (the same table that
-- pins @DW_OP_bregx = 0x92@ in the Slice 9 goldens); anything else
-- fails closed in 'decodeDwarfExpr' instead of entering the unwind
-- tables. This Note is the unwind half of the Slice 10 codegen Notes
-- (See Note [s390x Slice 10 stack clash probes] and Note [s390x Slice
-- 10 TLS GD/LD relaxation] in S390xBinaryEncode) and is referenced by
-- the Slice 10 checks in S390xRelocUnwindCheck.

-- | @DW_CFA_def_cfa_expression@ rule: @DW_CFA_def_cfa_expression block@
-- (opcode @0x0F@, ULEB128 block length, block bytes). The subset caps
-- the block at 32 bytes like @DW_CFA_expression@. Fails closed on
-- empty or oversized blocks.
defCfaExpressionOp :: [Word8] -> Either String [Word8]
defCfaExpressionOp blk
  | null blk = Left "s390x-dwarf: empty DWARF expression block"
  | length blk > 32 =
      Left "s390x-dwarf: DWARF expression block too long"
  | otherwise =
      Right (0x0F : encodeUleb (fromIntegral (length blk)) ++ blk)

-- | @DW_OP_breg15@ location: push @%r15 + off@ (@0x7F@, SLEB128
-- offset). Fails closed on a register outside @%r0@..@%r31@.
dwarfExprBreg :: Int -> Int64 -> Either String [Word8]
dwarfExprBreg reg off
  | reg < 0 || reg > 31 =
      Left "s390x-dwarf: DWARF expression register out of range"
  | otherwise = Right (fromIntegral (0x70 + reg) : encodeSleb off)

-- | @DW_OP_constu@ location: push an unsigned constant (@0x10@, ULEB128
-- value).
dwarfExprConstu :: Word64 -> [Word8]
dwarfExprConstu n = 0x10 : encodeUleb n

-- | @DW_OP_plus@ location: pop two values, push their sum (@0x22@).
dwarfExprPlus :: [Word8]
dwarfExprPlus = [0x22]

-- | @DW_OP_deref@ location: pop an address, push the loaded word
-- (@0x06@).
dwarfExprDeref :: [Word8]
dwarfExprDeref = [0x06]

-- | Canonical CFA block for a frame of @frameSize@ bytes: @breg15 0,
-- constu frameSize, plus@. Fails closed on a non-positive or
-- unaligned frame size.
cfaExprBlock :: Int -> Either String [Word8]
cfaExprBlock frameSize = do
  if frameSize <= 0 || frameSize `mod` 8 /= 0
    then Left "s390x-dwarf: frame size must be a positive multiple of 8"
    else Right ()
  breg <- dwarfExprBreg 15 0
  Right (breg ++ dwarfExprConstu (fromIntegral frameSize) ++ dwarfExprPlus)

-- | A decoded DWARF location-expression operation: the Slice 10
-- auditable subset (@DW_OP_bregN@, @DW_OP_constu@, @DW_OP_plus@,
-- @DW_OP_deref@). See Note [s390x dynamic CFA expressions].
data DwarfExprOp
  = DOpBreg !Int !Int64 -- ^ @DW_OP_bregN off@: push @%rN + off@
  | DOpConstu !Word64 -- ^ @DW_OP_constu n@: push unsigned @n@
  | DOpPlus -- ^ @DW_OP_plus@: pop two values, push their sum
  | DOpDeref -- ^ @DW_OP_deref@: pop an address, push the loaded word
  deriving (Eq, Ord, Show)

-- | Decode one DWARF location-expression block into its operations.
-- Fails closed on empty blocks, truncated operands, and opcodes
-- outside the Slice 10 subset. See Note [s390x dynamic CFA
-- expressions].
decodeDwarfExpr :: [Word8] -> Either String [DwarfExprOp]
decodeDwarfExpr [] = Left "s390x-dwarf: empty DWARF expression block"
decodeDwarfExpr bs = go bs
  where
    go :: [Word8] -> Either String [DwarfExprOp]
    go [] = Right []
    go (b : rest)
      | b >= 0x70 && b <= 0x8F = do
          (off, n) <- decodeSleb rest
          fmap (DOpBreg (fromIntegral b - 0x70) off :)
            (go (drop n rest))
      | b == 0x10 = do
          (n, k) <- decodeUleb rest
          fmap (DOpConstu n :) (go (drop k rest))
      | b == 0x22 = fmap (DOpPlus :) (go rest)
      | b == 0x06 = fmap (DOpDeref :) (go rest)
      | otherwise = Left "s390x-dwarf: unknown DWARF expression opcode"

-- | Decode every @DW_CFA_def_cfa_expression@ block of one FDE program,
-- in order. Fails closed on anything 'checkProgram' refuses.
decodeDefCfaExpr :: [Word8] -> Either String [[Word8]]
decodeDefCfaExpr prog = do
  checkProgram prog
  case prog of
    (0x0C : rest) -> do
      (_, n1) <- decodeUleb rest
      let r1 = drop n1 rest
      (_, n2) <- decodeUleb r1
      walk (drop n2 r1) []
    (0x0F : rest) -> do
      (len, n) <- decodeUleb rest
      let blk = drop n rest
      if len > 32
        then Left "s390x-dwarf: DWARF expression block too long"
        else Right ()
      if toInteger (length blk) < toInteger len
        then Left "s390x-dwarf: truncated DWARF expression"
        else Right ()
      let (taken, after) = splitAt (fromIntegral len) blk
      fmap (taken :) (walk after [])
    _ -> Left "s390x-dwarf: FDE program must open with DW_CFA_def_cfa"
  where
    walk :: [Word8] -> [[Word8]] -> Either String [[Word8]]
    walk [] acc = Right (reverse acc)
    walk (0x00 : bs) acc = walk bs acc
    walk (0x0E : bs) acc = do
      (_, n) <- decodeUleb bs
      walk (drop n bs) acc
    walk (0x11 : bs) acc = do
      (_, n1) <- decodeUleb bs
      (_, n2) <- decodeSleb (drop n1 bs)
      walk (drop (n1 + n2) bs) acc
    walk (0x14 : bs) acc = do
      (_, n1) <- decodeUleb bs
      (_, n2) <- decodeUleb (drop n1 bs)
      walk (drop (n1 + n2) bs) acc
    walk (0x10 : bs) acc = do
      (_, n1) <- decodeUleb bs
      (len, n2) <- decodeUleb (drop n1 bs)
      walk (drop (fromIntegral len + n2 + n1) bs) acc
    walk (0x0F : bs) acc = do
      (len, n) <- decodeUleb bs
      let blk = drop n bs
      if len > 32
        then Left "s390x-dwarf: DWARF expression block too long"
        else Right ()
      if toInteger (length blk) < toInteger len
        then Left "s390x-dwarf: truncated DWARF expression"
        else Right ()
      let (taken, after) = splitAt (fromIntegral len) blk
      walk after (taken : acc)
    walk (b : bs) acc
      | b .&. 0xC0 == 0x40 = walk bs acc
      | b .&. 0xC0 == 0x80 = do
          (_, n) <- decodeUleb bs
          walk (drop n bs) acc
      | otherwise = Left "s390x-dwarf: unknown CFI opcode"

-- | Decode the @DW_CFA_val_offset@ and @DW_CFA_expression@ rules of one
-- FDE program, returning the @(column, offset)@ pairs and the
-- @(column, block)@ pairs. @DW_CFA_def_cfa_expression@ anchors are
-- skipped ('decodeDefCfaExpr' decodes them); every other opcode the
-- emitter produces is skipped too, and anything 'checkProgram'
-- refuses fails closed here as well.
decodeExtraOps :: [Word8] -> Either String ([(Word64, Word64)], [(Word64, [Word8])])
decodeExtraOps prog = do
  checkProgram prog
  case prog of
    (0x0C : rest) -> do
      (_, n1) <- decodeUleb rest
      let r1 = drop n1 rest
      (_, n2) <- decodeUleb r1
      walk (drop n2 r1) [] []
    (0x0F : rest) -> do
      (len, n) <- decodeUleb rest
      walk (drop (fromIntegral len + n) rest) [] []
    _ -> Left "s390x-dwarf: FDE program must open with DW_CFA_def_cfa"
  where
    walk :: [Word8] -> [(Word64, Word64)] -> [(Word64, [Word8])]
      -> Either String ([(Word64, Word64)], [(Word64, [Word8])])
    walk [] vals exprs = Right (reverse vals, reverse exprs)
    walk (0x00 : bs) vals exprs = walk bs vals exprs
    walk (0x0E : bs) vals exprs = do
      (_, n) <- decodeUleb bs
      walk (drop n bs) vals exprs
    walk (0x11 : bs) vals exprs = do
      (_, n1) <- decodeUleb bs
      (_, n2) <- decodeSleb (drop n1 bs)
      walk (drop (n1 + n2) bs) vals exprs
    walk (0x0F : bs) vals exprs = do
      (len, n) <- decodeUleb bs
      walk (drop (fromIntegral len + n) bs) vals exprs
    walk (0x14 : bs) vals exprs = do
      (col, n1) <- decodeUleb bs
      let r1 = drop n1 bs
      (off, n2) <- decodeUleb r1
      if off `mod` 8 /= 0
        then Left "s390x-dwarf: DW_CFA_val_offset not a multiple of 8"
        else Right ()
      if off > 0x100000
        then Left "s390x-dwarf: DW_CFA_val_offset out of range"
        else Right ()
      walk (drop n2 r1) ((col, off) : vals) exprs
    walk (0x10 : bs) vals exprs = do
      (col, n1) <- decodeUleb bs
      let r1 = drop n1 bs
      (len, n2) <- decodeUleb r1
      let blk = drop n2 r1
      if len > 32
        then Left "s390x-dwarf: DWARF expression block too long"
        else Right ()
      if toInteger (length blk) < toInteger len
        then Left "s390x-dwarf: truncated DWARF expression"
        else Right ()
      let (taken, _) = splitAt (fromIntegral len) blk
      if null taken
        then Left "s390x-dwarf: empty DWARF expression block"
        else Right ()
      walk (drop (fromIntegral len) blk) vals ((col, taken) : exprs)
    walk (b : bs) vals exprs
      | b .&. 0xC0 == 0x40 = walk bs vals exprs
      | b .&. 0xC0 == 0x80 = do
          (_, n) <- decodeUleb bs
          walk (drop n bs) vals exprs
      | otherwise = Left "s390x-dwarf: unknown CFI opcode"

-- Note [s390x shared-CIE linked eh_frame]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Every NCG object slice carries its own @.eh_frame@ section with the
-- same single leading CIE ('cieRecord' is fully determined: version 1,
-- empty augmentation, our three constants, all-@nop@ padding, so any
-- two valid CIEs are byte-identical). Linking merges the slices into
-- one image section that keeps exactly one copy of that shared CIE
-- followed by every slice's FDEs in ascending location order. The
-- merge is only sound when both inputs parse, both CIEs match, every
-- FDE's CIE pointer names the shared CIE (offset @0@; anything else
-- points past it and fails closed instead of unwinding against the
-- wrong augmentation), and the combined location ranges are disjoint
-- (overlapping @.text@ ranges from two slices are a section-layout
-- bug, not a mergeable table). 'linkEhFrame' pins exactly that shape;
-- 'verifyLinkedEhFrame' re-checks the CIE-pointer bound and delegates
-- the @.text@ span, ordering and program checks to 'verifyEhFrame'.
-- This Note is the unwind half of the Slice 9 codegen Note (See Note
-- [s390x Slice 9 vector packed extension] in S390xBinaryEncode) and is
-- referenced by the Slice 9 checks in S390xRelocUnwindCheck.

-- | The single CIE record (length prefix included). Content is the
-- 4-byte zero id, version @1@, empty augmentation, the three
-- alignment\/column factors, and @DW_CFA_nop@ padding. Padding makes
-- the whole record (length prefix included) a multiple of 8 bytes, so
-- the content length is @4@ modulo 8.
cieRecord :: [Word8]
cieRecord = be32 (fromIntegral (length content)) ++ content
  where
    prefix = [0, 0, 0, 0, 1, 0]
      ++ encodeUleb codeAlignFactor
      ++ encodeSleb dataAlignFactor
      ++ encodeUleb returnAddrColumn
    padLen = (4 - (length prefix `mod` 8)) `mod` 8
    content = prefix ++ replicate padLen 0x00

-- | One FDE record (length prefix included): CIE pointer @0@ (our
-- single leading CIE), absolute @initial_location@ and
-- @address_range@, then the program with @DW_CFA_nop@ padding. Like
-- the CIE, the whole record is a multiple of 8 bytes.
fdeRecord :: Word64 -> Word64 -> [Word8] -> [Word8]
fdeRecord loc range prog = be32 (fromIntegral (length content)) ++ content
  where
    body = be32 0 ++ be64 loc ++ be64 range ++ prog
    padLen = (4 - (length body `mod` 8)) `mod` 8
    content = body ++ replicate padLen 0x00

-- | Assemble a section: the CIE followed by one FDE per
-- @(location, range, program)@ triple.
emitEhFrame :: [(Word64, Word64, [Word8])] -> [Word8]
emitEhFrame fdes = cieRecord ++ concatMap emitOne fdes
  where
    emitOne (loc, range, prog) = fdeRecord loc range prog

-- | A parsed record: the payload excludes the length prefix, and for
-- an FDE the CIE pointer arrives decoded.
data RawRec
  = RawCie [Word8]
  | RawFde Word32 [Word8]
  deriving (Eq, Show)

-- | Split a section into records. Fails closed on truncation, @DWARF64@
-- markers, misaligned records, and trailing garbage past a zero
-- terminator. Position decides the kind: only the first record may be
-- the CIE, because an FDE's CIE-pointer field is @0@ exactly when it
-- references our single leading CIE — content alone cannot tell them
-- apart.
splitRecords :: [Word8] -> Either String [RawRec]
splitRecords [] = Right []
splitRecords bs = do
  (first, rest) <- splitOne True bs
  case first of
    RawCie _ -> fmap (first :) (splitRest rest)
    RawFde _ _ -> Left "s390x-dwarf: first record is not a CIE"
  where
    splitRest :: [Word8] -> Either String [RawRec]
    splitRest [] = Right []
    splitRest xs
      | length xs >= 4 && all (== 0x00) (take 4 xs) =
          if any (/= 0x00) (drop 4 xs)
          then Left "s390x-dwarf: trailing garbage after terminator"
          else Right []
      | otherwise = do
          (r, ys) <- splitOne False xs
          fmap (r :) (splitRest ys)

-- | Split one record: length prefix, id-or-CIE-pointer, payload, and
-- the remaining bytes. The flag marks the section-leading record: a
-- zero id opens the CIE there, while every later record is an FDE
-- whose 4-byte field is the CIE pointer (which is @0@ exactly when it
-- references our single leading CIE).
splitOne :: Bool -> [Word8] -> Either String (RawRec, [Word8])
splitOne isFirst bs = do
  if length bs < 4
    then Left "s390x-dwarf: truncated record header"
    else Right ()
  let len = toInteger (bytesToWord32 (take 4 bs))
      rest = drop 4 bs
  if len == 0
    then if any (/= 0x00) rest
         then Left "s390x-dwarf: trailing garbage after terminator"
         else Left "s390x-dwarf: unexpected terminator"
    else Right ()
  if len == 0xFFFFFFFF
    then Left "s390x-dwarf: DWARF64 records not supported"
    else Right ()
  if (4 + len) `mod` 8 /= 0
    then Left "s390x-dwarf: misaligned record"
    else Right ()
  if toInteger (length rest) < len
    then Left "s390x-dwarf: truncated record"
    else Right ()
  let (body, after) = splitAt (fromInteger len) rest
  rec <- parseBody body
  Right (rec, after)
  where
    parseBody :: [Word8] -> Either String RawRec
    parseBody (0 : 0 : 0 : 0 : payload)
      | isFirst = Right (RawCie payload)
      | otherwise = Right (RawFde 0 payload)
    parseBody (b0 : b1 : b2 : b3 : payload)
      | isFirst = Left "s390x-dwarf: first record is not a CIE"
      | otherwise = Right (RawFde (bytesToWord32 [b0, b1, b2, b3]) payload)
    parseBody _ = Left "s390x-dwarf: truncated CIE pointer"

-- | Big-endian bytes to a word (input is exactly 4 bytes at every
-- call site: guarded by the length checks in 'splitRecords').
bytesToWord32 :: [Word8] -> Word32
bytesToWord32 [b0, b1, b2, b3] =
  (fromIntegral b0 `shiftL` 24) .|. (fromIntegral b1 `shiftL` 16)
  .|. (fromIntegral b2 `shiftL` 8) .|. fromIntegral b3
bytesToWord32 _ = 0

-- | Big-endian bytes to a word (input is exactly 8 bytes at every
-- call site: guarded by the FDE length checks in 'checkFde').
bytesToWord64 :: [Word8] -> Word64
bytesToWord64 [b0, b1, b2, b3, b4, b5, b6, b7] =
  (fromIntegral b0 `shiftL` 56) .|. (fromIntegral b1 `shiftL` 48)
  .|. (fromIntegral b2 `shiftL` 40) .|. (fromIntegral b3 `shiftL` 32)
  .|. (fromIntegral b4 `shiftL` 24) .|. (fromIntegral b5 `shiftL` 16)
  .|. (fromIntegral b6 `shiftL` 8) .|. fromIntegral b7
bytesToWord64 _ = 0

-- | Check the CIE payload (id bytes already consumed): version @1@,
-- empty augmentation, our three constants, and all-@nop@ padding.
checkCie :: [Word8] -> Either String ()
checkCie (1 : 0 : rest) = do
  (ca, n1) <- decodeUleb rest
  if ca /= codeAlignFactor
    then Left "s390x-dwarf: CIE code alignment is not 2"
    else Right ()
  let rest1 = drop n1 rest
  (da, n2) <- decodeSleb rest1
  if da /= dataAlignFactor
    then Left "s390x-dwarf: CIE data alignment is not -8"
    else Right ()
  let rest2 = drop n2 rest1
  (ra, n3) <- decodeUleb rest2
  if ra /= returnAddrColumn
    then Left "s390x-dwarf: CIE return column is not r14"
    else Right ()
  if any (/= 0x00) (drop n3 rest2)
    then Left "s390x-dwarf: CIE trailing garbage"
    else Right ()
checkCie _ = Left "s390x-dwarf: bad CIE header"

-- | Check one CFI program: it must open with @DW_CFA_def_cfa %r15,
-- _@ or with a @DW_CFA_def_cfa_expression@ block (See Note [s390x
-- dynamic CFA expressions]), and every following byte must parse as a
-- supported opcode.
checkProgram :: [Word8] -> Either String ()
checkProgram [] = Left "s390x-dwarf: empty FDE program"
checkProgram (0x0C : rest) = do
  (reg, n1) <- decodeUleb rest
  let rest1 = drop n1 rest
  (_, n2) <- decodeUleb rest1
  if reg /= 15
    then Left "s390x-dwarf: CFA must be anchored at %r15"
    else Right ()
  checkRest (drop n2 rest1)
checkProgram (0x0F : rest) = do
  (len, n) <- decodeUleb rest
  let blk = drop n rest
  if len == 0
    then Left "s390x-dwarf: empty DWARF expression block"
    else Right ()
  if len > 32
    then Left "s390x-dwarf: DWARF expression block too long"
    else Right ()
  if toInteger (length blk) < toInteger len
    then Left "s390x-dwarf: truncated DWARF expression"
    else Right ()
  _ <- decodeDwarfExpr (take (fromIntegral len) blk)
  checkRest (drop (fromIntegral len) blk)
checkProgram _ = Left "s390x-dwarf: FDE program must open with DW_CFA_def_cfa"

-- | Check the opcodes after the opening @DW_CFA_def_cfa@: @nop@,
-- factored @advance_loc@\/@offset@, @def_cfa_offset@,
-- @offset_extended_sf@, @val_offset@ (@0x14@), @expression@ (@0x10@)
-- and @def_cfa_expression@ (@0x0F@, See Note [s390x dynamic CFA
-- expressions]). Anything else — including the multi-byte
-- @advance_loc1\/2\/4@ forms our emitter never produces — fails
-- closed so an unverifiable program cannot pass. The @val_offset@
-- offset keeps the emission bound (8-aligned, within 1 MiB) and both
-- expression forms keep the emission cap (1..32 bytes); anything
-- else fails closed here instead of entering the unwind tables.
checkRest :: [Word8] -> Either String ()
checkRest [] = Right ()
checkRest (b : bs)
  | b == 0x00 = checkRest bs
  | b == 0x0E = do
      (_, n) <- decodeUleb bs
      checkRest (drop n bs)
  | b == 0x11 = do
      (_, n1) <- decodeUleb bs
      let r1 = drop n1 bs
      (_, n2) <- decodeSleb r1
      checkRest (drop n2 r1)
  | b == 0x0F = do
      (len, n) <- decodeUleb bs
      let blk = drop n bs
      if len == 0
        then Left "s390x-dwarf: empty DWARF expression block"
        else Right ()
      if len > 32
        then Left "s390x-dwarf: DWARF expression block too long"
        else Right ()
      if toInteger (length blk) < toInteger len
        then Left "s390x-dwarf: truncated DWARF expression"
        else Right ()
      _ <- decodeDwarfExpr (take (fromIntegral len) blk)
      checkRest (drop (fromIntegral len) blk)
  | b == 0x14 = do
      (_, n1) <- decodeUleb bs
      let r1 = drop n1 bs
      (off, n2) <- decodeUleb r1
      if off `mod` 8 /= 0
        then Left "s390x-dwarf: DW_CFA_val_offset not a multiple of 8"
        else Right ()
      if off > 0x100000
        then Left "s390x-dwarf: DW_CFA_val_offset out of range"
        else Right ()
      checkRest (drop n2 r1)
  | b == 0x10 = do
      (_, n1) <- decodeUleb bs
      let r1 = drop n1 bs
      (len, n2) <- decodeUleb r1
      let blk = drop n2 r1
      if len > 32
        then Left "s390x-dwarf: DWARF expression block too long"
        else Right ()
      if toInteger (length blk) < toInteger len
        then Left "s390x-dwarf: truncated DWARF expression"
        else Right ()
      if len == 0
        then Left "s390x-dwarf: empty DWARF expression block"
        else Right ()
      checkRest (drop (fromIntegral len) blk)
  | b .&. 0xC0 == 0x40 = checkRest bs
  | b .&. 0xC0 == 0x80 = do
      (_, n) <- decodeUleb bs
      checkRest (drop n bs)
  | otherwise = Left "s390x-dwarf: unknown CFI opcode"

-- | Check one FDE: it must reference our single leading CIE, carry a
-- halfword-aligned location with a nonempty range inside @.text@,
-- and hold a well-formed program. Returns the covered range.
checkFde :: Word64 -> Word64 -> Word32 -> [Word8] -> Either String (Word64, Word64)
checkFde textBase textLen ciePtr body = do
  if ciePtr /= 0
    then Left "s390x-dwarf: FDE references unknown CIE"
    else Right ()
  if length body < 16
    then Left "s390x-dwarf: truncated FDE header"
    else Right ()
  let loc = bytesToWord64 (take 8 body)
      range = bytesToWord64 (take 8 (drop 8 body))
      prog = drop 16 body
  if loc `mod` 2 /= 0
    then Left "s390x-dwarf: misaligned FDE location"
    else Right ()
  if range == 0
    then Left "s390x-dwarf: empty FDE range"
    else Right ()
  let top = toInteger loc + toInteger range
  if toInteger loc < toInteger textBase || top > toInteger textBase + toInteger textLen
    then Left "s390x-dwarf: FDE outside .text"
    else Right ()
  checkProgram prog
  Right (loc, range)

-- | Check that FDE ranges arrive in strictly ascending, non-overlapping
-- order: unsorted or overlapping tables fail closed instead of
-- confusing an unwinder.
checkOrder :: [(Word64, Word64)] -> Either String ()
checkOrder = go Nothing
  where
    go :: Maybe Word64 -> [(Word64, Word64)] -> Either String ()
    go _ [] = Right ()
    go prev ((loc, range) : rest) = do
      case prev of
        Nothing -> Right ()
        Just end ->
          if loc < end
          then Left "s390x-dwarf: unsorted or overlapping FDE ranges"
          else Right ()
      go (Just (loc + range)) rest

-- | Verify a whole @.eh_frame@ section against the @.text@ span
-- [@textBase@, @textBase@ + @textLen@). Fails closed on an empty
-- section, a missing or malformed leading CIE, a second CIE, FDEs
-- outside @.text@, unsorted or overlapping ranges, and malformed CFI
-- programs. Returns the covered @(location, range)@ pairs in order.
verifyEhFrame :: Word64 -> Word64 -> [Word8] -> Either String [(Word64, Word64)]
verifyEhFrame textBase textLen bytes = do
  recs <- splitRecords bytes
  case recs of
    [] -> Left "s390x-dwarf: empty .eh_frame"
    (RawCie cie : rest) -> do
      checkCie cie
      -- A CIE alone unwinds nothing: require at least one FDE.
      if null rest
        then Left "s390x-dwarf: no FDE records"
        else Right ()
      ranges <- mapM checkOne rest
      checkOrder ranges
      Right ranges
    -- Defensive: 'splitRecords' never yields this shape.
    (RawFde _ _ : _) -> Left "s390x-dwarf: first record is not a CIE"
  where
    checkOne (RawFde ptr body) = checkFde textBase textLen ptr body
    -- Defensive: 'splitOne' only yields FDEs past the first record.
    checkOne (RawCie _) = Left "s390x-dwarf: multiple CIEs not supported"

-- Note [s390x CFI contract]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~
-- The CFA is the caller's stack pointer: after @mkFrame n@ emits
-- @AGHI %r15,-n@, @DW_CFA_def_cfa %r15,n@ re-anchors it, so every FDE
-- program opens with that opcode (the verifier rejects any program
-- that does not). The return-address column is @%r14@ because @BRASL@
-- stores its return address there; the code alignment factor is @2@
-- because instructions are halfword-aligned; the data alignment
-- factor is @-8@ because the ABI save area and all our slots are
-- 8-byte units. 'frameProgram' ties each saved register to a slot
-- inside the frame (@-frameSize <= off < 0@, multiple of 8) so the
-- emitted factored offsets cannot describe a slot the frame does not
-- own. This Note is the unwinding half of the branch-encoding half in
-- See Note [s390x relocation numbers] in S390xBinaryEncode.

-- ---------------------------------------------------------------------------
-- Slice 5 multi-function frame-restore checks.
-- ---------------------------------------------------------------------------

-- Note [s390x multi-function frame restore]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A linked image carries one FDE per function, and the unwinder steps
-- from callee to caller by restoring registers from those rules. The
-- load-bearing rule is the return-address column (@%r14@, column 14):
-- without a saved @%r14@ location the unwinder cannot find the
-- caller's resume address, so a function whose program lacks a column
-- 14 rule unwinds nowhere. 'verifyMultiFdeRestore' checks a whole
-- @.eh_frame@ section with at least two functions (caller plus
-- callee): every FDE must verify, every program must decode to CFA
-- plus @(column, factored-offset)@ rules with unique columns, and
-- every function must carry the column-14 restore rule. A single-FDE
-- section, a missing @%r14@ rule, or a duplicated column fails closed.
-- The decode half ('decodeProgram') is total over the opcodes the
-- emitter produces ('checkRest' admits exactly those); anything else
-- fails closed in 'checkProgram' before decoding starts.

-- | Decode one CFI program into its CFA size and its
-- @(column, factored-offset)@ rules. A @DW_CFA_def_cfa_expression@
-- opening names a computed CFA, so it decodes to size @0@ with the
-- remaining rules. Fails closed on anything 'checkProgram' refuses.
decodeProgram :: [Word8] -> Either String (Word64, [(Word64, Int64)])
decodeProgram prog = do
  checkProgram prog
  case prog of
    (0x0C : rest) -> do
      (_, n1) <- decodeUleb rest
      let rest1 = drop n1 rest
      (cfa, n2) <- decodeUleb rest1
      (rules, _) <- decodeRules (drop n2 rest1)
      Right (cfa, rules)
    (0x0F : rest) -> do
      (len, n) <- decodeUleb rest
      (rules, _) <- decodeRules (drop (fromIntegral len + n) rest)
      Right (0, rules)
    _ -> Left "s390x-dwarf: FDE program must open with DW_CFA_def_cfa"
  where
    decodeRules :: [Word8] -> Either String ([(Word64, Int64)], [Word8])
    decodeRules [] = Right ([], [])
    decodeRules (0x00 : bs) = decodeRules bs
    decodeRules (0x0E : bs) = do
      (_, n) <- decodeUleb bs
      decodeRules (drop n bs)
    decodeRules (0x11 : bs) = do
      (col, n1) <- decodeUleb bs
      let r1 = drop n1 bs
      (off, n2) <- decodeSleb r1
      fmap (\(rs, t) -> ((col, off) : rs, t)) (decodeRules (drop n2 r1))
    -- @val_offset@, @expression@ and @def_cfa_expression@ rules are
    -- not factored offsets, so 'decodeProgram' skips them (their bounds
    -- are already pinned by 'checkProgram'); 'decodeExtraOps' and
    -- 'decodeDefCfaExpr' decode them explicitly.
    decodeRules (0x0F : bs) = do
      (len, n) <- decodeUleb bs
      decodeRules (drop (fromIntegral len + n) bs)
    decodeRules (0x14 : bs) = do
      (_, n1) <- decodeUleb bs
      let r1 = drop n1 bs
      (_, n2) <- decodeUleb r1
      decodeRules (drop n2 r1)
    decodeRules (0x10 : bs) = do
      (_, n1) <- decodeUleb bs
      let r1 = drop n1 bs
      (len, n2) <- decodeUleb r1
      decodeRules (drop (fromIntegral len + n2) r1)
    decodeRules (b : bs)
      | b .&. 0xC0 == 0x40 = decodeRules bs
      | b .&. 0xC0 == 0x80 = do
          (_, n) <- decodeUleb bs
          decodeRules (drop n bs)
      | otherwise = Left "s390x-dwarf: unknown CFI opcode"

-- | Check decoded per-function programs for frame restore: at least
-- two functions (caller plus callee), unique columns per function,
-- and a column-14 (@%r14@ return-address) restore rule in every
-- function. Returns the per-function rule counts.
checkFrameRestore :: [(Word64, [(Word64, Int64)])]
  -> Either String [Int]
checkFrameRestore progs = do
  if length progs < 2
    then Left "s390x-dwarf: need at least two functions for frame restore"
    else Right ()
  mapM checkOne progs
  where
    checkOne :: (Word64, [(Word64, Int64)]) -> Either String Int
    checkOne (_, rules) = do
      let cols = map fst rules
          colSet = Set.fromList cols
      if Set.size colSet /= length cols
        then Left "s390x-dwarf: duplicate CFI column in FDE program"
        else Right ()
      if returnAddrColumn `Set.notMember` colSet
        then Left "s390x-dwarf: FDE program has no %r14 restore rule"
        else Right ()
      Right (length rules)

-- | Verify a whole multi-function @.eh_frame@ section for frame
-- restore: every FDE verifies against @.text@, every program decodes,
-- and every function carries the @%r14@ restore rule. Returns the
-- @(location, (cfa-size, decoded-rules))@ triples in order.
verifyMultiFdeRestore :: Word64 -> Word64 -> [Word8]
  -> Either String [(Word64, (Word64, [(Word64, Int64)]))]
verifyMultiFdeRestore textBase textLen bytes = do
  recs <- splitRecords bytes
  case recs of
    [] -> Left "s390x-dwarf: empty .eh_frame"
    (RawCie cie : rest) -> do
      checkCie cie
      if null rest
        then Left "s390x-dwarf: no FDE records"
        else Right ()
      decoded <- mapM checkFdeProg rest
      let ranges = [r | (r, _) <- decoded]
          progs = [(loc, prog) | ((loc, _), prog) <- decoded]
      _ <- checkFrameRestore (map snd progs)
      checkOrder ranges
      Right progs
    (RawFde _ _ : _) -> Left "s390x-dwarf: first record is not a CIE"
  where
    checkFdeProg :: RawRec
      -> Either String ((Word64, Word64), (Word64, [(Word64, Int64)]))
    checkFdeProg (RawFde ptr body) = do
      range <- checkFde textBase textLen ptr body
      (cfa, rules) <- decodeProgram (drop 16 body)
      Right (range, (cfa, rules))
    -- Defensive: 'splitOne' only yields FDEs past the first record.
    checkFdeProg (RawCie _) =
      Left "s390x-dwarf: multiple CIEs not supported"

-- | Split a section into its CIE payload and its FDE @(CIE
-- pointer, body)@ pairs. Fails closed on a missing CIE or on a second
-- CIE.
splitCieFdes :: [RawRec] -> Either String ([Word8], [(Word32, [Word8])])
splitCieFdes (RawCie cie : rest) = do
  bodies <- mapM requireFde rest
  Right (cie, bodies)
  where
    requireFde :: RawRec -> Either String (Word32, [Word8])
    requireFde (RawFde ptr body) = Right (ptr, body)
    -- Defensive: 'splitOne' only yields FDEs past the first record.
    requireFde (RawCie _) = Left "s390x-dwarf: multiple CIEs not supported"
splitCieFdes _ = Left "s390x-dwarf: first record is not a CIE"

-- | Merge two per-slice @.eh_frame@ sections that share the single
-- leading CIE into one section: one copy of the shared CIE followed
-- by every FDE in ascending location order. Fails closed on
-- unparseable input, on CIE mismatches, on FDE CIE pointers that name
-- anything but the shared CIE (offset @0@), and on overlapping FDE
-- ranges across the two slices. See Note [s390x shared-CIE linked
-- eh_frame].
linkEhFrame :: [Word8] -> [Word8] -> Either String [Word8]
linkEhFrame secA secB = do
  recsA <- splitRecords secA
  recsB <- splitRecords secB
  (cieA, fdesA) <- splitCieFdes recsA
  (cieB, fdesB) <- splitCieFdes recsB
  if cieA /= cieB
    then Left "s390x-dwarf: linked .eh_frame CIE mismatch"
    else Right ()
  mapM_ checkPtr (map fst (fdesA ++ fdesB))
  triples <- mapM bodyTriple (map snd (fdesA ++ fdesB))
  let ordered = sortBy cmpLoc triples
  checkOrder [(loc, range) | (loc, range, _) <- ordered]
  Right (emitEhFrame ordered)
  where
    checkPtr :: Word32 -> Either String ()
    checkPtr ptr
      | ptr /= 0 =
          Left "s390x-dwarf: FDE CIE pointer past shared CIE bounds"
      | otherwise = Right ()
    bodyTriple :: [Word8] -> Either String (Word64, Word64, [Word8])
    bodyTriple body = do
      if length body < 16
        then Left "s390x-dwarf: truncated FDE header"
        else Right ()
      let loc = bytesToWord64 (take 8 body)
          range = bytesToWord64 (take 8 (drop 8 body))
      if range == 0
        then Left "s390x-dwarf: empty FDE range"
        else Right ()
      Right (loc, range, drop 16 body)
    cmpLoc :: (Word64, Word64, [Word8]) -> (Word64, Word64, [Word8]) -> Ordering
    cmpLoc (a, _, _) (b, _, _) = compare a b

-- | Verify a linked @.eh_frame@ section against the @.text@ span:
-- every FDE's CIE pointer must name the shared leading CIE (offset
-- @0@; anything else points past it), then the whole section verifies
-- with 'verifyEhFrame'. See Note [s390x shared-CIE linked eh_frame].
verifyLinkedEhFrame :: Word64 -> Word64 -> [Word8]
  -> Either String [(Word64, Word64)]
verifyLinkedEhFrame textBase textLen bytes = do
  recs <- splitRecords bytes
  mapM_ checkPtr recs
  verifyEhFrame textBase textLen bytes
  where
    checkPtr :: RawRec -> Either String ()
    checkPtr (RawCie _) = Right ()
    checkPtr (RawFde ptr _)
      | ptr /= 0 =
          Left "s390x-dwarf: FDE CIE pointer past shared CIE bounds"
      | otherwise = Right ()
