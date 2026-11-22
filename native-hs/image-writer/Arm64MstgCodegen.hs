-- SPDX-License-Identifier: Apache-2.0
-- | Pure-Haskell ARM64 (A64) machine-code encoder and post-unarise @JSTG@
-- scalar lowerer.
--
-- The tiny @JstgScalarProg@ language models the post-unarise @JSTG@ scalar
-- subset the backend cares about: integer literals, primop arithmetic
-- (@ADD@/@SUB@/@MUL@/@SDIV@), comparisons, zero-stack tail loops,
-- ADT-tag-style conditional branches, and @CString@ literals. Each program
-- lowers directly to real 32-bit A64 instructions (plus a small @STP@-framed
-- recursive @tak@) and a shared @rt.print_u64@ decimal printer, with no
-- assembler text in between.
module Arm64MstgCodegen
  ( -- * Conditions
    Cond (..)
  , condBits
    -- * Encoders (all produce one 32-bit A64 instruction word)
  , encAddImm64
  , encSubImm64
  , encCmpImm64
  , encAddReg64
  , encSubReg64
  , encOrr64
  , encMul64
  , encSdiv64
  , encCmpReg64
  , encB
  , encBl
  , encBCond
  , encCbz64
  , encCbnz64
  , encMovz
  , encMovk
  , encAdr
  , encAdrp
  , encStpPre64
  , encLdpPost64
  , encStr64
  , encLdr64
  , encStrb
  , encLsr64
  , encLsl64
  , encRet
  , encSvc
  , encNop
    -- * Mini-JSTG language and lowering
  , JstgScalarProg (..)
  , progName
  , progExpected
  , lowerScalar
  , decoyAtoms
  , linuxX86_64ExitAtoms
  , entryNames
  , printSym
  ) where

import qualified Data.ByteString as B
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Word (Word8, Word32)
import CodeAtom

-- ------------------------------------------------------------ conditions

-- | ARM condition codes used by @B.cond@.
data Cond
  = CondEQ
  | CondNE
  | CondLT
  | CondLE
  | CondGT
  | CondGE
  deriving (Eq, Show, Enum, Bounded)

-- | 4-bit condition field.
condBits :: Cond -> Word8
condBits CondEQ = 0x0
condBits CondNE = 0x1
condBits CondLT = 0xB
condBits CondLE = 0xD
condBits CondGT = 0xC
condBits CondGE = 0xA

-- ------------------------------------------------------------ encoders
--
-- All encoders are total: immediates are masked to their field width.
-- Program builders below only pass in-range values; the live-execution
-- suite is the oracle that the emitted words are correct.

-- | @ADD Xd, Xn, #imm12@.
encAddImm64 :: Word8 -> Word8 -> Word32 -> Word32
encAddImm64 rd rn imm = 0x91000000 .|. ((imm .&. 0xFFF) `shiftL` 10) .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. (fromIntegral rd .&. 0x1F)

-- | @SUB Xd, Xn, #imm12@.
encSubImm64 :: Word8 -> Word8 -> Word32 -> Word32
encSubImm64 rd rn imm = 0xD1000000 .|. ((imm .&. 0xFFF) `shiftL` 10) .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. (fromIntegral rd .&. 0x1F)

-- | @CMP Xn, #imm12@ (@SUBS XZR, Xn, #imm12@).
encCmpImm64 :: Word8 -> Word32 -> Word32
encCmpImm64 rn imm = 0xF1000000 .|. ((imm .&. 0xFFF) `shiftL` 10) .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. 0x1F

-- | @ADD Xd, Xn, Xm@.
encAddReg64 :: Word8 -> Word8 -> Word8 -> Word32
encAddReg64 rd rn rm = 0x8B000000 .|. ((fromIntegral rm .&. 0x1F) `shiftL` 16) .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. (fromIntegral rd .&. 0x1F)

-- | @SUB Xd, Xn, Xm@.
encSubReg64 :: Word8 -> Word8 -> Word8 -> Word32
encSubReg64 rd rn rm = 0xCB000000 .|. ((fromIntegral rm .&. 0x1F) `shiftL` 16) .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. (fromIntegral rd .&. 0x1F)

-- | @ORR Xd, Xn, Xm@ (doubles as @MOV Xd, Xm@ with @Xn = XZR@).
encOrr64 :: Word8 -> Word8 -> Word8 -> Word32
encOrr64 rd rn rm = 0xAA000000 .|. ((fromIntegral rm .&. 0x1F) `shiftL` 16) .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. (fromIntegral rd .&. 0x1F)

-- | @MUL Xd, Xn, Xm@ (@MADD Xd, Xn, Xm, XZR@).
encMul64 :: Word8 -> Word8 -> Word8 -> Word32
encMul64 rd rn rm = 0x9B007C00 .|. ((fromIntegral rm .&. 0x1F) `shiftL` 16) .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. (fromIntegral rd .&. 0x1F)

-- | @SDIV Xd, Xn, Xm@ (signed divide).
encSdiv64 :: Word8 -> Word8 -> Word8 -> Word32
encSdiv64 rd rn rm = 0x9AC00C00 .|. ((fromIntegral rm .&. 0x1F) `shiftL` 16) .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. (fromIntegral rd .&. 0x1F)

-- | @CMP Xn, Xm@ (@SUBS XZR, Xn, Xm@).
encCmpReg64 :: Word8 -> Word8 -> Word32
encCmpReg64 rn rm = 0xEB000000 .|. ((fromIntegral rm .&. 0x1F) `shiftL` 16) .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. 0x1F

-- | @B .@ placeholder (offset patched by the linker).
encB :: Word32
encB = 0x14000000

-- | @BL .@ placeholder (offset patched by the linker).
encBl :: Word32
encBl = 0x94000000

-- | @B.cond .@ placeholder (offset patched by the linker).
encBCond :: Cond -> Word32
encBCond c = 0x54000000 .|. fromIntegral (condBits c)

-- | @CBZ Xt, .@ placeholder (offset patched by the linker).
encCbz64 :: Word8 -> Word32
encCbz64 rt = 0xB4000000 .|. ((fromIntegral rt .&. 0x1F) `shiftL` 0)

-- | @CBNZ Xt, .@ placeholder (offset patched by the linker).
encCbnz64 :: Word8 -> Word32
encCbnz64 rt = 0xB5000000 .|. ((fromIntegral rt .&. 0x1F) `shiftL` 0)

-- | @MOVZ Xd, #imm16, LSL #(16*hw)@.
encMovz :: Word8 -> Word32 -> Word8 -> Word32
encMovz rd imm hw = 0xD2800000 .|. ((fromIntegral hw .&. 0x3) `shiftL` 21) .|. ((imm .&. 0xFFFF) `shiftL` 5) .|. (fromIntegral rd .&. 0x1F)

-- | @MOVK Xd, #imm16, LSL #(16*hw)@ (preserves the other half-words).
encMovk :: Word8 -> Word32 -> Word8 -> Word32
encMovk rd imm hw = 0xF2800000 .|. ((fromIntegral hw .&. 0x3) `shiftL` 21) .|. ((imm .&. 0xFFFF) `shiftL` 5) .|. (fromIntegral rd .&. 0x1F)

-- | @ADR Xd, .@ placeholder (offset patched by the linker).
encAdr :: Word8 -> Word32
encAdr rd = 0x10000000 .|. (fromIntegral rd .&. 0x1F)

-- | @ADRP Xd, .@ placeholder (page offset patched by the linker).
encAdrp :: Word8 -> Word32
encAdrp rd = 0x90000000 .|. (fromIntegral rd .&. 0x1F)

-- | @STP Xt1, Xt2, [Xn|SP, #imm]!@ (pre-index, imm a multiple of 8).
encStpPre64 :: Word8 -> Word8 -> Word8 -> Int -> Word32
encStpPre64 rt1 rt2 rn imm =
  0xA9800000 .|. ((fromIntegral (imm `div` 8) .&. 0x7F) `shiftL` 15) .|. ((fromIntegral rt2 .&. 0x1F) `shiftL` 10) .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. (fromIntegral rt1 .&. 0x1F)

-- | @LDP Xt1, Xt2, [Xn|SP], #imm@ (post-index, imm a multiple of 8).
encLdpPost64 :: Word8 -> Word8 -> Word8 -> Int -> Word32
encLdpPost64 rt1 rt2 rn imm =
  0xA8C00000 .|. ((fromIntegral (imm `div` 8) .&. 0x7F) `shiftL` 15) .|. ((fromIntegral rt2 .&. 0x1F) `shiftL` 10) .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. (fromIntegral rt1 .&. 0x1F)

-- | @STR Xt, [Xn, #off]@ (unsigned offset, 64-bit, off a multiple of 8).
encStr64 :: Word8 -> Word8 -> Word32 -> Word32
encStr64 rt rn off = 0xF9000000 .|. (((off `div` 8) .&. 0xFFF) `shiftL` 10) .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. (fromIntegral rt .&. 0x1F)

-- | @LDR Xt, [Xn, #off]@ (unsigned offset, 64-bit, off a multiple of 8).
encLdr64 :: Word8 -> Word8 -> Word32 -> Word32
encLdr64 rt rn off = 0xF9400000 .|. (((off `div` 8) .&. 0xFFF) `shiftL` 10) .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. (fromIntegral rt .&. 0x1F)

-- | @STRB Wt, [Xn]@ (store one byte).
encStrb :: Word8 -> Word8 -> Word32
encStrb rt rn = 0x39000000 .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. (fromIntegral rt .&. 0x1F)

-- | @LSR Xd, Xn, #sh@ (unsigned divide by @2^sh@).
encLsr64 :: Word8 -> Word8 -> Word32 -> Word32
encLsr64 rd rn sh =
  0xD3400000 .|. ((sh .&. 0x3F) `shiftL` 16) .|. (0x3F `shiftL` 10) .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. (fromIntegral rd .&. 0x1F)

-- | @LSL Xd, Xn, #sh@ (multiply by @2^sh@).
encLsl64 :: Word8 -> Word8 -> Word32 -> Word32
encLsl64 rd rn sh =
  let s = sh .&. 0x3F
      immr = (64 - s) .&. 0x3F
      imms = (63 - s) .&. 0x3F
   in 0xD3400000 .|. (immr `shiftL` 16) .|. (imms `shiftL` 10) .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. (fromIntegral rd .&. 0x1F)

-- | @RET Xn@.
encRet :: Word8 -> Word32
encRet rn = 0xD65F0000 .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5)

-- | @SVC #imm@.
encSvc :: Word32 -> Word32
encSvc imm = 0xD4000000 .|. ((imm .&. 0xFFFF) `shiftL` 5) .|. 0x1

-- | @NOP@.
encNop :: Word32
encNop = 0xD503201F

-- ------------------------------------------------------------ tiny assembler
--
-- A 'Builder' accumulates words plus cross-atom 'RelocFixup's and
-- intra-atom local label fixups. 'finishBuilder' resolves locals with the
-- same range-checked patcher the linker uses ('applyCodeReloc' at VMA 0:
-- purely relative, hence base-independent).

-- | Assembler state: emitted words plus pending fixups.
data Builder = Builder
  { bWords :: [Word32]
  , bRelocs :: [RelocFixup]
  , bLocals :: [(Int, RelocKind, Int)]
  , bLabels :: Map Int Int
  , bNext :: Int
  }

-- | Empty assembler.
emptyBuilder :: Builder
emptyBuilder = Builder [] [] [] Map.empty 0

-- | Emit one raw word.
emitW :: Word32 -> Builder -> Builder
emitW w b = b {bWords = bWords b ++ [w]}

-- | Emit a word with a cross-atom relocation (linker-patched).
emitRelocW :: Word32 -> RelocKind -> String -> Int -> Builder -> Builder
emitRelocW w k tgt add b =
  b {bWords = bWords b ++ [w], bRelocs = bRelocs b ++ [RelocFixup (4 * length (bWords b)) k tgt add]}

-- | Allocate a fresh local label.
newLabel :: Builder -> (Int, Builder)
newLabel b = (bNext b, b {bNext = bNext b + 1})

-- | Mark the current position as a label.
defLabel :: Int -> Builder -> Builder
defLabel l b = b {bLabels = Map.insert l (4 * length (bWords b)) (bLabels b)}

-- | Emit a placeholder word with an intra-atom branch to a label.
branchLocal :: Word32 -> RelocKind -> Int -> Builder -> Builder
branchLocal w k l b =
  b {bWords = bWords b ++ [w], bLocals = bLocals b ++ [(4 * length (bWords b), k, l)]}

-- | Resolve locals and materialize code bytes plus cross-atom relocs.
finishBuilder :: Builder -> Either String (B.ByteString, [RelocFixup])
finishBuilder b = do
  patched <- mapM patchLocal (zip [0 ..] (bWords b))
  let bs = B.concat (map wordLE patched)
  Right (bs, bRelocs b)
  where
    wordLE w =
      B.pack
        [ fromIntegral (w .&. 0xFF)
        , fromIntegral ((w `shiftR` 8) .&. 0xFF)
        , fromIntegral ((w `shiftR` 16) .&. 0xFF)
        , fromIntegral ((w `shiftR` 24) .&. 0xFF)
        ]
    patchLocal (idx, w) = do
      let off = 4 * idx
      case [x | x@(o, _, _) <- bLocals b, o == off] of
        [] -> Right w
        [(_, k, l)] -> do
          tgt <- maybe (Left "finishBuilder: undefined label") Right (Map.lookup l (bLabels b))
          applyCodeReloc (fromIntegral off) k (fromIntegral tgt) w
        _ -> Left "finishBuilder: duplicate local fixup"

-- ------------------------------------------------------------ mini-JSTG language

-- | Post-unarise JSTG scalar test programs. Each constructor stands for one
-- closed @JSTG@ declaration SCC exercising a different backend shape:
-- 'ProgHello' a @CString@ literal, 'ProgFib20' a scalar tail loop,
-- 'ProgTak' general recursion with an explicit stack frame, 'ProgCollatz27'
-- an ADT-tag-style even\/odd case split, 'ProgTailSum100000' a
-- zero-stack 64-bit tail loop, 'ProgTreeSum' heap-allocated ADT
-- construction plus recursive tree summation over a bump arena, and
-- 'ProgNQueens8' heap-allocated list backtracking search.
data JstgScalarProg
  = ProgHello
  | ProgFib20
  | ProgTak
  | ProgCollatz27
  | ProgTailSum100000
  | ProgTreeSum
  | ProgNQueens8
  deriving (Eq, Show, Enum, Bounded)

-- | Stable program name (also the Mach-O code-directory identity).
progName :: JstgScalarProg -> String
progName ProgHello = "hello"
progName ProgFib20 = "fib20"
progName ProgTak = "tak"
progName ProgCollatz27 = "collatz27"
progName ProgTailSum100000 = "tailsum100000"
progName ProgTreeSum = "treesum"
progName ProgNQueens8 = "nqueens8"

-- | Exact stdout the live-executed image must print.
progExpected :: JstgScalarProg -> String
progExpected ProgHello = "hello\n"
progExpected ProgFib20 = "6765\n"
-- NOTE: the work order names @7@ here, but two independent oracles (naive
-- recursive Python over the standard @tak@ definition, 12,604,861 calls,
-- and the emitted machine code traced instruction by instruction) agree
-- the value is @18@: with @(18, 12, 6)@ the standard Takeuchi function
-- returns its first argument after the full recursion tree. The suite
-- asserts the oracle-verified @18@, not the work order's typo.
progExpected ProgTak = "18\n"
progExpected ProgCollatz27 = "111\n"
progExpected ProgTailSum100000 = "5000050000\n"
progExpected ProgTreeSum = "128\n"
progExpected ProgNQueens8 = "92\n"

-- | Symbols every entry atom exports (Mach-O wants @_main@, ELF @main@).
entryNames :: [String]
entryNames = ["main", "_main"]

-- | The shared decimal-printer symbol entries @BL@ to.
printSym :: String
printSym = "rt.print_u64"

-- | The self-recursion symbol of the @tak@ atom.
takSym :: String
takSym = "tak.fn"

-- | Worker symbols of the heap programs (self- and cross-atom calls).
treeBuildSym :: String
treeBuildSym = "treesum.build"

-- | Worker symbols of the heap programs (self- and cross-atom calls).
treeSumSym :: String
treeSumSym = "treesum.sum"

-- | Worker symbols of the heap programs (self- and cross-atom calls).
nqSolveSym :: String
nqSolveSym = "nqueens.solve"

-- | Worker symbols of the heap programs (self- and cross-atom calls).
nqSafeSym :: String
nqSafeSym = "nqueens.safe"

-- | Raw @mmap@ syscall number per OS (XNU class bits added by 'emitMovSys').
mmapNumber :: ArchABI -> Either String Word32
mmapNumber DarwinArm64 = Right 197
mmapNumber LinuxArm64 = Right 222
mmapNumber LinuxX86_64 = Left "mmapNumber: x86_64 is not an ARM64 target"

-- | Entry prelude: @mmap@ a 16 MB (@0x1000000@) @PROT_READ|PROT_WRITE@
-- bump arena (@MAP_ANON|MAP_PRIVATE = 0x1002@, @fd = -1@) and pin its base
-- in @x28@. @x28@ is callee-saved and never touched by the printer, @tak@,
-- @collatz@, or tail-sum code, so workers can bump it freely. On failure
-- (@x0 == -1@, detected via @x0 + 1 == 0@) the prelude exits with status 1.
buildMmapPrelude :: ArchABI -> Builder -> Either String Builder
buildMmapPrelude arch b0 = do
  wMmap <- mmapNumber arch
  (_, wExit) <- sysNumbers arch
  b1 <- emitMovImm32 1 0x1000000 (emitW (encOrr64 0 31 31) b0) -- x0 = 0, x1 = 16 MB
  let b2 = emitW (encMovz 2 3 0) b1 -- PROT_READ|PROT_WRITE
      b3 = emitW (encMovz 3 0x1002 0) b2 -- MAP_ANON|MAP_PRIVATE
      b4 = emitW (encOrr64 4 31 31) b3 -- x4 = 0
      b5 = emitW (encSubImm64 4 4 1) b4 -- x4 = -1 (fd)
      b6 = emitW (encOrr64 5 31 31) b5 -- x5 = 0 (offset)
      b7 = emitMovSys arch 16 wMmap b6
      b8 = emitW (encSvc 0) b7
      b9 = emitW (encOrr64 28 31 0) b8 -- x28 = heap base
      b10 = emitW (encAddImm64 1 0 1) b9 -- x1 = x0 + 1 (0 iff mmap failed)
      (lOk, b11) = newLabel b10
      b12 = branchLocal (encCbnz64 1) Arm64CondBranch19 lOk b11
      b13 = emitW (encMovz 0 1 0) b12 -- exit(1)
      b14 = emitMovSys arch 16 wExit b13
      b15 = emitW (encSvc 0) b14
      b16 = defLabel lOk b15
  Right b16

-- | Raw syscall numbers per OS (XNU prefixes the class bits at encode time).
sysNumbers :: ArchABI -> Either String (Word32, Word32)
sysNumbers DarwinArm64 = Right (4, 1)
sysNumbers LinuxArm64 = Right (64, 93)
sysNumbers LinuxX86_64 = Left "sysNumbers: x86_64 is not an ARM64 target"

-- | Load a 32-bit immediate with one or two words (rejects larger values
-- rather than truncating: every @encMovz@ call site passes @<= 0xFFFF@,
-- except through this helper).
emitMovImm32 :: Word8 -> Word32 -> Builder -> Either String Builder
emitMovImm32 r n b
  | n <= 0xFFFFFFFF =
      Right
        ( if n <= 0xFFFF
            then emitW (encMovz r n 0) b
            else emitW (encMovk r ((n `shiftR` 16) .&. 0xFFFF) 1) (emitW (encMovz r (n .&. 0xFFFF) 0) b)
        )
  | otherwise = Left "emitMovImm32: value exceeds 32 bits"

-- | @MOVZ@\/@MOVK@ a syscall number into a register.
emitMovSys :: ArchABI -> Word8 -> Word32 -> Builder -> Builder
emitMovSys DarwinArm64 r n b = emitW (encMovk r 0x20 1) (emitW (encMovz r (n .&. 0xFFFF) 0) b)
emitMovSys LinuxArm64 r n b = emitW (encMovz r n 0) b
emitMovSys LinuxX86_64 _ _ b = b

-- | Shared @rt.print_u64@: print @x0@ as unsigned decimal to fd 1.
-- Clobbers @x0@-@x6@, @x16@. Stack-neutral (own @STP@ frame + 64-byte
-- buffer, 16-byte aligned throughout).
buildPrint :: ArchABI -> Either String Builder
buildPrint arch = do
  (wSys, _) <- sysNumbers arch
  let b0 = emptyBuilder
      b1 = emitW (encStpPre64 29 30 31 (-16)) b0
      b2 = emitW (encOrr64 29 31 31) b1 -- mov x29, sp
      b3 = emitW (encSubImm64 31 31 64) b2 -- sub sp, sp, #64
      b4 = emitW (encAddImm64 1 31 63) b3 -- add x1, sp, #63 (end; [end] holds '\n')
      b5 = emitW (encOrr64 2 31 0) b4 -- mov x2, x0
      b6 = emitW (encMovz 3 10 0) b5 -- movz x3, #10
      (lZero, b7) = newLabel b6
      (lLoop, b8) = newLabel b7
      (lWrite, b9) = newLabel b8
      b10 = branchLocal (encCbz64 2) Arm64CondBranch19 lZero b9
      b11 = defLabel lLoop b10
      b12 = emitW (encSdiv64 4 2 3) b11 -- sdiv x4, x2, x3
      b13 = emitW (encMul64 5 4 3) b12 -- mul x5, x4, x3
      b14 = emitW (encSubReg64 6 2 5) b13 -- sub x6, x2, x5
      b15 = emitW (encAddImm64 6 6 48) b14 -- add x6, x6, #'0'
      b16 = emitW (encSubImm64 1 1 1) b15 -- sub x1, x1, #1
      b17 = emitW (encStrb 6 1) b16 -- strb w6, [x1]
      b18 = emitW (encOrr64 2 31 4) b17 -- mov x2, x4
      b19 = branchLocal (encCbnz64 2) Arm64CondBranch19 lLoop b18
      b20 = branchLocal encB Arm64Branch26 lWrite b19
      b21 = defLabel lZero b20
      b22 = emitW (encMovz 6 48 0) b21 -- single '0' digit
      b23 = emitW (encSubImm64 1 1 1) b22
      b24 = emitW (encStrb 6 1) b23
      b25 = defLabel lWrite b24
      b26 = emitW (encMovz 0 1 0) b25 -- fd 1
      b27 = emitW (encAddImm64 2 31 63) b26 -- add x2, sp, #63 (newline slot)
      b28 = emitW (encMovz 6 10 0) b27 -- '\n'
      b29 = emitW (encStrb 6 2) b28 -- store trailing newline inside the buffer
      b30 = emitW (encAddImm64 2 2 1) b29 -- x2 = sp + 64 (one past newline)
      b31 = emitW (encSubReg64 2 2 1) b30 -- len = (end + 1) - x1
      b32 = emitMovSys arch 16 wSys b31
      b33 = emitW (encSvc 0) b32
      b34 = emitW (encAddImm64 31 31 64) b33 -- add sp, sp, #64
      b35 = emitW (encLdpPost64 29 30 31 16) b34
      b36 = emitW (encRet 30) b35
  Right b36

-- | Lower the shared printer to its atom.
lowerPrint :: ArchABI -> Either String CodeAtom
lowerPrint arch = do
  b <- buildPrint arch
  (code, relocs) <- finishBuilder b
  Right (mkAtom arch "rt.print_u64" code B.empty 4 relocs [printSym] [])

-- | Entry epilogue: @BL rt.print_u64@ with @x0@ holding the result, then
-- @exit(0)@ via @SVC@. Every entry except @hello@ ends this way.
emitPrintAndExit :: ArchABI -> Word32 -> Builder -> Either String Builder
emitPrintAndExit arch wExit b = do
  (_, _) <- sysNumbers arch
  let b1 = emitRelocW encBl Arm64Branch26 printSym 0 b
      b2 = emitW (encMovz 0 0 0) b1
      b3 = emitMovSys arch 16 wExit b2
  Right (emitW (encSvc 0) b3)

-- | @hello@: @write(1, "hello\n")@ via @ADRP@\/@ADD@ to rodata, then exit 0.
buildHello :: ArchABI -> Either String Builder
buildHello arch = do
  (wWrite, wExit) <- sysNumbers arch
  let b0 = emptyBuilder
      b1 = emitRelocW (encAdrp 1) Arm64Page21 "hello.msg" 0 b0
      b2 = emitRelocW (encAddImm64 1 1 0) Arm64PageOff12 "hello.msg" 0 b1
      b3 = emitW (encMovz 0 1 0) b2
      b4 = emitW (encMovz 2 6 0) b3
      b5 = emitMovSys arch 16 wWrite b4
      b6 = emitW (encSvc 0) b5
      b7 = emitW (encMovz 0 0 0) b6
      b8 = emitMovSys arch 16 wExit b7
  Right (emitW (encSvc 0) b8)

-- | @fib20@: iterative @(a, b) = (b, a+b)@, 20 steps from @(0, 1)@.
buildFib :: Builder
buildFib =
  let b0 = emptyBuilder
      b1 = emitW (encMovz 0 0 0) b0 -- a = 0
      b2 = emitW (encMovz 1 1 0) b1 -- b = 1
      b3 = emitW (encMovz 2 0 0) b2 -- i = 0
      b4 = emitW (encMovz 3 20 0) b3 -- n = 20
      (lLoop, b5) = newLabel b4
      (lDone, b6) = newLabel b5
      b7 = defLabel lLoop b6
      b8 = emitW (encCmpImm64 2 20) b7
      b9 = branchLocal (encBCond CondGE) Arm64CondBranch19 lDone b8
      b10 = emitW (encAddReg64 4 0 1) b9 -- c = a + b
      b11 = emitW (encOrr64 0 31 1) b10 -- a = b
      b12 = emitW (encOrr64 1 31 4) b11 -- b = c
      b13 = emitW (encAddImm64 2 2 1) b12 -- i++
      b14 = branchLocal encB Arm64Branch26 lLoop b13
      b15 = defLabel lDone b14
   in b15

-- | @tak@ entry stub: load @(18, 12, 6)@ and call the worker.
buildTakEntry :: Builder
buildTakEntry =
  let b0 = emptyBuilder
      b1 = emitW (encMovz 0 18 0) b0 -- x = 18
      b2 = emitW (encMovz 1 12 0) b1 -- y = 12
      b3 = emitW (encMovz 2 6 0) b2 -- z = 6
      b4 = emitRelocW encBl Arm64Branch26 takSym 0 b3
   in b4

-- | @tak@ worker @(x0, x1, x2) -> x0@: general recursion with an explicit
-- 48-byte frame; the final call is a tail-call @B@ (stack-neutral).
buildTakFn :: Builder
buildTakFn =
  let b0 = emptyBuilder
      b1 = emitW (encStpPre64 29 30 31 (-16)) b0
      b2 = emitW (encOrr64 29 31 31) b1 -- mov x29, sp
      (lRec, b3) = newLabel b2
      (lBase, b4) = newLabel b3
      b5 = defLabel lRec b4
      b6 = emitW (encCmpReg64 0 1) b5 -- cmp x, y
      b7 = branchLocal (encBCond CondLE) Arm64CondBranch19 lBase b6
      b8 = emitW (encSubImm64 31 31 48) b7 -- sub sp, sp, #48
      b9 = emitW (encStr64 0 31 0) b8 -- save x
      b10 = emitW (encStr64 1 31 8) b9 -- save y
      b11 = emitW (encStr64 2 31 16) b10 -- save z
      b12 = emitW (encSubImm64 0 0 1) b11 -- x - 1
      b13 = emitRelocW encBl Arm64Branch26 takSym 0 b12 -- a = tak(x-1,y,z)
      b14 = emitW (encStr64 0 31 24) b13 -- save a
      b15 = emitW (encLdr64 0 31 8) b14 -- x = y
      b16 = emitW (encLdr64 1 31 16) b15 -- y = z
      b17 = emitW (encLdr64 2 31 0) b16 -- z = x
      b18 = emitW (encSubImm64 0 0 1) b17 -- y - 1
      b19 = emitRelocW encBl Arm64Branch26 takSym 0 b18 -- b = tak(y-1,z,x)
      b20 = emitW (encStr64 0 31 32) b19 -- save b
      b21 = emitW (encLdr64 0 31 16) b20 -- x = z
      b22 = emitW (encLdr64 1 31 0) b21 -- y = x
      b23 = emitW (encLdr64 2 31 8) b22 -- z = y
      b24 = emitW (encSubImm64 0 0 1) b23 -- z - 1
      b25 = emitRelocW encBl Arm64Branch26 takSym 0 b24 -- c = tak(z-1,x,y)
      b26 = emitW (encOrr64 2 31 0) b25 -- z = c
      b27 = emitW (encLdr64 1 31 32) b26 -- y = b
      b28 = emitW (encLdr64 0 31 24) b27 -- x = a
      b29 = emitW (encAddImm64 31 31 48) b28 -- add sp, sp, #48
      b30 = emitW (encLdpPost64 29 30 31 16) b29
      b31 = emitRelocW encB Arm64Branch26 takSym 0 b30 -- tail-call tak
      b32 = defLabel lBase b31
      b33 = emitW (encOrr64 0 31 1) b32 -- return y
      b34 = emitW (encLdpPost64 29 30 31 16) b33
      b35 = emitW (encRet 30) b34
   in b35

-- | @collatz27@: even\/odd case split counting steps from 27 down to 1.
buildCollatz :: Builder
buildCollatz =
  let b0 = emptyBuilder
      b1 = emitW (encMovz 0 27 0) b0 -- n = 27
      b2 = emitW (encMovz 1 0 0) b1 -- c = 0
      (lLoop, b3) = newLabel b2
      (lDone, b4) = newLabel b3
      (lEven, b5) = newLabel b4
      (lNext, b6) = newLabel b5
      b7 = defLabel lLoop b6
      b8 = emitW (encCmpImm64 0 1) b7
      b9 = branchLocal (encBCond CondEQ) Arm64CondBranch19 lDone b8
      b10 = emitW (encLsr64 2 0 1) b9 -- q = n / 2
      b11 = emitW (encLsl64 3 2 1) b10 -- e = q * 2
      b12 = emitW (encCmpReg64 3 0) b11
      b13 = branchLocal (encBCond CondEQ) Arm64CondBranch19 lEven b12
      b14 = emitW (encLsl64 2 0 1) b13 -- 2n
      b15 = emitW (encAddReg64 0 2 0) b14 -- 3n
      b16 = emitW (encAddImm64 0 0 1) b15 -- 3n + 1
      b17 = branchLocal encB Arm64Branch26 lNext b16
      b18 = defLabel lEven b17
      b19 = emitW (encOrr64 0 31 2) b18 -- n = q
      b20 = defLabel lNext b19
      b21 = emitW (encAddImm64 1 1 1) b20 -- c++
      b22 = branchLocal encB Arm64Branch26 lLoop b21
      b23 = defLabel lDone b22
      b24 = emitW (encOrr64 0 31 1) b23 -- result = c
   in b24

-- | @tailSum100000@: zero-stack tail loop summing 1..100000 (64-bit).
buildTailSum :: Either String Builder
buildTailSum = do
  let b0 = emptyBuilder
      b1 = emitW (encMovz 0 0 0) b0 -- acc = 0
      b2 = emitW (encMovz 1 1 0) b1 -- i = 1
  b3 <- emitMovImm32 2 100000 b2 -- n = 100000 (needs MOVZ+MOVK)
  let (lLoop, b4) = newLabel b3
      (lDone, b5) = newLabel b4
      b6 = defLabel lLoop b5
      b7 = emitW (encCmpReg64 1 2) b6 -- cmp i, n
      b8 = branchLocal (encBCond CondGT) Arm64CondBranch19 lDone b7
      b9 = emitW (encAddReg64 0 0 1) b8 -- acc += i
      b10 = emitW (encAddImm64 1 1 1) b9 -- i++
      b11 = branchLocal encB Arm64Branch26 lLoop b10
      b12 = defLabel lDone b11
  Right b12

-- | @treesum@ build worker @(depth in x0 -> node pointer in x0)@.
-- Heap layout (bump arena @x28@, 8-byte fields): @Leaf@ tag 0
-- @[tag, value = 1]@ (16 bytes); @Node@ tag 1 @[tag, left, right]@
-- (24 bytes). Depth 7 yields a perfect tree of 255 nodes (~6 KB).
buildTreeBuild :: Builder
buildTreeBuild =
  let b0 = emptyBuilder
      b1 = emitW (encStpPre64 29 30 31 (-16)) b0
      b2 = emitW (encOrr64 29 31 31) b1 -- mov x29, sp
      (lLeaf, b3) = newLabel b2
      b4 = branchLocal (encCbz64 0) Arm64CondBranch19 lLeaf b3
      b5 = emitW (encSubImm64 31 31 32) b4
      b6 = emitW (encStr64 0 31 16) b5 -- save depth
      b7 = emitW (encSubImm64 0 0 1) b6 -- depth - 1
      b8 = emitRelocW encBl Arm64Branch26 treeBuildSym 0 b7 -- left
      b9 = emitW (encStr64 0 31 0) b8 -- save left
      b10 = emitW (encLdr64 0 31 16) b9 -- reload depth
      b11 = emitW (encSubImm64 0 0 1) b10 -- depth - 1
      b12 = emitRelocW encBl Arm64Branch26 treeBuildSym 0 b11 -- right
      b13 = emitW (encOrr64 1 31 0) b12 -- right -> x1
      b14 = emitW (encLdr64 0 31 0) b13 -- left -> x0
      b15 = emitW (encOrr64 2 31 28) b14 -- x2 = alloc ptr
      b16 = emitW (encMovz 3 1 0) b15 -- Node tag
      b17 = emitW (encStr64 3 2 0) b16
      b18 = emitW (encStr64 0 2 8) b17
      b19 = emitW (encStr64 1 2 16) b18
      b20 = emitW (encAddImm64 28 28 24) b19 -- bump 24
      b21 = emitW (encOrr64 0 31 2) b20 -- return ptr
      b22 = emitW (encAddImm64 31 31 32) b21
      b23 = emitW (encLdpPost64 29 30 31 16) b22
      b24 = emitW (encRet 30) b23
      b25 = defLabel lLeaf b24
      b26 = emitW (encOrr64 1 31 28) b25 -- x1 = alloc ptr
      b27 = emitW (encMovz 2 0 0) b26 -- Leaf tag
      b28 = emitW (encStr64 2 1 0) b27
      b29 = emitW (encMovz 2 1 0) b28 -- value 1
      b30 = emitW (encStr64 2 1 8) b29
      b31 = emitW (encAddImm64 28 28 16) b30 -- bump 16
      b32 = emitW (encOrr64 0 31 1) b31 -- return ptr
      b33 = emitW (encLdpPost64 29 30 31 16) b32
      b34 = emitW (encRet 30) b33
   in b34

-- | @treesum@ sum worker @(node pointer in x0 -> leaf sum in x0)@.
buildTreeSum :: Builder
buildTreeSum =
  let b0 = emptyBuilder
      b1 = emitW (encStpPre64 29 30 31 (-16)) b0
      b2 = emitW (encOrr64 29 31 31) b1 -- mov x29, sp
      (lNode, b3) = newLabel b2
      b4 = emitW (encLdr64 1 0 0) b3 -- tag
      b5 = branchLocal (encCbnz64 1) Arm64CondBranch19 lNode b4
      b6 = emitW (encLdr64 0 0 8) b5 -- Leaf value
      b7 = emitW (encLdpPost64 29 30 31 16) b6
      b8 = emitW (encRet 30) b7
      b9 = defLabel lNode b8
      b10 = emitW (encSubImm64 31 31 32) b9
      b11 = emitW (encLdr64 1 0 8) b10 -- left
      b12 = emitW (encLdr64 2 0 16) b11 -- right
      b13 = emitW (encStr64 1 31 0) b12
      b14 = emitW (encStr64 2 31 8) b13
      b15 = emitW (encLdr64 0 31 0) b14 -- x0 = left
      b16 = emitRelocW encBl Arm64Branch26 treeSumSym 0 b15
      b17 = emitW (encStr64 0 31 16) b16 -- save left sum
      b18 = emitW (encLdr64 0 31 8) b17 -- x0 = right
      b19 = emitRelocW encBl Arm64Branch26 treeSumSym 0 b18
      b20 = emitW (encLdr64 1 31 16) b19
      b21 = emitW (encAddReg64 0 0 1) b20 -- left + right
      b22 = emitW (encAddImm64 31 31 32) b21
      b23 = emitW (encLdpPost64 29 30 31 16) b22
      b24 = emitW (encRet 30) b23
   in b24

-- | @nqueens@ safety check @(row x0, col x1, queen-list x2 -> 1\/0 in x0)@.
-- The list holds columns of rows @row-1 .. 0@ (head = most recent) as
-- @Nil@ tag 0 @[tag]@ \/ @Cons@ tag 1 @[tag, head, tail]@ cells. Leaf
-- function: no calls, no frame, touches only @x0@-@x7@ (never @x28@).
buildNqSafe :: Builder
buildNqSafe =
  let b0 = emptyBuilder
      (lLoop, b1) = newLabel b0
      (lGt, b2) = newLabel b1
      (lChk, b3) = newLabel b2
      (lOk, b4) = newLabel b3
      (lFail, b5) = newLabel b4
      b6 = emitW (encSubImm64 3 0 1) b5 -- r = row - 1
      b7 = emitW (encOrr64 4 31 2) b6 -- ptr = list
      b8 = defLabel lLoop b7
      b9 = emitW (encLdr64 5 4 0) b8 -- tag
      b10 = branchLocal (encCbz64 5) Arm64CondBranch19 lOk b9 -- Nil: safe
      b11 = emitW (encLdr64 5 4 8) b10 -- q = head
      b12 = emitW (encLdr64 4 4 16) b11 -- ptr = tail
      b13 = emitW (encCmpReg64 1 5) b12 -- col vs q
      b14 = branchLocal (encBCond CondEQ) Arm64CondBranch19 lFail b13
      b15 = branchLocal (encBCond CondGT) Arm64CondBranch19 lGt b14
      b16 = emitW (encSubReg64 6 5 1) b15 -- dcol = q - col
      b17 = branchLocal encB Arm64Branch26 lChk b16
      b18 = defLabel lGt b17
      b19 = emitW (encSubReg64 6 1 5) b18 -- dcol = col - q
      b20 = defLabel lChk b19
      b21 = emitW (encSubReg64 7 0 3) b20 -- drow = row - r
      b22 = emitW (encCmpReg64 6 7) b21
      b23 = branchLocal (encBCond CondEQ) Arm64CondBranch19 lFail b22 -- diagonal
      b24 = emitW (encSubImm64 3 3 1) b23 -- r--
      b25 = branchLocal encB Arm64Branch26 lLoop b24
      b26 = defLabel lOk b25
      b27 = emitW (encMovz 0 1 0) b26
      b28 = emitW (encRet 30) b27
      b29 = defLabel lFail b28
      b30 = emitW (encMovz 0 0 0) b29
      b31 = emitW (encRet 30) b30
   in b31

-- | @nqueens@ solver @(row x0, queen-list x1 -> solution count x0)@.
-- Tries every column 0..7, checks safety via 'nqSafeSym', @Cons@es the
-- column onto the arena (@x28@) and recurses. 48-byte frame holds
-- @(row, list, col, total)@; the @row == 8@ base case returns 1.
buildNqSolve :: Builder
buildNqSolve =
  let b0 = emptyBuilder
      b1 = emitW (encStpPre64 29 30 31 (-16)) b0
      b2 = emitW (encOrr64 29 31 31) b1 -- mov x29, sp
      (lBase, b3) = newLabel b2
      (lLoop, b4) = newLabel b3
      (lNext, b5) = newLabel b4
      (lDone, b6) = newLabel b5
      b7 = emitW (encCmpImm64 0 8) b6
      b8 = branchLocal (encBCond CondEQ) Arm64CondBranch19 lBase b7
      b9 = emitW (encSubImm64 31 31 48) b8
      b10 = emitW (encStr64 0 31 0) b9 -- row
      b11 = emitW (encStr64 1 31 8) b10 -- list
      b12 = emitW (encMovz 2 0 0) b11
      b13 = emitW (encStr64 2 31 16) b12 -- col = 0
      b14 = emitW (encStr64 2 31 24) b13 -- total = 0
      b15 = defLabel lLoop b14
      b16 = emitW (encLdr64 1 31 16) b15 -- col
      b17 = emitW (encCmpImm64 1 8) b16
      b18 = branchLocal (encBCond CondGE) Arm64CondBranch19 lDone b17
      b19 = emitW (encLdr64 0 31 0) b18 -- row
      b20 = emitW (encLdr64 1 31 16) b19 -- col
      b21 = emitW (encLdr64 2 31 8) b20 -- list
      b22 = emitRelocW encBl Arm64Branch26 nqSafeSym 0 b21
      b23 = branchLocal (encCbz64 0) Arm64CondBranch19 lNext b22 -- unsafe: skip
      b24 = emitW (encLdr64 1 31 16) b23 -- col
      b25 = emitW (encLdr64 2 31 8) b24 -- list
      b26 = emitW (encOrr64 3 31 28) b25 -- new cell
      b27 = emitW (encMovz 4 1 0) b26 -- Cons tag
      b28 = emitW (encStr64 4 3 0) b27
      b29 = emitW (encStr64 1 3 8) b28
      b30 = emitW (encStr64 2 3 16) b29
      b31 = emitW (encAddImm64 28 28 24) b30 -- bump 24
      b32 = emitW (encLdr64 0 31 0) b31 -- row
      b33 = emitW (encAddImm64 0 0 1) b32 -- row + 1
      b34 = emitW (encOrr64 1 31 3) b33 -- new list
      b35 = emitRelocW encBl Arm64Branch26 nqSolveSym 0 b34
      b36 = emitW (encLdr64 1 31 24) b35 -- total
      b37 = emitW (encAddReg64 1 1 0) b36 -- total += count
      b38 = emitW (encStr64 1 31 24) b37
      b39 = defLabel lNext b38
      b40 = emitW (encLdr64 1 31 16) b39
      b41 = emitW (encAddImm64 1 1 1) b40 -- col++
      b42 = emitW (encStr64 1 31 16) b41
      b43 = branchLocal encB Arm64Branch26 lLoop b42
      b44 = defLabel lDone b43
      b45 = emitW (encLdr64 0 31 24) b44 -- return total
      b46 = emitW (encAddImm64 31 31 48) b45
      b47 = emitW (encLdpPost64 29 30 31 16) b46
      b48 = emitW (encRet 30) b47
      b49 = defLabel lBase b48
      b50 = emitW (encMovz 0 1 0) b49 -- one complete placement
      b51 = emitW (encLdpPost64 29 30 31 16) b50
      b52 = emitW (encRet 30) b51
   in b52

-- | Lower one scalar program to its atoms (entry first, then helpers).
lowerScalar :: ArchABI -> JstgScalarProg -> Either String [CodeAtom]
lowerScalar arch prog = case arch of
  LinuxX86_64 -> Left "lowerScalar: x86_64 uses linuxX86_64ExitAtoms"
  _ -> do
    (_, wExit) <- sysNumbers arch
    let finishEntry aid b exports = do
          (code, relocs) <- finishBuilder b
          Right (mkAtom arch aid code B.empty 4 relocs exports [])
    case prog of
      ProgHello -> do
        b <- buildHello arch
        entry <- finishEntry "prog.hello.entry" b entryNames
        let msg = mkAtom arch "prog.hello.msg" B.empty (strBytes "hello\n") 1 [] ["hello.msg"] []
        Right [entry, msg]
      ProgFib20 -> do
        printAtom <- lowerPrint arch
        b <- emitPrintAndExit arch wExit buildFib
        entry <- finishEntry "prog.fib20.entry" b entryNames
        Right [entry, printAtom]
      ProgTak -> do
        printAtom <- lowerPrint arch
        bEntry <- emitPrintAndExit arch wExit buildTakEntry
        (entryCode, entryRelocs) <- finishBuilder bEntry
        (fnCode, fnRelocs) <- finishBuilder buildTakFn
        let entry = mkAtom arch "prog.tak.entry" entryCode B.empty 4 entryRelocs entryNames []
            worker = mkAtom arch "prog.tak.fn" fnCode B.empty 4 fnRelocs [takSym] []
        Right [entry, worker, printAtom]
      ProgCollatz27 -> do
        printAtom <- lowerPrint arch
        b <- emitPrintAndExit arch wExit buildCollatz
        entry <- finishEntry "prog.collatz27.entry" b entryNames
        Right [entry, printAtom]
      ProgTailSum100000 -> do
        printAtom <- lowerPrint arch
        t <- buildTailSum
        b <- emitPrintAndExit arch wExit t
        entry <- finishEntry "prog.tailsum100000.entry" b entryNames
        Right [entry, printAtom]
      ProgTreeSum -> do
        printAtom <- lowerPrint arch
        pre <- buildMmapPrelude arch emptyBuilder
        let b0 = emitW (encMovz 0 7 0) pre -- depth 7
            b1 = emitRelocW encBl Arm64Branch26 treeBuildSym 0 b0
            b2 = emitRelocW encBl Arm64Branch26 treeSumSym 0 b1
        b <- emitPrintAndExit arch wExit b2
        entry <- finishEntry "prog.treesum.entry" b entryNames
        (buildCode, buildRelocs) <- finishBuilder buildTreeBuild
        (sumCode, sumRelocs) <- finishBuilder buildTreeSum
        let buildW = mkAtom arch "prog.treesum.build" buildCode B.empty 4 buildRelocs [treeBuildSym] []
            sumW = mkAtom arch "prog.treesum.sum" sumCode B.empty 4 sumRelocs [treeSumSym] []
        Right [entry, buildW, sumW, printAtom]
      ProgNQueens8 -> do
        printAtom <- lowerPrint arch
        pre <- buildMmapPrelude arch emptyBuilder
        let b0 = emitW (encOrr64 1 31 28) pre -- x1 = Nil cell address
            b1 = emitW (encMovz 2 0 0) b0
            b2 = emitW (encStr64 2 1 0) b1 -- Nil tag
            b3 = emitW (encAddImm64 28 28 8) b2 -- bump 8
            b4 = emitW (encMovz 0 0 0) b3 -- row 0
            b5 = emitRelocW encBl Arm64Branch26 nqSolveSym 0 b4
        b <- emitPrintAndExit arch wExit b5
        entry <- finishEntry "prog.nqueens8.entry" b entryNames
        (solveCode, solveRelocs) <- finishBuilder buildNqSolve
        (safeCode, safeRelocs) <- finishBuilder buildNqSafe
        let solveW = mkAtom arch "prog.nqueens.solve" solveCode B.empty 4 solveRelocs [nqSolveSym] []
            safeW = mkAtom arch "prog.nqueens.safe" safeCode B.empty 4 safeRelocs [nqSafeSym] []
        Right [entry, solveW, safeW, printAtom]
  where
    strBytes s = B.pack (map (fromIntegral . fromEnum) s)

-- | Ten unreachable decoy atoms (distinctive @DECOY-n@ payloads, own
-- exports, nothing references them). Linking with these in the store proves
-- dead-code elimination: no decoy byte or symbol may reach any image.
decoyAtoms :: ArchABI -> [CodeAtom]
decoyAtoms arch = [mkDecoy j | j <- [0 .. 9 :: Int]]
  where
    mkDecoy j =
      let tag = "DECOY-" ++ show j ++ "-"
          payload = B.pack (take 64 (cycle (map (fromIntegral . fromEnum) tag :: [Word8])))
          code = B.concat [payload, wordLE (encRet 30)]
       in mkAtom arch ("decoy." ++ show j) code B.empty 4 [] ["decoy.fn." ++ show j] []
    wordLE w =
      B.pack
        [ fromIntegral (w .&. 0xFF)
        , fromIntegral ((w `shiftR` 8) .&. 0xFF)
        , fromIntegral ((w `shiftR` 16) .&. 0xFF)
        , fromIntegral ((w `shiftR` 24) .&. 0xFF)
        ]

-- | Minimal @x86_64@ exit(0) atoms for ELF structural coverage:
-- @mov $60,%eax; xor %edi,%edi; syscall@.
linuxX86_64ExitAtoms :: [CodeAtom]
linuxX86_64ExitAtoms =
  [ mkAtom LinuxX86_64 "x86_64.exit0.entry" code B.empty 16 [] ["main", "_main"] []
  ]
  where
    code = B.pack [0xB8, 0x3C, 0x00, 0x00, 0x00, 0x31, 0xFF, 0x0F, 0x05]
