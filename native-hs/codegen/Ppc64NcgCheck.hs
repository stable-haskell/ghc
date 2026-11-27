-- SPDX-License-Identifier: Apache-2.0
-- | Slices 1--3 check suite: @ppc64le@ NCG encoder, little-endian ELF64
-- relocatable writer (Slice 1 six-section plus Slice 3 Full seven-section
-- with @.eh_frame@), differential simulator oracle, canonical kernels.
--
-- Groups:
--
-- * @gEncode@: byte-exact encoder goldens (every word below follows the
--   Power ISA 3.0 field layout; @BLR@\/@MFLR@\/@MTLR@\/@ADDI@ and
--   @FADD@\/@FSUB@\/@FMUL@\/@FDIV %f0,%f0,%f0@ anchor the layout against
--   fixed famous encodings; the length table mirrors @instrLen@ through
--   an independent literal);
-- * @gMatConst@: positive materialisation battery, executed on the
--   oracle against expected values;
-- * @gNeg@: refusal tests (invalid registers, out-of-range
--   immediates\/displacements\/fields, unresolved symbols, misaligned and
--   out-of-range relocations, misaligned bases, corrupt ELF objects,
--   unknown opcodes\/XOs, @FCTIDZ@ domain errors, fuel exhaustion,
--   division by zero);
-- * @gKernels@: differential kernel runs (@fib@, @gcd@, @fact@, @sum@,
--   nested ELFv2 calls, arithmetic, bitwise, shifts, @LD@\/@STD@) and
--   @TOC16@ relocation math;
-- * @gFp@: differential IEEE-754 kernel runs (@FADD@\/@FSUB@\/@FMUL@\/@FDIV@
--   including @Inf@\/@NaN@, @FCMPU@ select, @FCFID@\/@FCTIDZ@ conversion,
--   @LFD@\/@STFD@ memory traffic);
-- * @gAbi@: ELFv2 multi-argument calls (@%r3@..@%r10@ plus spills above
--   the 32-byte save area, @%f1@..@%f13@ plus a spilled double) and the
--   tail-call @B@ after a frame tear-down (result, restored @%r1@);
-- * @gElf@: writer\/verifier round trip plus header pins;
-- * @gReloc3@: Slice 3 positive relocation checks: real @TOC16@
--   @ADDIS@\/@LD@ template goldens, the @tocPair@ shape, TOC slot
--   end-to-end execution against a preloaded data image (result, @%r2@
--   preservation, slot value), and an external PLT call linked across two
--   separately assembled objects (result, restored @%r1@);
-- * @gEhFrame@: Slice 3 @.eh_frame@\/CFI checks: CIE\/FDE byte pins,
--   directive pins, verifier acceptance and fail-closed refusal of
--   truncated, corrupt, misaligned, out-of-range and trailing-garbage
--   unwind records;
-- * @gElfFull@: Slice 3 Full object round trip (functions, absolute TOC
--   slot, @UNDEF@ PLT external, exact relocations, @.eh_frame@ coverage),
--   header pins, determinism, and emission refusals;
-- * @gNeg3@: Slice 3 negative fail-closed checks: out-of-range branch
--   offsets, unaligned relocation targets, unknown register classes and
--   corrupt Full objects;
-- * @gRegression@: pinned whole-kernel bytes and image bytes that must
--   never change without a deliberate golden update;
-- * @gRegression3@: Slice 3 regression pins (TOC bytes and execution,
--   PLT execution, @.eh_frame@ head, Full image head).
module Main (main) where

import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.Int (Int64)
import qualified Data.Map.Strict as Map
import Data.Word (Word8, Word16, Word32, Word64)
import qualified Data.ByteString as B
import GHC.Float (castDoubleToWord64, castWord64ToDouble)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import Ppc64BinaryEncode
import Ppc64Elf64Writer
import Ppc64SimOracle

-- | One named check.
type Check = (String, Bool)

-- | Code base and stack/data addresses for the differential runs.
codeBase, stackPtr, dataAddr :: Word64
codeBase = 0x10000
stackPtr = 0x8000
dataAddr = 0x9000

-- | Assemble @is@ at 'codeBase' and run @label@ with @regs@.
runEntry :: [PpcInstr] -> String -> [(Int, Word64)] -> Either String Cpu
runEntry is label regs = do
  prog <- loadProc codeBase is
  entry <- maybe (Left "ppc64-check: no entry") Right (entryAddr prog label)
  runProc prog entry regs stackPtr 2000000

-- | Run @label@ and return @%r3@.
runR3 :: [PpcInstr] -> String -> [(Int, Word64)] -> Either String Word64
runR3 is label regs = fmap (`readReg` 3) (runEntry is label regs)

-- | Assemble @is@ at 'codeBase' and run @label@ with general and
-- floating-point register files.
runEntryF :: [PpcInstr] -> String -> [(Int, Word64)] -> [(Int, Word64)]
  -> Either String Cpu
runEntryF is label regs fregs = do
  prog <- loadProc codeBase is
  entry <- maybe (Left "ppc64-check: no entry") Right (entryAddr prog label)
  runProcF prog entry regs fregs stackPtr 2000000

-- | Run @label@ and return @%r3@ with a float register file.
runR3F :: [PpcInstr] -> String -> [(Int, Word64)] -> [(Int, Word64)]
  -> Either String Word64
runR3F is label regs fregs = fmap (`readReg` 3) (runEntryF is label regs fregs)

-- | Run @label@ and return the raw double bits in @%f1@.
runF1 :: [PpcInstr] -> String -> [(Int, Word64)] -> [(Int, Word64)]
  -> Either String Word64
runF1 is label regs fregs = fmap (`readFReg` 1) (runEntryF is label regs fregs)

-- | Double\/bits coercions for the expected-value side.
d2w :: Double -> Word64
d2w = castDoubleToWord64

w2d :: Word64 -> Double
w2d = castWord64ToDouble

-- | Raw code bytes of an assembled image, in address order.
progBytes :: Prog -> [Word8]
progBytes prog =
  [b | (_, b) <- Map.toAscList (progCode prog)]

-- ---------------------------------------------------------------------------
-- Haskell reference models (the differential side of each kernel check).
-- ---------------------------------------------------------------------------

hsFib :: Word64 -> Word64
hsFib 0 = 0
hsFib 1 = 1
hsFib n = hsFib (n - 1) + hsFib (n - 2)

hsFact :: Word64 -> Word64
hsFact n = product [1 .. n]

hsSum :: Word64 -> Word64
hsSum n = n * (n + 1) `div` 2

hsArith :: Word64 -> Word64 -> Word64 -> Word64 -> Word64
hsArith a b c d = (a + b) * (c - d)

hsBitops :: Word64 -> Word64 -> Word64 -> Word64
hsBitops a b c = (a .&. b) .|. (a `xorW` c)
  where
    xorW :: Word64 -> Word64 -> Word64
    xorW x y = (x .&. complementW y) .|. (complementW x .&. y)
    complementW :: Word64 -> Word64
    complementW z = maxBound - z

-- ---------------------------------------------------------------------------
-- Canonical kernels (Slice 1 instruction sequences, ELFv2 conventions:
-- args in %r3.., result in %r3, %r1 is SP, %r2 TOC untouched, frames of
-- 32 bytes, LR saved at 16(%r1)).
-- ---------------------------------------------------------------------------

-- | @fib(n)@: recursive, @%r3@ in\/out.
fibKernel :: [PpcInstr]
fibKernel =
  [ PLabel "fib"
  , PLI r5 1
  , PCMPD 0 r3 r5
  , PBC 12 2 "fib_base"
  , PBC 12 0 "fib_base"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  , PSTD r3 24 r1
  , PADDI r3 r3 (-1)
  , PBL "fib"
  , PSTD r3 8 r1
  , PLD r3 24 r1
  , PADDI r3 r3 (-2)
  , PBL "fib"
  , PLD r4 8 r1
  , PADD r3 r3 r4
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PBLR
  , PLabel "fib_base"
  , PBLR
  ]

-- | @gcd(a,b)@: subtractive Euclid, @%r3\/%r4@ in, @%r3@ out.
gcdKernel :: [PpcInstr]
gcdKernel =
  [ PLabel "gcd"
  , PLI r5 0
  , PCMPD 0 r4 r5
  , PBC 12 2 "gcd_done"
  , PLabel "gcd_loop"
  , PCMPD 0 r3 r4
  , PBC 12 2 "gcd_done"
  , PBC 12 0 "gcd_alt"
  , PSUBF r3 r4 r3
  , PB "gcd_loop"
  , PLabel "gcd_alt"
  , PSUBF r4 r3 r4
  , PB "gcd_loop"
  , PLabel "gcd_done"
  , PBLR
  ]

-- | @fact(n)@: iterative, @%r3@ in\/out.
factKernel :: [PpcInstr]
factKernel =
  [ PLabel "fact"
  , PLI r5 1
  , PLI r6 0
  , PLabel "fact_loop"
  , PCMPD 0 r3 r6
  , PBC 12 2 "fact_done"
  , PMULLD r5 r5 r3
  , PADDI r3 r3 (-1)
  , PB "fact_loop"
  , PLabel "fact_done"
  , POR r3 r5 r5
  , PBLR
  ]

-- | @sum(n)@: @1+..+n@ loop, @%r3@ in\/out.
sumKernel :: [PpcInstr]
sumKernel =
  [ PLabel "sum"
  , PLI r4 0
  , PLI r5 0
  , PLabel "sum_loop"
  , PCMPD 0 r3 r5
  , PBC 12 2 "sum_done"
  , PADD r4 r4 r3
  , PADDI r3 r3 (-1)
  , PB "sum_loop"
  , PLabel "sum_done"
  , POR r3 r4 r4
  , PBLR
  ]

-- | Nested ELFv2 call: @main@ frames around a @BL@ to leaf @add2@.
mainKernel, add2Kernel :: [PpcInstr]
mainKernel =
  [ PLabel "main"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  , PLI r3 40
  , PLI r4 2
  , PBL "add2"
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PBLR
  ]

add2Kernel =
  [ PLabel "add2"
  , PADD r3 r3 r4
  , PBLR
  ]

-- | @arith(a,b,c,d) = (a+b)*(c-d)@, @%r3..%r6@ in, @%r3@ out.
arithKernel :: [PpcInstr]
arithKernel =
  [ PLabel "arith"
  , PADD r7 r3 r4
  , PSUBF r8 r6 r5
  , PMULLD r3 r7 r8
  , PBLR
  ]

-- | @bitops(a,b,c) = (a&b)|(a^c)@, @%r3..%r5@ in, @%r3@ out.
bitopsKernel :: [PpcInstr]
bitopsKernel =
  [ PLabel "bitops"
  , PAND r6 r3 r4
  , PXOR r7 r3 r5
  , POR r3 r6 r7
  , PBLR
  ]

-- | Shift kernels: operate @%r3@ by the amount in @%r4@.
shlKernel, shrKernel, sarKernel :: [PpcInstr]
shlKernel = [PLabel "shl", PSLD r3 r3 r4, PBLR]

shrKernel = [PLabel "shr", PSRD r3 r3 r4, PBLR]

sarKernel = [PLabel "sar", PSRAD r3 r3 r4, PBLR]

-- | @divk(num,den) = num\/den@ (truncated), @%r4\/%r5@ in, @%r3@ out.
divKernel :: [PpcInstr]
divKernel =
  [ PLabel "divk"
  , PDIVD r3 r4 r5
  , PBLR
  ]

-- | @LD@\/@STD@ round trip through @dataAddr@: store, reload, re-store
-- at @+8@, reload into @%r3@.
memKernel :: [PpcInstr]
memKernel =
  [PLabel "mem"] ++ matConst r5 dataAddr ++
  [ PSTD r3 0 r5
  , PLD r4 0 r5
  , PSTD r4 8 r5
  , PLD r3 8 r5
  , PBLR
  ]

-- ---------------------------------------------------------------------------
-- Slice 2 kernels: IEEE-754 doubles, tail calls, multi-argument spills.
-- ---------------------------------------------------------------------------

-- | @fpadd@: @%f1 <- %f1+%f2@.
fpAddKernel :: [PpcInstr]
fpAddKernel = [PLabel "fpadd", PFADD f1 f1 f2, PBLR]

-- | @fpsub@: @%f1 <- %f1-%f2@.
fpSubKernel :: [PpcInstr]
fpSubKernel = [PLabel "fpsub", PFSUB f1 f1 f2, PBLR]

-- | @fparith(a,b,c,d) = (a+b)*(c-d)@ over @%f1@..@%f4@, result in @%f1@.
fpArithKernel :: [PpcInstr]
fpArithKernel =
  [ PLabel "fparith"
  , PFADD f5 f1 f2
  , PFSUB f6 f3 f4
  , PFMUL f1 f5 f6
  , PBLR
  ]

-- | @fpdiv@: @%f1 <- %f1\/%f2@.
fpDivKernel :: [PpcInstr]
fpDivKernel = [PLabel "fpdiv", PFDIV f1 f1 f2, PBLR]

-- | @fpmemd(x) = 2*x@ through @dataAddr@: @STFD@, @LFD@ into @%f2@,
-- then @FADD@. Exercises double memory traffic end to end.
fpMemDoubleKernel :: [PpcInstr]
fpMemDoubleKernel =
  [PLabel "fpmemd"] ++ matConst r5 dataAddr ++
  [ PSTFD f1 0 r5
  , PLFD f2 0 r5
  , PFADD f1 f1 f2
  , PBLR
  ]

-- | @fpcmp@: @FCMPU@ on @%f1@\/@%f2@ selecting @1\/0\/-1@ into @%r3@
-- (greater\/equal\/less-or-unordered).
fpCmpKernel :: [PpcInstr]
fpCmpKernel =
  [ PLabel "fpcmp"
  , PFCMPU 0 f1 f2
  , PLI r3 1
  , PBC 12 1 "fcmp_done"
  , PLI r3 0
  , PBC 12 2 "fcmp_done"
  , PLI r3 (-1)
  , PLabel "fcmp_done"
  , PBLR
  ]

-- | @fpcvt(n)@: @int64@ in @%r3@ round-trips through @FCFID@\/@FCTIDZ@
-- (spilling through a framed 8-byte slot at @8(%r1)@).
fpCvtKernel :: [PpcInstr]
fpCvtKernel =
  [ PLabel "fpcvt"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  , PSTD r3 8 r1
  , PLFD f1 8 r1
  , PFCFID f2 f1
  , PFCTIDZ f3 f2
  , PSTFD f3 8 r1
  , PLD r3 8 r1
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PBLR
  ]

-- | Single @FCTIDZ %f1,%f1@ for domain probing (@NaN@\/@Inf@\/range).
fctidzKernel :: [PpcInstr]
fctidzKernel = [PLabel "fctidz", PFCTIDZ f1 f1, PBLR]

-- | Single @FCFID %f1,%f1@ for conversion probing.
fcfidKernel :: [PpcInstr]
fcfidKernel = [PLabel "fcfid", PFCFID f1 f1, PBLR]

-- | Tail-call pair: @tailEntry@ tears its 32-byte frame down and falls
-- into a link-less @B@ to @tailTarget@, keeping the caller's @LR@.
tailCallerKernel, tailTargetKernel :: [PpcInstr]
tailCallerKernel =
  [ PLabel "tailEntry"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  , PLI r3 40
  , PLI r4 2
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PB "tailTarget"
  ]

tailTargetKernel =
  [ PLabel "tailTarget"
  , PADD r3 r3 r4
  , PBLR
  ]

-- | Ten doubleword arguments: @%r3@..@%r10@ plus two words the caller
-- spills at @32(%r1)@\/@40(%r1)@ above its 32-byte save area. The leaf
-- callee shares the caller's @%r1@ and sums all ten into @%r3@.
manyCallerKernel, manyKernel :: [PpcInstr]
manyCallerKernel =
  [ PLabel "manyCaller"
  , PMFLR r0
  , PADDI r1 r1 (-64)
  , PSTD r0 16 r1
  , PLI r3 1
  , PLI r4 2
  , PLI r5 3
  , PLI r6 4
  , PLI r7 5
  , PLI r8 6
  , PLI r9 7
  , PLI r10 8
  , PLI r11 9
  , PSTD r11 32 r1
  , PLI r11 10
  , PSTD r11 40 r1
  , PBL "many"
  , PLD r0 16 r1
  , PADDI r1 r1 64
  , PMTLR r0
  , PBLR
  ]

manyKernel =
  [ PLabel "many"
  , PADD r3 r3 r4
  , PADD r3 r3 r5
  , PADD r3 r3 r6
  , PADD r3 r3 r7
  , PADD r3 r3 r8
  , PADD r3 r3 r9
  , PADD r3 r3 r10
  , PLD r11 32 r1
  , PADD r3 r3 r11
  , PLD r11 40 r1
  , PADD r3 r3 r11
  , PBLR
  ]

-- | Materialise one double (given as raw bits) into @fr@ via the
-- 56-byte scratch slot of a 64-byte caller frame.
putDouble :: FReg -> Word64 -> [PpcInstr]
putDouble fr bits = matConst r11 bits ++ [PSTD r11 56 r1, PLFD fr 56 r1]

-- | Six double arguments (@0.5, 1, 1.5, 2, 2.5@ in @%f1@..@%f5@ plus
-- @3.0@ spilled at @32(%r1)@); the leaf sums them into @%f1@ (@10.5@).
fpManyCallerKernel, fpManyKernel :: [PpcInstr]
fpManyCallerKernel =
  [ PLabel "fpManyCaller"
  , PMFLR r0
  , PADDI r1 r1 (-64)
  , PSTD r0 16 r1
  ] ++ putDouble f1 0x3FE0000000000000
    ++ putDouble f2 0x3FF0000000000000
    ++ putDouble f3 0x3FF8000000000000
    ++ putDouble f4 0x4000000000000000
    ++ putDouble f5 0x4004000000000000
    ++ matConst r11 0x4008000000000000
    ++ [ PSTD r11 32 r1
       , PBL "fpMany"
       , PLD r0 16 r1
       , PADDI r1 r1 64
       , PMTLR r0
       , PBLR
       ]

fpManyKernel =
  [ PLabel "fpMany"
  , PLFD f6 32 r1
  , PFADD f1 f1 f2
  , PFADD f1 f1 f3
  , PFADD f1 f1 f4
  , PFADD f1 f1 f5
  , PFADD f1 f1 f6
  , PBLR
  ]

-- ---------------------------------------------------------------------------
-- Slice 3 kernels: TOC slot reads and external PLT calls.
-- ---------------------------------------------------------------------------

-- | TOC base, slot address and datum address for the Slice 3 link runs.
-- The slot (@slotAddr@) holds @datumAddr@; the datum holds @42@. The
-- delta @slotAddr - tocBase = 0x100@ keeps @HA = 0@ and @LO = 0x100@.
tocBase, slotAddr, datumAddr :: Word64
tocBase = 0x20000
slotAddr = 0x20100
datumAddr = 0x30000

-- | Second code base for the separately assembled PLT helper object.
baseH, baseM :: Word64
baseH = 0x30000
baseM = 0x10000

-- | @tget@: read the TOC slot through @%r2@
-- (See Note [PowerPC64 TOC access sequence]) and load the datum into @%r3@.
tocKernel :: [PpcInstr]
tocKernel =
  [PLabel "tget"] ++ tocPair r5 "mydata" ++
  [ PLD r3 0 r5
  , PBLR
  ]

-- | Framed caller of the external @helper@
-- (a PLT call; See Note [PowerPC64 PLT calls are REL24 to UNDEF]).
extCallerKernel :: [PpcInstr]
extCallerKernel =
  [ PLabel "caller"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  , PLI r3 40
  , PLI r4 2
  , PBL "helper"
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PBLR
  ]

-- | Separately assembled PLT target: @%r3 <- %r3+%r4@.
helperKernel :: [PpcInstr]
helperKernel =
  [ PLabel "helper"
  , PADD r3 r3 r4
  , PBLR
  ]

-- | Run @tget@ with @%r2 = tocBase@ and a preloaded TOC data image.
runTocCpu :: Either String Cpu
runTocCpu = do
  prog <- loadProcFull codeBase tocBase [("mydata", slotAddr)] tocKernel
  entry <- maybe (Left "ppc64-check: no tget entry") Right
    (entryAddr prog "tget")
  runProcFMem prog entry [(2, tocBase)] []
    [(slotAddr, datumAddr), (datumAddr, 42)] stackPtr 2000000

-- | Link @extCallerKernel@ against a separately assembled @helper@
-- object and run the cross-object PLT call.
runExtCpu :: Either String Cpu
runExtCpu = do
  progH <- loadProc baseH helperKernel
  addrH <- maybe (Left "ppc64-check: no helper entry") Right
    (entryAddr progH "helper")
  progM <- loadProcFull baseM tocBase [("helper", addrH)] extCallerKernel
  entry <- maybe (Left "ppc64-check: no caller entry") Right
    (entryAddr progM "caller")
  let merged = Prog (Map.union (progCode progM) (progCode progH))
        (Map.union (progSyms progM) (progSyms progH))
  runProc merged entry [(3, 40), (4, 2)] stackPtr 2000000

-- ---------------------------------------------------------------------------
-- Encoder goldens.
-- ---------------------------------------------------------------------------

-- | Encode a label-free instruction to raw bytes.
encB :: PpcInstr -> Maybe [Word8]
encB i = case encodeInstr i of
  Just (Just (PWord bs)) -> Just bs
  _ -> Nothing

-- | Encode a relocation-carrying instruction to its kind, symbol and
-- 32-bit template word (explicit cases: no silent catch-all).
encR :: PpcInstr -> Maybe (PRelocKind, String, Word32)
encR i = case encodeInstr i of
  Just (Just (PReloc kind sym tmpl)) -> Just (kind, sym, tmpl)
  Just (Just (PWord _)) -> Nothing
  Just Nothing -> Nothing
  Nothing -> Nothing

gEncode :: [Check]
gEncode =
  [ ("add", encB (PADD r3 r3 r4) == Just [0x14, 0x22, 0x63, 0x7C])
  , ("subf", encB (PSUBF r3 r4 r5) == Just [0x50, 0x28, 0x64, 0x7C])
  , ("mulld", encB (PMULLD r3 r4 r5) == Just [0xD2, 0x29, 0x64, 0x7C])
  , ("divd", encB (PDIVD r3 r4 r5) == Just [0xD2, 0x2B, 0x64, 0x7C])
  , ("and", encB (PAND r3 r4 r5) == Just [0x38, 0x28, 0x64, 0x7C])
  , ("or", encB (POR r3 r4 r5) == Just [0x78, 0x2B, 0x64, 0x7C])
  , ("xor", encB (PXOR r3 r4 r5) == Just [0x78, 0x2A, 0x64, 0x7C])
  , ("sld", encB (PSLD r3 r4 r5) == Just [0x36, 0x28, 0x64, 0x7C])
  , ("srd", encB (PSRD r3 r4 r5) == Just [0x36, 0x2C, 0x64, 0x7C])
  , ("srad", encB (PSRAD r3 r4 r5) == Just [0x34, 0x2E, 0x64, 0x7C])
  , ("addi", encB (PADDI r3 r3 1) == Just [0x01, 0x00, 0x63, 0x38])
  , ("li-neg", encB (PLI r3 (-1)) == Just [0xFF, 0xFF, 0x60, 0x38])
  , ("lis", encB (PADDIS r3 r0 0x1234) == Just [0x34, 0x12, 0x60, 0x3C])
  , ("ori", encB (PORI r3 r3 0x5678) == Just [0x78, 0x56, 0x63, 0x60])
  , ("oris", encB (PORIS r3 r3 0x8765) == Just [0x65, 0x87, 0x63, 0x64])
  , ("ld", encB (PLD r3 16 r1) == Just [0x10, 0x00, 0x61, 0xE8])
  , ("std", encB (PSTD r3 16 r1) == Just [0x10, 0x00, 0x61, 0xF8])
  , ("cmpd", encB (PCMPD 0 r3 r4) == Just [0x00, 0x20, 0x23, 0x7C])
  , ("mflr", encB (PMFLR r0) == Just [0xA6, 0x02, 0x08, 0x7C])
  , ("mtlr", encB (PMTLR r0) == Just [0xA6, 0x03, 0x08, 0x7C])
  , ("blr", encB PBLR == Just [0x20, 0x00, 0x80, 0x4E])
  , ("lfd", encB (PLFD f1 16 r1) == Just [0x10, 0x00, 0x21, 0xC8])
  , ("stfd", encB (PSTFD f2 8 r1) == Just [0x08, 0x00, 0x41, 0xD8])
  , ("fadd", encB (PFADD f1 f2 f3) == Just [0x2A, 0x18, 0x22, 0xFC])
  , ("fsub", encB (PFSUB f1 f2 f3) == Just [0x28, 0x18, 0x22, 0xFC])
  , ("fmul", encB (PFMUL f1 f2 f3) == Just [0x32, 0x18, 0x22, 0xFC])
  , ("fdiv", encB (PFDIV f1 f2 f3) == Just [0x24, 0x18, 0x22, 0xFC])
  , ("fcmpu", encB (PFCMPU 0 f1 f2) == Just [0x00, 0x10, 0x01, 0xFC])
  , ("fcfid", encB (PFCFID f1 f2) == Just [0x9C, 0x16, 0x20, 0xFC])
  , ("fctidz", encB (PFCTIDZ f1 f2) == Just [0x5E, 0x16, 0x20, 0xFC])
  , ("len-x", instrLen (PADD r1 r2 r3) == 4)
  , ("len-f", instrLen (PFADD f1 f2 f3) == 4)
  , ("len-df", instrLen (PLFD f1 8 r2) == 4)
  , ("len-d", instrLen (PADDI r1 r2 3) == 4)
  , ("len-ds", instrLen (PLD r1 8 r2) == 4)
  , ("len-b", instrLen (PB "x") == 4)
  , ("len-xl", instrLen PBLR == 4)
  , ("len-meta", instrLen (PLabel "x") == 0)
  , ("em-ppc64", emPPC64 == 21)
  , ("elfdata-lsb", elfDataLSB == 1)
  , ("elfclass-64", elfClass64 == 2)
  , ("eflags-abi", eFlagsPPC64ABI == 2)
  , ("reloc-rel24", relocNumber RK_REL24 == 10)
  , ("reloc-toc16-ha", relocNumber RK_TOC16_HA == 50)
  , ("reloc-toc16-lo-ds", relocNumber RK_TOC16_LO_DS == 52)
  , ("b-fwd", fmap progBytes (loadProc codeBase [PB "t", PLabel "t"])
      == Right [0x04, 0x00, 0x00, 0x48])
  , ("bl-fwd", fmap progBytes (loadProc codeBase [PBL "t", PLabel "t"])
      == Right [0x05, 0x00, 0x00, 0x48])
  , ("bc-fwd", fmap progBytes (loadProc codeBase [PBC 12 2 "t", PLabel "t"])
      == Right [0x04, 0x00, 0x82, 0x41])
  , ("bc-back", fmap progBytes (loadProc codeBase
      [PLabel "t", PLI r3 1, PBC 12 2 "t"])
      == Right [0x01, 0x00, 0x60, 0x38, 0xFC, 0xFF, 0x82, 0x41])
  ]

-- ---------------------------------------------------------------------------
-- Positive materialisation battery.
-- ---------------------------------------------------------------------------

matBattery :: [Word64]
matBattery =
  [ 0, 1, 42
  , 0x7FFF, 0x8000, 0xFFFF
  , 0x7FFFFFFF, 0x80000000, 0xFFFFFFFF
  , 0x100000000, 0x1234567887654321, 0xFFFFFFFFFFFFFFFF
  , 0x8000000000000000
  ]

matLane :: Word64 -> [PpcInstr]
matLane w = [PLabel "m"] ++ matConst r3 w ++ [PBLR]

gMatConst :: [Check]
gMatConst =
  -- Shift-and-ORI budget: at most nine instructions per constant.
  [ ("mat-budget-" ++ show w, length (matConst r3 w) <= 9
      && not (null (matConst r3 w)))
  | w <- matBattery
  ]
  ++ [ ("mat-li", matConst r3 42 == [PLI r3 42])
     , ("mat-li-neg", matConst r3 0xFFFFFFFFFFFFFFFF == [PLI r3 (-1)])
     , ("mat-low", matConst r3 0x8000 == [PLI r3 0, PORI r3 r3 0x8000])
     , ("mat-low32", matConst r3 0x12345678
         == [PLI r3 0, PORIS r3 r3 0x1234, PORI r3 r3 0x5678])
     , ("mat-full32", matConst r3 0x100000000
         == [PLI r0 16, PLI r3 0, PORI r3 r3 1, PSLD r3 r3 r0, PSLD r3 r3 r0])
     ]
  ++ [ ("mat-exec-" ++ show w, runR3 (matLane w) "m" [] == Right w)
     | w <- matBattery
     ]

-- ---------------------------------------------------------------------------
-- Negative (refusal) tests: every malformed input fails closed.
-- ---------------------------------------------------------------------------

-- | 'True' iff the result is a 'Left' whose message contains @frag@.
failsWith :: Either String a -> String -> Bool
failsWith (Left msg) frag = frag `isInfixOf` msg
failsWith (Right _) _ = False

-- | 'True' for the exact infix (local, total).
isInfixOf :: String -> String -> Bool
isInfixOf needle haystack = any (prefix needle) (tails haystack)
  where
    prefix [] _ = True
    prefix _ [] = False
    prefix (x : xs) (y : ys) = x == y && prefix xs ys
    tails [] = [[]]
    tails s@(_ : rest) = s : tails rest

gNeg :: [Check]
gNeg =
  [ ("neg-mkreg-32", mkReg 32 == Nothing)
  , ("neg-mkreg-neg", mkReg (-1) == Nothing)
  , ("neg-mkreg-ok", mkReg 0 == Just (Reg 0) && mkReg 31 == Just (Reg 31))
  , ("neg-reg-add", encodeInstr (PADD (Reg 32) r1 r2) == Nothing)
  , ("neg-reg-ld", encodeInstr (PLD r1 0 (Reg 99)) == Nothing)
  , ("neg-reg-cmpd", encodeInstr (PCMPD 0 (Reg 33) r1) == Nothing)
  , ("neg-reg-mflr", encodeInstr (PMFLR (Reg (-1))) == Nothing)
  , ("neg-bf-cmpd", encodeInstr (PCMPD 8 r1 r2) == Nothing)
  , ("neg-bo-bc", encodeInstr (PBC 32 0 "x") == Nothing)
  , ("neg-bi-bc", encodeInstr (PBC 0 32 "x") == Nothing)
  , ("neg-addi-hi", encodeInstr (PADDI r1 r2 32768) == Nothing)
  , ("neg-addi-lo", encodeInstr (PADDI r1 r2 (-32769)) == Nothing)
  , ("neg-ori-hi", encodeInstr (PORI r1 r2 65536) == Nothing)
  , ("neg-ori-neg", encodeInstr (PORI r1 r2 (-1)) == Nothing)
  , ("neg-ds-misaligned", encodeInstr (PLD r1 2 r2) == Nothing)
  , ("neg-ds-misaligned2", encodeInstr (PSTD r1 6 r2) == Nothing)
  , ("neg-ds-hi", encodeInstr (PLD r1 32768 r2) == Nothing)
  , ("neg-ds-lo", encodeInstr (PLD r1 (-32772) r2) == Nothing)
  , ("neg-mkfreg-32", mkFReg 32 == Nothing)
  , ("neg-mkfreg-neg", mkFReg (-1) == Nothing)
  , ("neg-mkfreg-ok", mkFReg 0 == Just (FReg 0) && mkFReg 31 == Just (FReg 31))
  , ("neg-reg-lfd", encodeInstr (PLFD (FReg 32) 0 r1) == Nothing)
  , ("neg-reg-stfd", encodeInstr (PSTFD f1 0 (Reg 99)) == Nothing)
  , ("neg-reg-fadd", encodeInstr (PFADD f1 f2 (FReg 40)) == Nothing)
  , ("neg-reg-fcvt", encodeInstr (PFCFID (FReg (-1)) f2) == Nothing)
  , ("neg-bf-fcmpu", encodeInstr (PFCMPU 8 f1 f2) == Nothing)
  , ("neg-bf-fcmpu-neg", encodeInstr (PFCMPU (-1) f1 f2) == Nothing)
  , ("neg-lfd-hi", encodeInstr (PLFD f1 32768 r1) == Nothing)
  , ("neg-lfd-lo", encodeInstr (PLFD f1 (-32769) r1) == Nothing)
  , ("neg-stfd-hi", encodeInstr (PSTFD f1 32768 r1) == Nothing)
  , ("neg-fp-unknown-xo",
      decodeAt (Map.fromList (xoBytes 0xFC0007CE)) codeBase
        `failsWith` "unknown FP XO")
  , ("neg-fp-rc",
      decodeAt (Map.fromList (xoBytes 0xFC22182B)) codeBase
        `failsWith` "Rc=1")
  , ("neg-fcmpu-reserved",
      decodeAt (Map.fromList (xoBytes 0xFC211000)) codeBase
        `failsWith` "reserved")
  , ("neg-fcfid-fra",
      decodeAt (Map.fromList (xoBytes 0xFC23169C)) codeBase
        `failsWith` "nonzero FRA")
  , ("neg-fctidz-fra",
      decodeAt (Map.fromList (xoBytes 0xFC23165E)) codeBase
        `failsWith` "nonzero FRA")
  , ("neg-fctidz-nan",
      runF1 fctidzKernel "fctidz" [] [(1, 0x7FF8000000000000)]
        `failsWith` "NaN or infinity")
  , ("neg-fctidz-inf",
      runF1 fctidzKernel "fctidz" [] [(1, 0x7FF0000000000000)]
        `failsWith` "NaN or infinity")
  , ("neg-fctidz-range",
      runF1 fctidzKernel "fctidz" [] [(1, d2w 1.0e300)]
        `failsWith` "out of int64 range")
  , ("neg-unresolved",
      loadProc codeBase [PBL "nope"] `failsWith` "unresolved")
  , ("neg-odd-base",
      loadProc (codeBase + 1) [PBLR] `failsWith` "misaligned")
  , ("neg-rel24-misaligned",
      resolveReloc RK_REL24 0 0x10000 0x10002 `failsWith` "word-aligned")
  , ("neg-rel24-range",
      resolveReloc RK_REL24 0x48000000 0 0x4000000 `failsWith` "out of range")
  , ("neg-bc-range",
      resolveReloc RK_REL24 0x41820000 0 0x10000 `failsWith` "out of range")
  , ("neg-rel24-nonzero-tmpl",
      resolveReloc RK_REL24 0x48000004 0 4 `failsWith` "placeholder")
  , ("neg-rel24-not-branch",
      resolveReloc RK_REL24 0x7C632214 0 4 `failsWith` "not a branch")
  , ("neg-ha-range",
      resolveReloc RK_TOC16_HA 0 0 0x80000000 `failsWith` "out of range")
  , ("neg-lo-ds-misaligned",
      resolveReloc RK_TOC16_LO_DS 0 0 0x1002 `failsWith` "multiple of 4")
  , ("neg-unknown-opcode",
      decodeAt (Map.fromList
        [(codeBase + fromIntegral k, 0x00) | k <- [0 .. 3 :: Int]])
        codeBase `failsWith` "unknown opcode")
  , ("neg-unknown-xo",
      decodeAt (Map.fromList (xoBytes 0x7C0000FE)) codeBase `failsWith` "unknown X-form")
  , ("neg-truncated-fetch",
      decodeAt (Map.fromList [(codeBase, 0x38), (codeBase + 1, 0x60)])
        codeBase `failsWith` "fetch outside")
  , ("neg-cmpw",
      runCmpw `failsWith` "CMPW")
  , ("neg-unsupported-bo",
      runR3 [PLabel "b0", PBC 0 0 "b0"] "b0" [] `failsWith` "unsupported BC BO")
  , ("neg-fuel",
      runR3 [PLabel "spin", PB "spin"] "spin" [] `failsWith` "fuel exhausted")
  , ("neg-div-zero",
      runR3 divKernel "divk" [(4, 100), (5, 0)] `failsWith` "division by zero")
  , ("neg-elf-empty", (emitPpc64Obj [] [] [] :: Either String B.ByteString)
      `failsWith` "no functions")
  , ("neg-elf-dup", (emitPpc64Obj [("f", [PBLR]), ("f", [PBLR])] [] []
      :: Either String B.ByteString) `failsWith` "duplicate")
  , ("neg-elf-undef", (emitPpc64Obj [("f", [PBL "nope"])] [] []
      :: Either String B.ByteString) `failsWith` "undefined symbol")
  , ("neg-elf-rela-oob", (emitPpc64Obj [("f", [PBLR])] [] [(100, RK_REL24, "f", 0)]
      :: Either String B.ByteString) `failsWith` "out of bounds")
  , ("neg-elf-rela-misaligned", (emitPpc64Obj [("f", [PBLR])] [] [(2, RK_REL24, "f", 0)]
      :: Either String B.ByteString) `failsWith` "out of bounds")
  ]
  where
    -- | Little-endian bytes of a hand-crafted word at 'codeBase'.
    xoBytes :: Word32 -> [(Word64, Word8)]
    xoBytes w =
      [ (codeBase + fromIntegral k,
         fromIntegral ((w `shiftR` (8 * k)) .&. 0xFF))
      | k <- [0 .. 3 :: Int] ]
    -- | A hand-crafted @CMPW@ word (@L=0@): the decoder fails closed.
    runCmpw :: Either String Cpu
    runCmpw =
      let prog = Prog (Map.fromList (xoBytes 0x7C031800)) Map.empty
      in runProc prog codeBase [] stackPtr 100

-- ---------------------------------------------------------------------------
-- Differential kernel checks (simulator vs Haskell model, pinned values).
-- ---------------------------------------------------------------------------

gKernels :: [Check]
gKernels =
  [ ("fib-10", runR3 fibKernel "fib" [(3, 10)] == Right 55)
  , ("fib-10-model", hsFib 10 == 55)
  , ("fib-20", runR3 fibKernel "fib" [(3, 20)] == Right 6765)
  , ("fib-20-model", hsFib 20 == 6765)
  , ("gcd-48-18", runR3 gcdKernel "gcd" [(3, 48), (4, 18)] == Right 6)
  , ("gcd-48-18-model", (gcd 48 18 :: Word64) == 6)
  , ("gcd-1071-462", runR3 gcdKernel "gcd" [(3, 1071), (4, 462)] == Right 21)
  , ("gcd-1071-462-model", (gcd 1071 462 :: Word64) == 21)
  , ("gcd-zero", runR3 gcdKernel "gcd" [(3, 42), (4, 0)] == Right 42)
  , ("fact-10", runR3 factKernel "fact" [(3, 10)] == Right 3628800)
  , ("fact-10-model", hsFact 10 == 3628800)
  , ("fact-0", runR3 factKernel "fact" [(3, 0)] == Right 1)
  , ("fact-0-model", hsFact 0 == 1)
  , ("sum-100", runR3 sumKernel "sum" [(3, 100)] == Right 5050)
  , ("sum-100-model", hsSum 100 == 5050)
  , ("sum-1000", runR3 sumKernel "sum" [(3, 1000)] == Right (hsSum 1000))
  , ("call-add", runR3 (mainKernel ++ add2Kernel) "main" [] == Right 42)
  , ("call-sp-restored", callSp == Right stackPtr)
  , ("arith-1", runR3 arithKernel "arith" [(3, 10), (4, 20), (5, 100), (6, 30)]
      == Right (hsArith 10 20 100 30))
  , ("arith-neg", runR3 arithKernel "arith"
      [(3, 0xFFFFFFFFFFFFFF9C), (4, 200), (5, 50), (6, 0xFFFFFFFFFFFFFFFF)]
      == Right (hsArith 0xFFFFFFFFFFFFFF9C 200 50 0xFFFFFFFFFFFFFFFF))
  , ("bitops-1", runR3 bitopsKernel "bitops" [(3, 0xF0F0), (4, 0xFF00), (5, 0x0FFF)]
      == Right (hsBitops 0xF0F0 0xFF00 0x0FFF))
  , ("shl-1", runR3 shlKernel "shl" [(3, 1), (4, 16)] == Right (1 `shiftL` 16))
  , ("shr-1", runR3 shrKernel "shr" [(3, 0x12345678), (4, 4)]
      == Right (0x12345678 `shiftR` 4))
  , ("sar-neg", runR3 sarKernel "sar" [(3, 0xFFFFFFFFFFFFFFF8), (4, 2)]
      == Right 0xFFFFFFFFFFFFFFFE)
  , ("sar-neg-model", fromIntegral
      (shiftR (fromIntegral (0xFFFFFFFFFFFFFFF8 :: Word64) :: Int64) 2)
      == (0xFFFFFFFFFFFFFFFE :: Word64))
  , ("sar-63", runR3 sarKernel "sar" [(3, 0xFFFFFFFFFFFFFFFF), (4, 63)]
      == Right 0xFFFFFFFFFFFFFFFF)
  , ("sar-64-sat", runR3 sarKernel "sar" [(3, 0xFFFFFFFFFFFFFFFF), (4, 64)]
      == Right 0xFFFFFFFFFFFFFFFF)
  , ("sar-64-sat-pos", runR3 sarKernel "sar" [(3, 0x7FFFFFFFFFFFFFFF), (4, 64)]
      == Right 0)
  , ("div-100-7", runR3 divKernel "divk" [(4, 100), (5, 7)] == Right 14)
  , ("div-neg", runR3 divKernel "divk"
      [(4, 0xFFFFFFFFFFFFFF9C), (5, 7)]
      == Right (fromIntegral (quot (-100 :: Int64) 7)))
  , ("div-wrap", runR3 divKernel "divk"
      [(4, 0x8000000000000000), (5, 0xFFFFFFFFFFFFFFFF)]
      == Right 0x8000000000000000)
  , ("mem-roundtrip", runR3 memKernel "mem" [(3, 0xDEADBEEFCAFE1234)]
      == Right 0xDEADBEEFCAFE1234)
  , ("toc-ha", resolveReloc RK_TOC16_HA 0x3CA20000 0x10000 0x12345678
      == Right [0x33, 0x12, 0xA2, 0x3C])
  , ("toc-ha-carry", resolveReloc RK_TOC16_HA 0x3CA20000 0 0x1234FFFF
      == Right [0x35, 0x12, 0xA2, 0x3C])
  , ("toc-lo-ds", resolveReloc RK_TOC16_LO_DS 0xE8AC0000 0 0x5678
      == Right [0x78, 0x56, 0xAC, 0xE8])
  ]
  where
    callSp :: Either String Word64
    callSp = do
      cpu <- runEntry (mainKernel ++ add2Kernel) "main" []
      Right (readReg cpu 1)

-- ---------------------------------------------------------------------------
-- Differential IEEE-754 kernel checks (simulator vs Haskell 'Double').
-- ---------------------------------------------------------------------------

gFp :: [Check]
gFp =
  [ ("fp-add", runF1 fpAddKernel "fpadd" [] [(1, d2w 1.5), (2, d2w 2.25)]
      == Right (d2w 3.75))
  , ("fp-add-model", (1.5 + 2.25 :: Double) == 3.75)
  , ("fp-sub", runF1 fpSubKernel "fpsub" [] [(1, d2w 5.5), (2, d2w 2.25)]
      == Right (d2w 3.25))
  , ("fp-sub-model", (5.5 - 2.25 :: Double) == 3.25)
  , ("fp-arith", runF1 fpArithKernel "fparith" []
      [(1, d2w 1.5), (2, d2w 2.5), (3, d2w 10.0), (4, d2w 4.0)]
      == Right (d2w 24.0))
  , ("fp-arith-model", ((1.5 + 2.5) * (10.0 - 4.0) :: Double) == 24.0)
  , ("fp-div", runF1 fpDivKernel "fpdiv" [] [(1, d2w 1.0), (2, d2w 4.0)]
      == Right (d2w 0.25))
  , ("fp-div-model", (1.0 / 4.0 :: Double) == 0.25)
  , ("fp-div-zero", runF1 fpDivKernel "fpdiv" [] [(1, d2w 1.0), (2, d2w 0.0)]
      == Right 0x7FF0000000000000)
  , ("fp-div-zero-model", isInfinite (1.0 / 0.0 :: Double))
  , ("fp-div-nan", isNaNResult)
  , ("fp-mem-double", runF1 fpMemDoubleKernel "fpmemd" [] [(1, d2w 3.25)]
      == Right (d2w 6.5))
  , ("fp-cmp-gt", runR3F fpCmpKernel "fpcmp" [] [(1, d2w 2.0), (2, d2w 1.0)]
      == Right 1)
  , ("fp-cmp-eq", runR3F fpCmpKernel "fpcmp" [] [(1, d2w 1.5), (2, d2w 1.5)]
      == Right 0)
  , ("fp-cmp-lt", runR3F fpCmpKernel "fpcmp" [] [(1, d2w 1.0), (2, d2w 2.0)]
      == Right 0xFFFFFFFFFFFFFFFF)
  , ("fp-cmp-un", runR3F fpCmpKernel "fpcmp"
      [] [(1, 0x7FF8000000000000), (2, d2w 1.0)]
      == Right 0xFFFFFFFFFFFFFFFF)
  , ("fp-cvt-42", runR3 fpCvtKernel "fpcvt" [(3, 42)] == Right 42)
  , ("fp-cvt-neg", runR3 fpCvtKernel "fpcvt" [(3, 0xFFFFFFFFFFFFFF9C)]
      == Right 0xFFFFFFFFFFFFFF9C)
  , ("fp-cvt-zero", runR3 fpCvtKernel "fpcvt" [(3, 0)] == Right 0)
  , ("fp-cvt-2e60", runR3 fpCvtKernel "fpcvt" [(3, 0x1000000000000000)]
      == Right 0x1000000000000000)
  , ("fp-fcfid-42", runF1 fcfidKernel "fcfid" [] [(1, 42)]
      == Right (d2w 42.0))
  , ("fp-fcfid-neg", runF1 fcfidKernel "fcfid" []
      [(1, 0xFFFFFFFFFFFFFF9C)] == Right (d2w (-100.0)))
  , ("fp-fctidz-whole", runF1 fctidzKernel "fctidz" [] [(1, d2w 3.75)]
      == Right 3)
  , ("fp-fctidz-neg", runF1 fctidzKernel "fctidz" [] [(1, d2w (-3.75))]
      == Right 0xFFFFFFFFFFFFFFFD)
  ]
  where
    -- | 'NaN /= NaN', so compare the oracle result through 'isNaN'
    -- instead of '(==)'.
    isNaNResult :: Bool
    isNaNResult = case runF1 fpDivKernel "fpdiv" [] [(1, d2w 0.0), (2, d2w 0.0)] of
      Right w -> isNaN (w2d w)
      Left _ -> False

-- ---------------------------------------------------------------------------
-- ELFv2 multi-argument and tail-call checks.
-- ---------------------------------------------------------------------------

gAbi :: [Check]
gAbi =
  [ ("tail-call", runR3 (tailCallerKernel ++ tailTargetKernel) "tailEntry" []
      == Right 42)
  , ("tail-sp", tailSp == Right stackPtr)
  , ("many-10", runR3 (manyCallerKernel ++ manyKernel) "manyCaller" []
      == Right 55)
  , ("many-10-model", sum [1 .. 10 :: Word64] == 55)
  , ("many-sp", manySp == Right stackPtr)
  , ("fpmany", runF1 (fpManyCallerKernel ++ fpManyKernel) "fpManyCaller" [] []
      == Right (d2w 10.5))
  , ("fpmany-model", (0.5 + 1.0 + 1.5 + 2.0 + 2.5 + 3.0 :: Double) == 10.5)
  , ("fpmany-sp", fpManySp == Right stackPtr)
  ]
  where
    tailSp :: Either String Word64
    tailSp = do
      cpu <- runEntry (tailCallerKernel ++ tailTargetKernel) "tailEntry" []
      Right (readReg cpu 1)
    manySp :: Either String Word64
    manySp = do
      cpu <- runEntry (manyCallerKernel ++ manyKernel) "manyCaller" []
      Right (readReg cpu 1)
    fpManySp :: Either String Word64
    fpManySp = do
      cpu <- runEntryF (fpManyCallerKernel ++ fpManyKernel) "fpManyCaller" [] []
      Right (readReg cpu 1)

-- ---------------------------------------------------------------------------
-- ELF writer/verifier checks.
-- ---------------------------------------------------------------------------

-- | Little-endian 64-bit load from a strict 'B.ByteString'.
getU64LE :: B.ByteString -> Int -> Word64
getU64LE bs off = foldl step 0 [0 .. 7]
  where
    step :: Word64 -> Int -> Word64
    step acc k = acc .|. (fromIntegral (B.index bs (off + k)) `shiftL` (8 * k))

-- | Little-endian 16-bit load from a strict 'B.ByteString'.
getU16LE :: B.ByteString -> Int -> Word16
getU16LE bs off =
  fromIntegral (B.index bs off)
    .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)

-- | File offset of section @i@ (parsed from @e_shoff@ + @Elf64_Shdr@).
shSecOff :: B.ByteString -> Int -> Int
shSecOff bs i = fromIntegral (getU64LE bs (shoff + i * 64 + 24))
  where
    shoff = fromIntegral (getU64LE bs 40) :: Int

-- | Size of section @i@.
shSecSize :: B.ByteString -> Int -> Int
shSecSize bs i = fromIntegral (getU64LE bs (shoff + i * 64 + 32))
  where
    shoff = fromIntegral (getU64LE bs 40) :: Int

-- | File offset of the @sh_link@ field of section @i@.
shdrLinkOff :: B.ByteString -> Int -> Int
shdrLinkOff bs i = fromIntegral (getU64LE bs 40) + i * 64 + 40

-- | Replace @B.length new@ bytes at @off@.
patchBytes :: B.ByteString -> Int -> B.ByteString -> B.ByteString
patchBytes bs off new =
  B.concat [B.take off bs, new, B.drop (off + B.length new) bs]

-- | Replace one byte at @off@.
patchByte :: B.ByteString -> Int -> Word8 -> B.ByteString
patchByte bs off v = patchBytes bs off (B.singleton v)

-- | The two-function call object under test.
callObj :: Either String B.ByteString
callObj = emitPpc64Obj [("main", mainKernel), ("add2", add2Kernel)] [] []

-- | The synthetic @TOC16@ probe object.
tocObj :: Either String B.ByteString
tocObj = emitPpc64Obj [("t", [PLI r3 1, PBLR])] [("mydata", 0x12345678)]
  [(0, RK_TOC16_HA, "mydata", 0), (4, RK_TOC16_LO_DS, "mydata", 0)]

-- | The single-function floating-point object under test.
fpObj :: Either String B.ByteString
fpObj = emitPpc64Obj [("fpadd", fpAddKernel)] [] []

gElf :: [Check]
gElf =
  [ ("elf-roundtrip", fmap poText (verifyPpc64Obj objBytes) == Right mainPlusAdd2)
  , ("elf-syms", fmap poSyms (verifyPpc64Obj objBytes)
      == Right [("main", 0), ("add2", 40)])
  , ("elf-relas", fmap poRelas (verifyPpc64Obj objBytes)
      == Right [PpcRela 20 RK_REL24 "add2" 0])
  , ("elf-emit-twice", emitAgain == callObj)
  , ("elf-magic", B.unpack (B.take 4 objBytes) == [0x7F, 0x45, 0x4C, 0x46])
  , ("elf-class-data", B.index objBytes 4 == 2 && B.index objBytes 5 == 1)
  , ("elf-type", getU16LE objBytes 16 == 1)
  , ("elf-machine", getU16LE objBytes 18 == 21)
  , ("elf-flags", [B.index objBytes 48, B.index objBytes 49
      , B.index objBytes 50, B.index objBytes 51] == [2, 0, 0, 0])
  , ("elf-text-size", shSecSize objBytes 1 == 48)
  , ("elf-toc-relas", fmap poRelas (verifyPpc64Obj tocBytes)
      == Right [ PpcRela 0 RK_TOC16_HA "mydata" 0
               , PpcRela 4 RK_TOC16_LO_DS "mydata" 0 ])
  , ("elf-toc-syms", fmap poSyms (verifyPpc64Obj tocBytes)
      == Right [("t", 0), ("mydata", 0x12345678)])
  , ("elf-fp-roundtrip", fmap poText (verifyPpc64Obj fpObjBytes)
      == Right (concatMap instrBytes fpAddKernel))
  , ("elf-fp-syms", fmap poSyms (verifyPpc64Obj fpObjBytes)
      == Right [("fpadd", 0)])
  , ("elf-fp-relas", fmap poRelas (verifyPpc64Obj fpObjBytes) == Right [])
  , ("elf-neg-truncated",
      verifyPpc64Obj (B.take 60 objBytes) `failsWith` "too short")
  , ("elf-neg-magic",
      verifyPpc64Obj (patchByte objBytes 0 0) `failsWith` "magic")
  , ("elf-neg-class",
      verifyPpc64Obj (patchByte objBytes 4 1) `failsWith` "ELFCLASS64")
  , ("elf-neg-data",
      verifyPpc64Obj (patchByte objBytes 5 2) `failsWith` "little-endian")
  , ("elf-neg-machine",
      verifyPpc64Obj (patchByte objBytes 18 22) `failsWith` "EM_PPC64")
  , ("elf-neg-type",
      verifyPpc64Obj (patchByte objBytes 16 2) `failsWith` "ET_REL")
  , ("elf-neg-flags",
      verifyPpc64Obj (patchByte objBytes 48 0) `failsWith` "e_flags")
  , ("elf-neg-shnum",
      verifyPpc64Obj (patchByte objBytes 60 5) `failsWith` "shnum")
  , ("elf-neg-rela-oob",
      verifyPpc64Obj (patchBytes objBytes (shSecOff objBytes 2)
        (B.pack [0x00, 0x00, 0x00, 0x10, 0x00, 0x00, 0x00, 0x00]))
        `failsWith` "out of .text")
  , ("elf-neg-rela-type",
      verifyPpc64Obj (patchByte objBytes (shSecOff objBytes 2 + 8) 99)
        `failsWith` "unknown rela type")
  , ("elf-neg-rela-sym",
      verifyPpc64Obj (patchByte objBytes (shSecOff objBytes 2 + 15) 0xFF)
        `failsWith` "out of range")
  , ("elf-neg-sym-bounds",
      verifyPpc64Obj (patchBytes objBytes (shSecOff objBytes 3 + 2 * 24 + 8)
        (B.pack [0xFF, 0xFF, 0, 0, 0, 0, 0, 0]))
        `failsWith` "outside .text")
  ]
  where
    objBytes :: B.ByteString
    objBytes = case callObj of
      Right bs -> bs
      Left _ -> B.empty
    tocBytes :: B.ByteString
    tocBytes = case tocObj of
      Right bs -> bs
      Left _ -> B.empty
    fpObjBytes :: B.ByteString
    fpObjBytes = case fpObj of
      Right bs -> bs
      Left _ -> B.empty
    -- | The emitter is a pure function: a second evaluation agrees.
    emitAgain :: Either String B.ByteString
    emitAgain =
      emitPpc64Obj [("main", mainKernel), ("add2", add2Kernel)] [] []
    -- | Expected @.text@: per-instruction bytes ('gEncode' pins each
    -- encoding; this checks order and concatenation) with the @BL@
    -- template word standing in for the cross-function relocation.
    mainPlusAdd2 :: [Word8]
    mainPlusAdd2 = concatMap instrBytes mainKernel ++ concatMap instrBytes add2Kernel
    instrBytes :: PpcInstr -> [Word8]
    instrBytes (PBL _) = [0x01, 0x00, 0x00, 0x48]
    instrBytes i = case encB i of
      Just bs -> bs
      Nothing -> []

-- ---------------------------------------------------------------------------
-- Slice 3: real TOC/PLT relocation emission and behavioral simulation.
-- ---------------------------------------------------------------------------

-- | Positive Slice 3 relocation checks: real @TOC16@ template goldens
-- (See Note [PowerPC64 TOC access sequence]), the @tocPair@ shape, TOC
-- slot end-to-end execution against a preloaded data image, and an
-- external PLT call linked across two separately assembled objects
-- (See Note [PowerPC64 PLT calls are REL24 to UNDEF]).
gReloc3 :: [Check]
gReloc3 =
  [ ("toc-addis-tmpl", encR (PADDIS_TOC r3 "d")
      == Just (RK_TOC16_HA, "d", 0x3C620000))
  , ("toc-ld-tmpl", encR (PLD_TOC r4 "d")
      == Just (RK_TOC16_LO_DS, "d", 0xE8820000))
  , ("toc-pair-shape", tocPair r5 "s"
      == [PADDIS_TOC r5 "s", PLD_TOC r5 "s"])
  , ("toc-pair-len", all instrIsFour (tocPair r5 "s"))
  , ("toc-neg-addis-reg", encodeInstr (PADDIS_TOC (Reg 32) "s") == Nothing)
  , ("toc-neg-ld-reg", encodeInstr (PLD_TOC (Reg 99) "s") == Nothing)
  , ("plt-is-rel24", encR (PBL "helper")
      == Just (RK_REL24, "helper", 0x48000001))
  , ("toc-exec", fmap (`readReg` 3) runTocCpu == Right 42)
  , ("toc-r2-preserved", fmap (`readReg` 2) runTocCpu == Right tocBase)
  , ("toc-slot-value", fmap (`readReg` 5) runTocCpu == Right datumAddr)
  , ("plt-exec", fmap (`readReg` 3) runExtCpu == Right 42)
  , ("plt-sp-restored", fmap (`readReg` 1) runExtCpu == Right stackPtr)
  ]
  where
    instrIsFour :: PpcInstr -> Bool
    instrIsFour i = instrLen i == 4

-- ---------------------------------------------------------------------------
-- Slice 3: DWARF @.eh_frame@ and CFI unwind directives.
-- ---------------------------------------------------------------------------

-- | Positive and negative Slice 3 unwind checks over 'ehFrameFor',
-- 'cfiDirectives' and 'verifyEhFrame'
-- (See Note [PowerPC64 eh_frame layout]). Negative probes are corrupt,
-- truncated, misaligned or out-of-range unwind records that must fail
-- closed; the misaligned-FDE probe carries matching extents so only the
-- alignment gate can refuse it.
gEhFrame :: [Check]
gEhFrame =
  [ ("eh-single-bytes", ehFrameFor [("f", 0, 8)] == singleEh)
  , ("eh-single-len", length (ehFrameFor [("f", 0, 8)]) == 40)
  , ("eh-second-fde-ptr",
      take 8 (drop 40 (ehFrameFor [("a", 0, 8), ("b", 8, 12)]))
        == [0x14, 0x00, 0x00, 0x00, 0x2C, 0x00, 0x00, 0x00])
  , ("eh-two-len", length (ehFrameFor [("a", 0, 8), ("b", 8, 12)]) == 64)
  , ("cfi-single", cfiDirectives [("f", 32)]
      == [ ".cfi_startproc  # f"
         , ".cfi_def_cfa 1, 32"
         , ".cfi_offset 65, 16"
         , ".cfi_endproc"
         ])
  , ("cfi-two", length (cfiDirectives [("a", 32), ("b", 64)]) == 8)
  , ("eh-verify-ok", verifyEhFrame (B.pack singleEh) 8 [("f", 0, 8)]
      == Right ())
  , ("eh-neg-truncated-cie",
      verifyEhFrame (B.pack (take 10 singleEh)) 8 [("f", 0, 8)]
        `failsWith` "truncated CIE")
  , ("eh-neg-cie-len",
      verifyEhFrame (B.pack (0x0D : drop 1 singleEh)) 8 [("f", 0, 8)]
        `failsWith` "bad CIE length")
  , ("eh-neg-cie-id",
      verifyEhFrame (B.pack (take 4 singleEh ++ [1] ++ drop 5 singleEh))
        8 [("f", 0, 8)] `failsWith` "bad CIE id")
  , ("eh-neg-cie-version",
      verifyEhFrame (B.pack (take 8 singleEh ++ [2] ++ drop 9 singleEh))
        8 [("f", 0, 8)] `failsWith` "bad CIE version")
  , ("eh-neg-truncated-fde",
      verifyEhFrame (B.pack (take 20 singleEh)) 8 [("f", 0, 8)]
        `failsWith` "truncated FDE")
  , ("eh-neg-fde-len",
      verifyEhFrame (B.pack (take 16 singleEh ++ [0x15] ++ drop 17 singleEh))
        8 [("f", 0, 8)] `failsWith` "bad FDE length")
  , ("eh-neg-cie-pointer",
      verifyEhFrame (B.pack (take 20 singleEh ++ [0] ++ drop 21 singleEh))
        8 [("f", 0, 8)] `failsWith` "bad FDE CIE pointer")
  , ("eh-neg-coverage",
      verifyEhFrame
        (B.pack (take 32 singleEh ++ [4] ++ drop 33 singleEh))
        8 [("f", 0, 8)] `failsWith` "does not cover")
  , ("eh-neg-misaligned",
      verifyEhFrame (B.pack (ehFrameFor [("f", 0, 6)])) 8 [("f", 0, 6)]
        `failsWith` "misaligned FDE")
  , ("eh-neg-trailing",
      verifyEhFrame (B.pack (singleEh ++ [0])) 8 [("f", 0, 8)]
        `failsWith` "trailing bytes")
  ]
  where
    singleEh :: [Word8]
    singleEh =
      [0x0C, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00
      , 0x01, 0x00, 0x04, 0x78, 0x41, 0x00, 0x00, 0x00
      , 0x14, 0x00, 0x00, 0x00, 0x14, 0x00, 0x00, 0x00
      , 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00
      , 0x08, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]

-- ---------------------------------------------------------------------------
-- Slice 3: Full seven-section ELF objects with PLT externals.
-- ---------------------------------------------------------------------------

-- | The two-function Full object under test: a TOC reader plus a framed
-- caller of the @UNDEF@ PLT external @helper@.
fullObj :: Either String B.ByteString
fullObj = emitPpc64ObjFull [("tget", tocKernel), ("caller", extCallerKernel)]
  [("mydata", slotAddr)] ["helper"]

-- | Slice 3 Full object checks: function, absolute TOC slot and @UNDEF@
-- PLT external symbols, exact @TOC16@\/@REL24@ relocations, @.eh_frame@
-- coverage, header pins, byte determinism and emission refusals
-- (See Note [PowerPC64 Full objects carry eh_frame]).
gElfFull :: [Check]
gElfFull =
  [ ("full-syms", fmap pfoSyms (verifyPpc64ObjFull fullBytes)
      == Right [("tget", 0), ("caller", 16)
               , ("mydata", slotAddr), ("helper", 0)])
  , ("full-relas", fmap pfoRelas (verifyPpc64ObjFull fullBytes)
      == Right [ PpcRela 0 RK_TOC16_HA "mydata" 0
               , PpcRela 4 RK_TOC16_LO_DS "mydata" 0
               , PpcRela 36 RK_REL24 "helper" 0 ])
  , ("full-eh-len", fmap (length . pfoEh) (verifyPpc64ObjFull fullBytes)
      == Right 64)
  , ("full-eh-cover", fmap pfoEh (verifyPpc64ObjFull fullBytes)
      == Right (ehFrameFor [("tget", 0, 16), ("caller", 16, 40)]))
  , ("full-text-len", fmap (length . pfoText) (verifyPpc64ObjFull fullBytes)
      == Right 56)
  , ("full-text-head", take 8 (drop 64 (B.unpack fullBytes))
      == [0x00, 0x00, 0xA2, 0x3C, 0x00, 0x00, 0xA2, 0xE8])
  , ("full-magic", B.unpack (B.take 4 fullBytes) == [0x7F, 0x45, 0x4C, 0x46])
  , ("full-class-data", B.index fullBytes 4 == 2 && B.index fullBytes 5 == 1)
  , ("full-type", getU16LE fullBytes 16 == 1)
  , ("full-machine", getU16LE fullBytes 18 == 21)
  , ("full-flags", B.index fullBytes 48 == 2)
  , ("full-shnum", B.index fullBytes 60 == 7)
  , ("full-shstrndx", B.index fullBytes 62 == 6)
  , ("full-eh-size", shSecSize fullBytes 3 == 64)
  , ("full-emit-twice", emitAgainFull == fullObj)
  , ("full-neg-empty", (emitPpc64ObjFull [] [] []
      :: Either String B.ByteString) `failsWith` "no functions")
  , ("full-neg-dup-ext", (emitPpc64ObjFull [("tget", tocKernel)]
      [("mydata", slotAddr)] ["helper", "helper"]
      :: Either String B.ByteString) `failsWith` "duplicate external")
  , ("full-neg-ext-func", (emitPpc64ObjFull [("tget", tocKernel)]
      [("mydata", slotAddr)] ["tget"]
      :: Either String B.ByteString) `failsWith` "collides with function")
  , ("full-neg-ext-abs", (emitPpc64ObjFull [("tget", tocKernel)]
      [("mydata", slotAddr)] ["mydata"]
      :: Either String B.ByteString) `failsWith` "collides with absolute")
  , ("full-neg-undef", (emitPpc64ObjFull [("c", [PBL "ghost", PBLR])] [] []
      :: Either String B.ByteString) `failsWith` "undefined symbol")
  , ("full-neg-toc-label",
      (emitPpc64ObjFull [("t", [PLabel "t", PBLR] ++ tocPair r5 "t")] [] []
        :: Either String B.ByteString)
        `failsWith` "TOC symbol must be absolute")
  , ("full-neg-fde-outside",
      verifyPpc64ObjFull (patchBytes fullBytes (shSecOff fullBytes 3 + 32)
        (B.pack [0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0x7F]))
        `failsWith` "outside .text")
  , ("full-neg-rela-type",
      verifyPpc64ObjFull (patchByte fullBytes (shSecOff fullBytes 2 + 8) 99)
        `failsWith` "unknown rela type")
  , ("full-neg-rela-link",
      verifyPpc64ObjFull (patchByte fullBytes (shdrLinkOff fullBytes 2) 3)
        `failsWith` "linkage")
  , ("full-neg-sym-link",
      verifyPpc64ObjFull (patchByte fullBytes (shdrLinkOff fullBytes 4) 4)
        `failsWith` "linkage")
  , ("full-neg-rela-oob",
      verifyPpc64ObjFull (patchBytes fullBytes (shSecOff fullBytes 2)
        (B.pack [0x00, 0x00, 0x00, 0x10, 0x00, 0x00, 0x00, 0x00]))
        `failsWith` "out of .text")
  ]
  where
    fullBytes :: B.ByteString
    fullBytes = either (const B.empty) id fullObj
    -- | The emitter is a pure function: a second evaluation agrees.
    emitAgainFull :: Either String B.ByteString
    emitAgainFull = emitPpc64ObjFull
      [("tget", tocKernel), ("caller", extCallerKernel)]
      [("mydata", slotAddr)] ["helper"]

-- ---------------------------------------------------------------------------
-- Slice 3 negative (fail-closed) checks.
-- ---------------------------------------------------------------------------

-- | Slice 3 refusal tests: an out-of-range branch offset and an unaligned
-- relocation target refused at link time, unknown register classes
-- refused at encode time, and corrupt Full objects refused by the
-- structural verifier. Every probe names its expected refusal.
gNeg3 :: [Check]
gNeg3 =
  [ ("neg3-branch-range",
      loadProcFull codeBase tocBase [("far", codeBase + 0x2000000)]
        [PLabel "m", PBL "far", PBLR] `failsWith` "out of range")
  , ("neg3-unaligned-target",
      loadProcFull codeBase tocBase [("odd", codeBase + 2)]
        [PLabel "m", PBL "odd", PBLR] `failsWith` "word-aligned")
  , ("neg3-toc-reg-ha",
      encodeInstr (PADDIS_TOC (Reg 32) "s") == Nothing)
  , ("neg3-toc-reg-lo",
      encodeInstr (PLD_TOC (Reg 99) "s") == Nothing)
  , ("neg3-misaligned-base",
      loadProcFull (codeBase + 1) tocBase [("mydata", slotAddr)] tocKernel
        `failsWith` "misaligned")
  , ("neg3-toc-undef",
      loadProcFull codeBase tocBase [] tocKernel `failsWith` "unresolved")
  , ("neg3-plt-undef",
      loadProcFull codeBase tocBase [] [PLabel "m", PBL "nope", PBLR]
        `failsWith` "unresolved")
  , ("neg3-full-truncated",
      verifyPpc64ObjFull (B.take 60 fullNegBytes) `failsWith` "too short")
  , ("neg3-full-magic",
      verifyPpc64ObjFull (patchByte fullNegBytes 0 0) `failsWith` "magic")
  , ("neg3-full-shnum",
      verifyPpc64ObjFull (patchByte fullNegBytes 60 6) `failsWith` "shnum")
  , ("neg3-full-machine",
      verifyPpc64ObjFull (patchByte fullNegBytes 18 22) `failsWith` "EM_PPC64")
  ]
  where
    fullNegBytes :: B.ByteString
    fullNegBytes = either (const B.empty) id fullObj

-- ---------------------------------------------------------------------------
-- Regression pins: whole-artifact bytes that must never silently change.
-- ---------------------------------------------------------------------------

gRegression :: [Check]
gRegression =
  [ ("regression-fib-len", fibLen == 84)
  , ("regression-fib-head",
      take 4 fibBytes == [0x01, 0x00, 0xA0, 0x38])
  , ("regression-fib-tail",
      drop (fibLen - 4) fibBytes == [0x20, 0x00, 0x80, 0x4E])
  , ("regression-fib10", runR3 fibKernel "fib" [(3, 10)] == Right 55)
  , ("regression-sum1000", runR3 sumKernel "sum" [(3, 1000)] == Right 500500)
  , ("regression-gcd-pin", (gcd 1071 462 :: Word64) == 21)
  , ("regression-fact-pin", runR3 factKernel "fact" [(3, 10)] == Right 3628800)
  , ("regression-call-pin", runR3 (mainKernel ++ add2Kernel) "main" [] == Right 42)
  , ("regression-fpadd-bytes", fmap progBytes (loadProc codeBase fpAddKernel)
      == Right [0x2A, 0x10, 0x21, 0xFC, 0x20, 0x00, 0x80, 0x4E])
  , ("regression-fpadd-pin", runF1 fpAddKernel "fpadd"
      [] [(1, d2w 1.5), (2, d2w 2.25)] == Right (d2w 3.75))
  , ("regression-tail-pin", runR3 (tailCallerKernel ++ tailTargetKernel)
      "tailEntry" [] == Right 42)
  , ("regression-many-pin", runR3 (manyCallerKernel ++ manyKernel)
      "manyCaller" [] == Right 55)
  , ("regression-fpmany-pin", runF1 (fpManyCallerKernel ++ fpManyKernel)
      "fpManyCaller" [] [] == Right (d2w 10.5))
  , ("regression-elf-head",
      B.unpack (B.take 24 objHeadBytes)
        == [0x7F, 0x45, 0x4C, 0x46, 2, 1, 1, 0]
          ++ replicate 8 0
          ++ [1, 0, 21, 0, 1, 0, 0, 0])
  ]
  where
    fibBytes :: [Word8]
    fibBytes = case loadProc codeBase fibKernel of
      Right prog -> progBytes prog
      Left _ -> []
    fibLen :: Int
    fibLen = length fibBytes
    objHeadBytes :: B.ByteString
    objHeadBytes = case callObj of
      Right bs -> bs
      Left _ -> B.empty

-- ---------------------------------------------------------------------------
-- Runner.
-- ---------------------------------------------------------------------------

-- | Slice 3 regression pins: TOC bytes and execution, PLT execution,
-- @.eh_frame@ head and Full image head. These bytes must never change
-- without a deliberate golden update.
gRegression3 :: [Check]
gRegression3 =
  [ ("regression3-toc-head", take 8 tocProgBytes
      == [0x00, 0x00, 0xA2, 0x3C, 0x00, 0x01, 0xA2, 0xE8])
  , ("regression3-toc-exec", fmap (`readReg` 3) runTocCpu == Right 42)
  , ("regression3-plt-exec", fmap (`readReg` 3) runExtCpu == Right 42)
  , ("regression3-plt-sp", fmap (`readReg` 1) runExtCpu == Right stackPtr)
  , ("regression3-eh-head", take 16 (ehFrameFor [("tget", 0, 16)])
      == [0x0C, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00
         , 0x01, 0x00, 0x04, 0x78, 0x41, 0x00, 0x00, 0x00])
  , ("regression3-full-head", B.unpack (B.take 24 fullRegBytes)
      == [0x7F, 0x45, 0x4C, 0x46, 2, 1, 1, 0]
        ++ replicate 8 0
        ++ [1, 0, 21, 0, 1, 0, 0, 0])
  , ("regression3-full-text-len", length tocFullText == 56)
  ]
  where
    tocProgBytes :: [Word8]
    tocProgBytes = either (const []) progBytes
      (loadProcFull codeBase tocBase [("mydata", slotAddr)] tocKernel)
    fullRegBytes :: B.ByteString
    fullRegBytes = either (const B.empty) id fullObj
    tocFullText :: [Word8]
    tocFullText =
      either (const []) pfoText (verifyPpc64ObjFull fullRegBytes)

allChecks :: [Check]
allChecks = concat
  [ gEncode, gMatConst, gNeg, gKernels, gFp, gAbi, gElf
  , gReloc3, gEhFrame, gElfFull, gNeg3, gRegression, gRegression3 ]

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--emit-full", path] -> emitFull path
    ["--verify-full", path] -> verifyFull path
    _knownOrEmpty -> runChecks

-- | Write the Slice 3 Full object to @path@ for external structural
-- verification (See Note [PowerPC64 Full objects carry eh_frame]).
emitFull :: FilePath -> IO ()
emitFull path = case fullObj of
  Right bs -> B.writeFile path bs
  Left err -> do
    hPutStrLn stderr ("ppc64-ncg: emit failed: " ++ err)
    exitFailure

-- | Verify the object at @path@ with 'verifyPpc64ObjFull', reporting the
-- symbol and relocation counts. Fails closed on any malformed input.
verifyFull :: FilePath -> IO ()
verifyFull path = do
  bs <- B.readFile path
  case verifyPpc64ObjFull bs of
    Right obj -> putStrLn ("ppc64-ncg: verified "
      ++ show (length (pfoSyms obj)) ++ " symbols, "
      ++ show (length (pfoRelas obj)) ++ " relocations, "
      ++ show (length (pfoEh obj)) ++ " eh_frame bytes")
    Left err -> do
      hPutStrLn stderr ("ppc64-ncg: verify failed: " ++ err)
      exitFailure

runChecks :: IO ()
runChecks = do
  results <- mapM runOne allChecks
  let total = length results
      failed = length (filter not results)
  putStrLn ("ppc64-ncg: " ++ show (total - failed) ++ "/" ++ show total ++ " passed")
  if failed /= 0
    then do
      hPutStrLn stderr ("ppc64-ncg: " ++ show failed ++ " FAILURES")
      exitFailure
    else return ()
  where
    runOne :: Check -> IO Bool
    runOne (label, ok) = do
      putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
      return ok
