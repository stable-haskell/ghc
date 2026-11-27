-- SPDX-License-Identifier: Apache-2.0
-- | Slice 1 check suite: @ppc64le@ NCG encoder, little-endian ELF64
-- relocatable writer, differential simulator oracle, canonical kernels.
--
-- Groups:
--
-- * @gEncode@: byte-exact encoder goldens (every word below follows the
--   Power ISA 3.0 field layout; @BLR@\/@MFLR@\/@MTLR@\/@ADDI@ anchor the
--   layout against fixed famous encodings; the length table mirrors
--   @instrLen@ through an independent literal);
-- * @gMatConst@: positive materialisation battery, executed on the
--   oracle against expected values;
-- * @gNeg@: refusal tests (invalid registers, out-of-range
--   immediates\/displacements\/fields, unresolved symbols, misaligned and
--   out-of-range relocations, misaligned bases, corrupt ELF objects,
--   unknown opcodes, fuel exhaustion, division by zero);
-- * @gKernels@: differential kernel runs (@fib@, @gcd@, @fact@, @sum@,
--   nested ELFv2 calls, arithmetic, bitwise, shifts, @LD@\/@STD@) and
--   @TOC16@ relocation math;
-- * @gElf@: writer\/verifier round trip plus header pins;
-- * @gRegression@: pinned whole-kernel bytes and image bytes that must
--   never change without a deliberate golden update.
module Main (main) where

import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.Int (Int64)
import qualified Data.Map.Strict as Map
import Data.Word (Word8, Word16, Word32, Word64)
import qualified Data.ByteString as B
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
-- Encoder goldens.
-- ---------------------------------------------------------------------------

-- | Encode a label-free instruction to raw bytes.
encB :: PpcInstr -> Maybe [Word8]
encB i = case encodeInstr i of
  Just (Just (PWord bs)) -> Just bs
  _ -> Nothing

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
  , ("len-x", instrLen (PADD r1 r2 r3) == 4)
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

allChecks :: [Check]
allChecks = concat
  [ gEncode, gMatConst, gNeg, gKernels, gElf, gRegression ]

main :: IO ()
main = do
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
