-- SPDX-License-Identifier: Apache-2.0
-- | Strict self-check for 'AArch64NcgPeephole': general peephole selection.
--
-- With no arguments the suite runs and prints @P\/T checks passed@,
-- exiting 0 only when every check passes. @--dump-good PATH@ writes the
-- canonical good blob; with a single file path the blob is verified and
-- the verdict printed (exit 0 either way, mirroring the unwind checks).
--
-- See Note [AArch64 NCG general peephole selection] in AArch64NcgPeephole.
module Main (main) where

import AArch64NcgPeephole
import qualified Data.ByteString as B
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.Either (isLeft)
import Data.Word (Word32)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

-- ------------------------------------------------------------ harness

type Counts = (Int, Int)

bump :: Counts -> Bool -> Counts
bump (p, f) True = (p + 1, f)
bump (p, f) False = (p + 1, f + 1)

ok :: Counts -> String -> Bool -> IO Counts
ok ref name cond = do
  if cond then return () else hPutStrLn stderr ("FAIL: " ++ name)
  return (bump ref cond)

okFails :: Counts -> String -> Either String a -> IO Counts
okFails ref name r = do
  if isLeft r
    then return (bump ref True)
    else do
      hPutStrLn stderr ("FAIL (expected failure): " ++ name)
      return (bump ref False)

-- ------------------------------------------------------------ blob container

-- | Magic prefix of the canonical Slice 11 word blob (ASCII "AARCH611").
slMagic :: B.ByteString
slMagic = B.pack [0x41, 0x41, 0x52, 0x43, 0x48, 0x36, 0x31, 0x31]

word32LE :: Word32 -> B.ByteString
word32LE w =
  B.pack
    [ fromIntegral (w .&. 0xFF)
    , fromIntegral ((w `shiftR` 8) .&. 0xFF)
    , fromIntegral ((w `shiftR` 16) .&. 0xFF)
    , fromIntegral ((w `shiftR` 24) .&. 0xFF)
    ]

readU32LE :: B.ByteString -> Int -> Either String Word32
readU32LE bs off = do
  b0 <- byteAt bs off
  b1 <- byteAt bs (off + 1)
  b2 <- byteAt bs (off + 2)
  b3 <- byteAt bs (off + 3)
  Right
    ( fromIntegral b0
        + (fromIntegral b1 `shiftL` 8)
        + (fromIntegral b2 `shiftL` 16)
        + (fromIntegral b3 `shiftL` 24)
    )

byteAt :: B.ByteString -> Int -> Either String Int
byteAt bs off =
  if off < 0 || off >= B.length bs
    then Left "peephole-blob: read out of range"
    else Right (fromIntegral (B.index bs off))

-- | Encode words as @magic <> countLE32 <> wordsLE32@.
encodeSlBlob :: [Word32] -> B.ByteString
encodeSlBlob ws =
  B.concat [slMagic, word32LE (fromIntegral (length ws)), B.concat (map word32LE ws)]

-- | Verify a blob header and decode its words.
verifySlBlob :: B.ByteString -> Either String [Word32]
verifySlBlob bs = do
  if B.length bs < 12
    then Left "peephole-blob: truncated header"
    else Right ()
  if B.take 8 bs /= slMagic
    then Left "peephole-blob: bad magic"
    else Right ()
  n <- readU32LE bs 8
  if n > 1024
    then Left "peephole-blob: word count out of range"
    else Right ()
  let want = 12 + 4 * fromIntegral n
  if B.length bs /= want
    then Left "peephole-blob: trailing bytes or truncation"
    else Right ()
  mapM (readU32LE bs) [12 + 4 * i | i <- [0 .. fromIntegral n - 1]]

-- ------------------------------------------------------------ fixtures

-- Toolchain-pinned words: @clang -arch arm64@ + @otool -t@ on the Slice
-- 11 reference feed (@mov x0, x0@, @cmp x9, #0@, @cbz x9@, @str@
-- pairs, @stp@, @ldr@ pairs, @ldp@).

-- | @mov x0, x0@ (@ORR X0, XZR, X0@: redundant self-move).
nopMov0, nopMov5, cmpX9Zero, bEq, cmpX10Zero, bNe, cbzX9, cbnzX10 :: Word32
nopMov0 = 0xAA0003E0
nopMov5 = 0xAA0503E5
cmpX9Zero = 0xF100013F
bEq = 0x54000000
cmpX10Zero = 0xF100015F
bNe = 0x54000001
cbzX9 = 0xB4000009
cbnzX10 = 0xB500000A

-- | @str x0, [sp, #16]@, @str x1, [sp, #24]@ and their fusion.
strX0Sp16, strX1Sp24, stpX0X1Sp16 :: Word32
strX0Sp16 = 0xF9000BE0
strX1Sp24 = 0xF9000FE1
stpX0X1Sp16 = 0xA90107E0

-- | @ldr x2, [sp, #32]@, @ldr x3, [sp, #40]@ and their fusion.
ldrX2Sp32, ldrX3Sp40, ldpX2X3Sp32 :: Word32
ldrX2Sp32 = 0xF94013E2
ldrX3Sp40 = 0xF94017E3
ldpX2X3Sp32 = 0xA9420FE2

-- | @CMP X9, #1@: nonzero immediates never fuse.
cmpX9One :: Word32
cmpX9One = 0xF100053F

-- | @B.EQ@ with a real (nonzero) linked displacement: never fused.
bEqLinked :: Word32
bEqLinked = 0x54000180

-- | @CMP X9, X10@: register compares never fuse.
cmpRegX9X10 :: Word32
cmpRegX9X10 = 0xEB0A013F

-- | @NOP@: passes through every rule untouched.
nopWord :: Word32
nopWord = 0xD503201F

-- | @MOVZ X0, #1@: passes through untouched.
movzWord :: Word32
movzWord = 0xD2800020

-- | @STR X1, [X2, #24]@: mismatched base for the @SP@ pair.
strX1X2_24 :: Word32
strX1X2_24 = 0xF9000C41

-- | @STR X2, [SP, #32]@: gapped offset for the @#16@ pair.
strX2Sp32 :: Word32
strX2Sp32 = 0xF90013E2

-- | @STR X0, [SP, #504]@ and @STR X1, [SP, #512]@: encodable as @STR@
-- but out of the @STP@ signed 7-bit field.
strX0Sp504, strX1Sp512 :: Word32
strX0Sp504 = 0xF9000FE0
strX1Sp512 = 0xF90103E1

-- | @B.LT@ placeholder: never consumed by the zero-compare fusion.
bLt :: Word32
bLt = 0x5400000B

-- | Local @STR Xt, [Xn, #off]@ oracle mirroring
-- @Arm64MstgCodegen.encStr64@, for sweeping offsets the fixed goldens
-- above do not cover.
strLike :: Word32 -> Word32 -> Int -> Word32
strLike rt rn off =
  0xF9000000
    .|. (((fromIntegral off `div` 8) .&. 0xFFF) `shiftL` 10)
    .|. ((rn .&. 0x1F) `shiftL` 5)
    .|. (rt .&. 0x1F)

-- | @STR X5, [X5, #0]@ and @STR X6, [X5, #8]@: base overlap outside @SP@.
strX5X5_0, strX6X5_8 :: Word32
strX5X5_0 = 0xF90000A5
strX6X5_8 = 0xF90004A6

-- | @ORR X1, XZR, X0@: moves across registers, never a nop.
orrX1X0 :: Word32
orrX1X0 = 0xAA0003E1

-- | Representative straight-line probe streams.
probeStreams :: [[Word32]]
probeStreams =
  [ [nopMov0]
  , [nopMov5, nopMov0]
  , [cmpX9Zero, bEq]
  , [cmpX10Zero, bNe]
  , [strX0Sp16, strX1Sp24]
  , [ldrX2Sp32, ldrX3Sp40]
  ]

-- | Mixed stream exercising all three rules at once: 7 words in, 3 out
-- (@STP@, @CBZ@, @LDP@).
mixedStream :: [Word32]
mixedStream = [strX0Sp16, strX1Sp24, nopMov0, cmpX9Zero, bEq, ldrX2Sp32, ldrX3Sp40]

-- | Canonical words: the fused outputs of the probe streams plus the
-- mixed stream.
goodWords :: [Word32]
goodWords = concatMap peepholeWords probeStreams ++ peepholeWords mixedStream

-- | Offsets swept by the positive leg (fusable interior plus edges).
sweepOffs :: [Int]
sweepOffs = [0, 8, 16, 24, 64, 256, 488, 496]

-- | Registers swept by the decode round-trip leg.
sweepRegs :: [Word32]
sweepRegs = [0, 1, 9, 12, 30]

-- ------------------------------------------------------------ suite

runSuite :: IO ()
runSuite = do
  let ref0 = (0, 0) :: Counts
  -- Regression: exact toolchain-pinned words and fusion decisions.
  ref1 <- ok ref0 "reg-nop-mov0" (isNopMove nopMov0)
  ref2 <- ok ref1 "reg-nop-mov5" (isNopMove nopMov5)
  ref3 <- ok ref2 "reg-not-nop-cross-reg" (not (isNopMove orrX1X0))
  ref4 <- ok ref3 "reg-not-nop-opcode" (not (isNopMove nopWord))
  ref5 <- ok ref4 "reg-not-nop-movz" (not (isNopMove movzWord))
  ref6 <-
    ok
      ref5
      "reg-fuse-cbz"
      (fuseCmpZeroBranch cmpX9Zero bEq == Right cbzX9)
  ref7 <-
    ok
      ref6
      "reg-fuse-cbnz"
      (fuseCmpZeroBranch cmpX10Zero bNe == Right cbnzX10)
  ref8 <-
    ok
      ref7
      "reg-fuse-stp"
      (fuseStpPair strX0Sp16 strX1Sp24 == Right stpX0X1Sp16)
  ref9 <-
    ok
      ref8
      "reg-fuse-ldp"
      (fuseLdpPair ldrX2Sp32 ldrX3Sp40 == Right ldpX2X3Sp32)
  ref10 <-
    ok
      ref9
      "reg-drop-nops"
      (dropNopMoves [nopMov0, movzWord, nopMov5] == [movzWord])
  ref11 <-
    ok
      ref10
      "reg-peephole-mixed"
      (peepholeWords mixedStream == [stpX0X1Sp16, cbzX9, ldpX2X3Sp32])
  ref12 <- ok ref11 "reg-savings-mixed" (peepholeSavings mixedStream == 4)
  ref13 <-
    ok
      ref12
      "reg-enc-stp"
      (encStpOff64 0 1 31 16 == stpX0X1Sp16)
  ref14 <-
    ok
      ref13
      "reg-enc-ldp"
      (encLdpOff64 2 3 31 32 == ldpX2X3Sp32)
  -- Positive (+): savings, idempotence, decode round-trips, boundaries.
  ref15 <- ok ref14 "pos-savings-empty" (peepholeSavings [] == 0)
  ref16 <- ok ref15 "pos-savings-single-nop" (peepholeSavings [nopMov0] == 1)
  ref17 <-
    ok
      ref16
      "pos-savings-nonneg"
      (all (\ws -> peepholeSavings ws >= 0) (mixedStream : probeStreams))
  ref18 <-
    ok
      ref17
      "pos-idempotent"
      (all (\ws -> peepholeWords (peepholeWords ws) == peepholeWords ws) (mixedStream : probeStreams))
  ref19 <-
    ok
      ref18
      "pos-passthrough"
      (peepholeWords [movzWord, nopWord] == [movzWord, nopWord])
  ref20 <-
    ok
      ref19
      "pos-decode-stp-sweep"
      ( all
          (\off -> decodeStpOff (encStpOff64 4 9 31 off) == Right (4, 9, 31, off))
          sweepOffs
      )
  ref21 <-
    ok
      ref20
      "pos-decode-ldp-sweep"
      ( all
          (\off -> decodeLdpOff (encLdpOff64 2 3 31 off) == Right (2, 3, 31, off))
          sweepOffs
      )
  ref22 <-
    ok
      ref21
      "pos-decode-reg-sweep"
      ( all
          (\r -> decodeStpOff (encStpOff64 (fromIntegral r) (fromIntegral (r + 1)) 31 64) == Right (fromIntegral r, fromIntegral (r + 1), 31, 64))
          sweepRegs
      )
  ref23 <-
    ok
      ref22
      "pos-decode-fused"
      (decodeStpOff stpX0X1Sp16 == Right (0, 1, 31, 16))
  ref24 <-
    ok
      ref23
      "pos-decode-fused-ldp"
      (decodeLdpOff ldpX2X3Sp32 == Right (2, 3, 31, 32))
  ref25 <-
    ok
      ref24
      "pos-fuse-max-edge"
      (fuseStpPair (strLike 4 31 488) (strLike 5 31 496) == Right (encStpOff64 4 5 31 488))
  ref26 <- ok ref25 "pos-blob-roundtrip" (verifySlBlob (encodeSlBlob goodWords) == Right goodWords)
  ref27 <- ok ref26 "pos-blob-deterministic" (encodeSlBlob goodWords == encodeSlBlob goodWords)
  -- Negative (-): non-fusable shapes and blobs fail closed.
  ref28 <- okFails ref27 "neg-fuse-linked-offset" (fuseCmpZeroBranch cmpX9Zero bEqLinked)
  ref29 <- okFails ref28 "neg-fuse-nonzero-imm" (fuseCmpZeroBranch cmpX9One bEq)
  ref30 <- okFails ref29 "neg-fuse-reg-cmp" (fuseCmpZeroBranch cmpRegX9X10 bNe)
  ref31 <- okFails ref30 "neg-fuse-wrong-cond" (fuseCmpZeroBranch cmpX9Zero bLt)
  ref32 <-
    ok
      ref31
      "neg-fuse-swapped-order"
      (peepholeWords [bEq, cmpX9Zero] == [bEq, cmpX9Zero])
  ref33 <- okFails ref32 "neg-fuse-base-mismatch" (fuseStpPair strX0Sp16 strX1X2_24)
  ref34 <- okFails ref33 "neg-fuse-gap" (fuseStpPair strX0Sp16 strX2Sp32)
  ref35 <- okFails ref34 "neg-fuse-out-of-range" (fuseStpPair strX0Sp504 strX1Sp512)
  ref36 <- okFails ref35 "neg-fuse-same-reg" (fuseStpPair strX0Sp16 strX0Sp16)
  ref37 <- okFails ref36 "neg-fuse-base-overlap" (fuseStpPair strX5X5_0 strX6X5_8)
  ref38 <- okFails ref37 "neg-fuse-ldr-into-stp" (fuseStpPair ldrX2Sp32 ldrX3Sp40)
  ref39 <- okFails ref38 "neg-fuse-stp-into-ldp" (fuseLdpPair strX0Sp16 strX1Sp24)
  ref40 <- okFails ref39 "neg-fuse-nop-pair" (fuseStpPair nopWord movzWord)
  ref41 <- okFails ref40 "neg-decode-stp-of-ldr" (decodeStpOff ldrX2Sp32)
  ref42 <- okFails ref41 "neg-decode-ldp-of-stp" (decodeLdpOff stpX0X1Sp16)
  ref43 <- okFails ref42 "neg-decode-stp-of-nop" (decodeStpOff nopWord)
  ref44 <-
    okFails
      ref43
      "neg-blob-truncated"
      (verifySlBlob (B.take 10 (encodeSlBlob goodWords)))
  ref45 <-
    okFails
      ref44
      "neg-blob-magic"
      (verifySlBlob (B.pack [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0]))
  ref46 <-
    okFails
      ref45
      "neg-blob-trailing"
      (verifySlBlob (B.snoc (encodeSlBlob goodWords) 0))
  ref47 <-
    okFails
      ref46
      "neg-blob-count-range"
      (verifySlBlob (B.concat [slMagic, word32LE 1025]))
  let (passed, failed) = ref47
      total = passed + failed
  putStrLn (show passed ++ "/" ++ show total ++ " checks passed")
  if failed == 0 then return () else exitFailure

-- ------------------------------------------------------------ CLI

doDump :: String -> IO ()
doDump path = B.writeFile path (encodeSlBlob goodWords)

doVerify :: String -> IO ()
doVerify path = do
  bs <- B.readFile path
  case verifySlBlob bs of
    Right ws -> putStrLn ("VERIFY-OK words=" ++ show (length ws))
    Left e -> putStrLn ("VERIFY-REJECT " ++ e)

usageFail :: IO ()
usageFail = do
  hPutStrLn stderr "usage: AArch64NcgSlice11Check [--dump-good PATH | PATH]"
  exitFailure

main :: IO ()
main = do
  args <- getArgs
  if null args
    then runSuite
    else
      if args == ["--help"]
        then putStrLn "usage: AArch64NcgSlice11Check [--dump-good PATH | PATH]"
        else
          if take 1 args == ["--dump-good"] && length args == 2
            then doDump (concat (drop 1 args))
            else
              if length args == 1
                then doVerify (concat args)
                else usageFail
