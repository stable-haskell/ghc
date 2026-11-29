-- SPDX-License-Identifier: Apache-2.0
-- | Strict self-check for 'AArch64NcgMovOpt': minimal @MOVZ@\/@MOVK@
-- immediate materialization.
--
-- With no arguments the suite runs and prints @P\/T checks passed@,
-- exiting 0 only when every check passes. @--dump-good PATH@ writes the
-- canonical good blob; with a single file path the blob is verified and
-- the verdict printed (exit 0 either way, mirroring the unwind checks).
--
-- See Note [AArch64 NCG minimal MOVZ\/MOVK materialization] in
-- AArch64NcgMovOpt.
module Main (main) where

import AArch64NcgMovOpt
import qualified Data.ByteString as B
import Data.Bits (shiftL, shiftR, (.&.))
import Data.Either (isLeft)
import Data.Word (Word32, Word64, Word8)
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

-- | Magic prefix of the canonical Slice 10 word blob (ASCII "AARCH610").
slMagic :: B.ByteString
slMagic = B.pack [0x41, 0x41, 0x52, 0x43, 0x48, 0x36, 0x31, 0x30]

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

byteAt :: B.ByteString -> Int -> Either String Word8
byteAt bs off =
  if off < 0 || off >= B.length bs
    then Left "movopt-blob: read out of range"
    else Right (B.index bs off)

-- | Encode words as @magic <> countLE32 <> wordsLE32@.
encodeSlBlob :: [Word32] -> B.ByteString
encodeSlBlob ws =
  B.concat [slMagic, word32LE (fromIntegral (length ws)), B.concat (map word32LE ws)]

-- | Verify a blob header and decode its words.
verifySlBlob :: B.ByteString -> Either String [Word32]
verifySlBlob bs = do
  if B.length bs < 12
    then Left "movopt-blob: truncated header"
    else Right ()
  if B.take 8 bs /= slMagic
    then Left "movopt-blob: bad magic"
    else Right ()
  n <- readU32LE bs 8
  if n > 1024
    then Left "movopt-blob: word count out of range"
    else Right ()
  let want = 12 + 4 * fromIntegral n
  if B.length bs /= want
    then Left "movopt-blob: trailing bytes or truncation"
    else Right ()
  mapM (readU32LE bs) [12 + 4 * i | i <- [0 .. fromIntegral n - 1]]

-- ------------------------------------------------------------ fixtures

-- | Probe vector: (register, value) pairs spanning zero, every
-- single-half-word position, two-half-word values, and dense values.
-- Every golden below is pinned against @clang -arch arm64@ (@otool -t@).
probeVec :: [(Word8, Word64)]
probeVec =
  [ (0, 0x0)
  , (0, 0x1)
  , (0, 0xFFFF)
  , (0, 0x10000)
  , (9, 0x123400000000)
  , (0, 0x5678000000000000)
  , (10, 0xABCD0000)
  , (0, 0xFFFFFFFF)
  , (5, 0x100000000)
  , (0, 0xFFFFFFFFFFFFFFFF)
  , (0, 0x123456789ABCDEF0)
  ]

-- | Canonical words: the minimal sequences of 'probeVec', concatenated.
goodWords :: [Word32]
goodWords = concatMap (uncurry movU64Words) probeVec

-- | Values decoded back in the positive sweep (boundaries plus a
-- closure-header-shaped value and @maxBound@).
sweepVals :: [Word64]
sweepVals =
  [ 0x0
  , 0x1
  , 0xFF
  , 0xFFFF
  , 0x10000
  , 0xFFFFFF
  , 0xFFFFFFFF
  , 0x100000000
  , 0x100000001
  , 0x0100000000000001
  , 0x123456789ABCDEF0
  , 0xFFFFFFFFFFFFFFFF
  ]

-- ------------------------------------------------------------ suite

runSuite :: IO ()
runSuite = do
  let ref0 = (0, 0) :: Counts
  -- Regression: exact words, re-derived from the ARM ARM field layout
  -- and pinned against the Apple toolchain disassembly.
  ref1 <- ok ref0 "reg-movz-zero" (movU64Words 0 0x0 == [0xD2800000])
  ref2 <- ok ref1 "reg-movz-one" (movU64Words 0 0x1 == [0xD2800020])
  ref3 <- ok ref2 "reg-movz-ffff" (movU64Words 0 0xFFFF == [0xD29FFFE0])
  ref4 <- ok ref3 "reg-movz-hw1" (movU64Words 0 0x10000 == [0xD2A00020])
  ref5 <- ok ref4 "reg-movz-hw2" (movU64Words 9 0x123400000000 == [0xD2C24689])
  ref6 <- ok ref5 "reg-movz-hw3" (movU64Words 0 0x5678000000000000 == [0xD2EACF00])
  ref7 <- ok ref6 "reg-movz-hw1abcd" (movU64Words 10 0xABCD0000 == [0xD2B579AA])
  ref8 <-
    ok
      ref7
      "reg-dense"
      ( movU64Words 0 0x123456789ABCDEF0
          == [0xD29BDE00, 0xF2B35780, 0xF2CACF00, 0xF2E24680]
      )
  ref9 <-
    ok
      ref8
      "reg-allones"
      ( movU64Words 0 0xFFFFFFFFFFFFFFFF
          == [0xD29FFFE0, 0xF2BFFFE0, 0xF2DFFFE0, 0xF2FFFFE0]
      )
  ref10 <-
    ok
      ref9
      "reg-twohalf"
      (movU64Words 0 0xFFFFFFFF == [0xD29FFFE0, 0xF2BFFFE0])
  ref11 <- ok ref10 "reg-hw2single" (movU64Words 5 0x100000000 == [0xD2C00025])
  ref12 <-
    ok
      ref11
      "reg-legacy-shape"
      ( legacyMovU64Words 0 0x1
          == [0xD2800020, 0xF2A00000, 0xF2C00000, 0xF2E00000]
      )
  -- Positive (+): word counts, strict improvement, decode round-trips.
  ref13 <- ok ref12 "pos-count-zero" (movU64WordCount 0x0 == 1)
  ref14 <- ok ref13 "pos-count-one" (movU64WordCount 0x1 == 1)
  ref15 <- ok ref14 "pos-count-hw1" (movU64WordCount 0x10000 == 1)
  ref16 <- ok ref15 "pos-count-hw2" (movU64WordCount 0x123400000000 == 1)
  ref17 <- ok ref16 "pos-count-hw3" (movU64WordCount 0x5678000000000000 == 1)
  ref18 <- ok ref17 "pos-count-twohalf" (movU64WordCount 0xFFFFFFFF == 2)
  ref19 <- ok ref18 "pos-count-dense" (movU64WordCount 0x123456789ABCDEF0 == 4)
  ref20 <- ok ref19 "pos-count-max" (movU64WordCount 0xFFFFFFFFFFFFFFFF == 4)
  ref21 <-
    ok
      ref20
      "pos-count-fn-agrees"
      (all (\v -> movU64WordCount v == length (movU64Words 3 v)) sweepVals)
  ref22 <-
    ok
      ref21
      "pos-strict-improvement"
      ( all
          (\(r, v) -> length (movU64Words r v) < length (legacyMovU64Words r v))
          (filter (\(_, v) -> movU64WordCount v < 4) probeVec)
      )
  ref23 <-
    ok
      ref22
      "pos-never-worse"
      ( all
          (\(r, v) -> length (movU64Words r v) <= length (legacyMovU64Words r v))
          probeVec
      )
  ref24 <-
    ok
      ref23
      "pos-decode-new"
      (all (\v -> decodeMovU64 (movU64Words 7 v) == Right v) sweepVals)
  ref25 <-
    ok
      ref24
      "pos-decode-legacy"
      ( all
          (\v -> decodeMovU64 (legacyMovU64Words 7 v) == Right v)
          [0x0, 0x1, 0xFFFFFFFF, 0x123456789ABCDEF0, 0xFFFFFFFFFFFFFFFF]
      )
  ref26 <-
    ok
      ref25
      "pos-decode-cross-reg"
      (all (\(r, v) -> decodeMovU64 (movU64Words r v) == Right v) probeVec)
  ref27 <- ok ref26 "pos-blob-roundtrip" (verifySlBlob (encodeSlBlob goodWords) == Right goodWords)
  ref28 <- ok ref27 "pos-blob-deterministic" (encodeSlBlob goodWords == encodeSlBlob goodWords)
  -- Negative (-): malformed sequences and blobs fail closed.
  ref29 <- okFails ref28 "neg-decode-empty" (decodeMovU64 [])
  ref30 <- okFails ref29 "neg-decode-leading-movk" (decodeMovU64 [0xF2A00020])
  ref31 <-
    okFails
      ref30
      "neg-decode-second-movz"
      (decodeMovU64 [0xD2800020, 0xD2A00020])
  ref32 <-
    okFails
      ref31
      "neg-decode-rd-change"
      (decodeMovU64 [0xD2800020, 0xF2A00021])
  ref33 <- okFails ref32 "neg-decode-movn" (decodeMovU64 [0x92800020])
  ref34 <- okFails ref33 "neg-decode-reserved-opc" (decodeMovU64 [0xA2800020])
  ref35 <- okFails ref34 "neg-decode-nop" (decodeMovU64 [0xD503201F])
  ref36 <- okFails ref35 "neg-decode-w32" (decodeMovU64 [0x52800020])
  ref37 <-
    okFails
      ref36
      "neg-blob-truncated"
      (verifySlBlob (B.take 10 (encodeSlBlob goodWords)))
  ref38 <-
    okFails
      ref37
      "neg-blob-magic"
      (verifySlBlob (B.pack [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0]))
  ref39 <-
    okFails
      ref38
      "neg-blob-trailing"
      (verifySlBlob (B.snoc (encodeSlBlob goodWords) 0))
  ref40 <-
    okFails
      ref39
      "neg-blob-count-range"
      (verifySlBlob (B.concat [slMagic, word32LE 1025]))
  let (passed, failed) = ref40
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
  hPutStrLn stderr "usage: AArch64NcgSlice10Check [--dump-good PATH | PATH]"
  exitFailure

main :: IO ()
main = do
  args <- getArgs
  if null args
    then runSuite
    else
      if args == ["--help"]
        then putStrLn "usage: AArch64NcgSlice10Check [--dump-good PATH | PATH]"
        else
          if take 1 args == ["--dump-good"] && length args == 2
            then doDump (concat (drop 1 args))
            else
              if length args == 1
                then doVerify (concat args)
                else usageFail
