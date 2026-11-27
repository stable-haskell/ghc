-- SPDX-License-Identifier: Apache-2.0
-- | Strict self-check for 'AArch64NcgJitWx': large-code-model GOT
-- relocations, the JIT W^X page seal, the cache-coherency sequence,
-- and the Mach-O constructor table, plus a canonical word blob
-- container with @VERIFY-OK@\/@VERIFY-REJECT@ file verdicts.
--
-- With no arguments the suite runs and prints @P\/T checks passed@,
-- exiting 0 only when every check passes. @--dump-good PATH@ writes the
-- canonical good blob; with a single file path the blob is verified and
-- the verdict printed (exit 0 either way).
--
-- See Note [AArch64 NCG large-model GOT relocations] in AArch64NcgJitWx.
-- See Note [AArch64 NCG JIT W^X page seal] in AArch64NcgJitWx.
-- See Note [AArch64 NCG mod init funcs] in AArch64NcgJitWx.
module Main (main) where

import qualified Data.ByteString as B
import AArch64NcgJitWx
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.Either (isLeft)
import Data.Word (Word32, Word64)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

-- ------------------------------------------------------------ harness

type Counts = (Int, Int)

bump :: Counts -> Bool -> Counts
bump (p, f) True = (p + 1, f)
bump (p, f) False = (p, f + 1)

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

expectRight :: Counts -> String -> Either String a -> IO (Counts, a)
expectRight ref name r =
  case r of
    Right a -> return (bump ref True, a)
    Left e -> do
      hPutStrLn stderr ("FAIL: " ++ name ++ ": " ++ e)
      exitFailure

-- ------------------------------------------------------------ fixtures

-- | Split bytes into little-endian words.
bytesToWords :: B.ByteString -> Either String [Word32]
bytesToWords bs =
  if B.length bs `mod` 4 /= 0
    then Left "slice9: word split of unaligned bytes"
    else Right (go 0)
  where
    go :: Int -> [Word32]
    go off =
      if off + 4 > B.length bs
        then []
        else
          ( fromIntegral (B.index bs off)
              + (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
              + (fromIntegral (B.index bs (off + 2)) `shiftL` 16)
              + (fromIntegral (B.index bs (off + 3)) `shiftL` 24)
          )
            : go (off + 4)

-- | Join words back to little-endian bytes.
wordsToBytes :: [Word32] -> B.ByteString
wordsToBytes ws = B.concat (map wordOf ws)
  where
    wordOf :: Word32 -> B.ByteString
    wordOf w =
      B.pack
        [ fromIntegral (w .&. 0xFF)
        , fromIntegral ((w `shiftR` 8) .&. 0xFF)
        , fromIntegral ((w `shiftR` 16) .&. 0xFF)
        , fromIntegral ((w `shiftR` 24) .&. 0xFF)
        ]

-- | Split a 64-bit constructor address into two blob words (low, high).
split64 :: Word64 -> [Word32]
split64 w = [fromIntegral (w .&. 0xFFFFFFFF), fromIntegral ((w `shiftR` 32) .&. 0xFFFFFFFF)]

-- | Join two blob words back into a 64-bit address.
join64 :: Word32 -> Word32 -> Word64
join64 lo hi = fromIntegral lo + (fromIntegral hi `shiftL` 32)

-- | Canonical blob words: the four large-model numbers, the four
-- flush-sequence words, one GOT-literal and one LDST128 word, the
-- two page granules, and the two sorted constructor addresses.
goodWords :: Either String [Word32]
goodWords = do
  gotWord <- encLdrGotLiteral 0 12
  qWord <- encLdrQ128 0 1 32
  Right
    ( [ rAarch64GotLdPrel19
      , rAarch64Ldst128AbsLo12Nc
      , machoArm64RelocPointerToGot
      , sModInitFuncPointers
      , encDcCvau 0
      , encIcIvau 0
      , encDsbIsh
      , encIsb
      , gotWord
      , qWord
      , fromIntegral (jitPageBytes JitMacOS)
      , fromIntegral (jitPageBytes JitLinux)
      ]
        ++ split64 0x100004000
        ++ split64 0x100004008
    )

-- | The writable-then-sealed macOS happy path: map, write with the
-- gate open, flush, seal with the gate closed, then branch.
macOSHappyPath :: Either String JitBuffer
macOSHappyPath = do
  mapped <- mapJit JitMacOS 0x100000000 100
  written <- writeJitWord mapped JitWritesOn 0
  flushed <- flushJit written
  sealed <- sealJit flushed JitWritesOff
  _ <- branchToJit sealed
  Right sealed

-- | The Linux happy path needs no write gate.
linuxHappyPath :: Either String JitBuffer
linuxHappyPath = do
  mapped <- mapJit JitLinux 0x200000 8192
  written <- writeJitWord mapped JitWritesOff 8
  flushed <- flushJit written
  sealed <- sealJit flushed JitWritesOff
  _ <- branchToJit sealed
  Right sealed

-- ------------------------------------------------------------ suite

runSuite :: IO ()
runSuite = do
  let ref0 = (0, 0) :: Counts
  -- Regression: exact numbers re-derived from the LLVM and Apple
  -- toolchain headers and pinned against real object dumps.
  ref1 <- ok ref0 "reg-got-ld-prel19" (rAarch64GotLdPrel19 == 309)
  ref2 <- ok ref1 "reg-ldst128" (rAarch64Ldst128AbsLo12Nc == 299)
  ref3 <- ok ref2 "reg-pointer-to-got" (machoArm64RelocPointerToGot == 7)
  ref4 <- ok ref3 "reg-mod-init-type" (sModInitFuncPointers == 0x9)
  ref5 <- ok ref4 "reg-seg-names" (modInitFuncSegName == "__DATA_CONST" && modInitFuncSecName == "__mod_init_func")
  ref6 <- ok ref5 "reg-entry-bytes" (modInitFuncEntryBytes == 8)
  ref7 <- ok ref6 "reg-dc-cvau" (encDcCvau 0 == 0xD50B7B20)
  ref8 <- ok ref7 "reg-ic-ivau" (encIcIvau 0 == 0xD50B7520)
  ref9 <- ok ref8 "reg-dsb-ish" (encDsbIsh == 0xD5033B9F)
  ref10 <- ok ref9 "reg-isb" (encIsb == 0xD5033FDF)
  ref11 <- ok ref10 "reg-flush-seq" (emitFlushSequence 0 == [0xD50B7B20, 0xD50B7520, 0xD5033B9F, 0xD5033FDF])
  ref12 <- ok ref11 "reg-flush-reg" (encDcCvau 5 == 0xD50B7B25 && encIcIvau 16 == 0xD50B7530)
  ref13 <- ok ref12 "reg-page-macos" (jitPageBytes JitMacOS == 16384)
  ref14 <- ok ref13 "reg-page-linux" (jitPageBytes JitLinux == 4096)
  (ref15, roundMac) <- expectRight ref14 "reg-roundup-macos" (roundUpPage JitMacOS 1)
  ref16 <- ok ref15 "reg-roundup-macos-word" (roundMac == 16384)
  (ref17, roundMacFull) <- expectRight ref16 "reg-roundup-macos-full" (roundUpPage JitMacOS 16384)
  ref18 <- ok ref17 "reg-roundup-macos-full-word" (roundMacFull == 16384)
  (ref19, roundMacOver) <- expectRight ref18 "reg-roundup-macos-over" (roundUpPage JitMacOS 16385)
  ref20 <- ok ref19 "reg-roundup-macos-over-word" (roundMacOver == 32768)
  (ref21, roundLin) <- expectRight ref20 "reg-roundup-linux" (roundUpPage JitLinux 4097)
  ref22 <- ok ref21 "reg-roundup-linux-word" (roundLin == 8192)
  ref23 <- ok ref22 "reg-prot-rw" (protForState JitMappedRW == 3)
  ref24 <- ok ref23 "reg-prot-rx" (protForState JitSealedRX == 5)
  ref25 <- ok ref24 "reg-prot-bits" (protRead == 1 && protWrite == 2 && protExec == 4)
  ref26 <- ok ref25 "reg-got-pair" (checkLargeGotPair 309 7 == Right ())
  (ref27, gotWord) <- expectRight ref26 "reg-ldr-got-word" (encLdrGotLiteral 0 12)
  ref28 <- ok ref27 "reg-ldr-got-shape" (gotWord == 0x58000060)
  (ref29, gotNeg) <- expectRight ref28 "reg-ldr-got-neg" (encLdrGotLiteral 16 (-8))
  ref30 <- ok ref29 "reg-ldr-got-neg-word" (gotNeg == 0x58FFFFD0)
  ref31 <- ok ref30 "reg-got-verify" (verifyGotLiteral 0 12 0x58000060 == Right ())
  (ref32, qWord) <- expectRight ref31 "reg-ldrq-word" (encLdrQ128 0 1 32)
  ref33 <- ok ref32 "reg-ldrq-shape" (qWord == 0x3DC00820)
  (ref34, qMax) <- expectRight ref33 "reg-ldrq-max" (encLdrQ128 5 2 65520)
  ref35 <- ok ref34 "reg-ldrq-max-word" (qMax == 0x3DFFFC45)
  ref36 <- ok ref35 "reg-ldst128-verify" (verifyLdst128Lo12 0x100000020 0x3DC00820 == Right ())
  (ref37, relocRec) <- expectRight ref36 "reg-ptgot-enc" (Right (encPointerToGot 16 3))
  ref38 <- ok ref37 "reg-ptgot-fields" (mrType relocRec == 7 && mrPcrel relocRec && mrLength relocRec == 2 && mrExtern relocRec)
  ref39 <- ok ref38 "reg-ptgot-verify" (verifyPointerToGot relocRec == Right ())
  ref40 <- ok ref39 "reg-modinit-sorted" (sortModInitFuncs [0x100004008, 0x100004000] == [0x100004000, 0x100004008])
  ref41 <- ok ref40 "reg-modinit-enc-len" (B.length (encodeModInitFunc [0x100004008, 0x100004000]) == 16)
  (ref42, ctors) <- expectRight ref41 "reg-modinit-verify" (verifyModInitFunc (encodeModInitFunc [0x100004008, 0x100004000]))
  ref43 <- ok ref42 "reg-modinit-order" (ctors == [0x100004000, 0x100004008])
  (ref44, mapped) <- expectRight ref43 "reg-map" (mapJit JitMacOS 0x100000000 100)
  ref45 <- ok ref44 "reg-map-facts" (jbSizeBytes mapped == 16384 && jbState mapped == JitMappedRW && jbFlushed mapped)
  (ref46, sealedMac) <- expectRight ref45 "reg-macos-path" macOSHappyPath
  ref47 <- ok ref46 "reg-macos-sealed" (jbState sealedMac == JitSealedRX)
  (ref48, sealedLin) <- expectRight ref47 "reg-linux-path" linuxHappyPath
  ref49 <- ok ref48 "reg-linux-sealed" (jbState sealedLin == JitSealedRX && jbSizeBytes sealedLin == 8192)
  ref50 <- ok ref49 "reg-magic" (jitWxMagic == B.pack [0x41, 0x41, 0x52, 0x43, 0x48, 0x36, 0x34, 0x39])
  (ref51, gw) <- expectRight ref50 "reg-good-words" goodWords
  ref52 <- ok ref51 "reg-good-count" (length gw == 16)
  ref53 <- ok ref52 "reg-blob-roundtrip" (verifyJitWxBlob (encodeJitWxBlob gw) == Right gw)
  ref54 <- ok ref53 "reg-blob-deterministic" (encodeJitWxBlob gw == encodeJitWxBlob gw)
  -- Positive (+): valid boundary inputs and state transitions.
  (ref55, qMaxD) <- expectRight ref54 "pos-got-max" (checkGotLdPrel19Range 1048572)
  ref56 <- ok ref55 "pos-got-max-word" (qMaxD == 262143)
  (ref57, qMinD) <- expectRight ref56 "pos-got-min" (checkGotLdPrel19Range (-1048576))
  ref58 <- ok ref57 "pos-got-min-word" (qMinD == -262144)
  (ref59, gotMaxW) <- expectRight ref58 "pos-got-max-enc" (encLdrGotLiteral 0 1048572)
  ref60 <- ok ref59 "pos-got-max-enc-word" (gotMaxW == 0x587FFFE0)
  ref61 <- ok ref60 "pos-got-verify-max" (verifyGotLiteral 0 1048572 0x587FFFE0 == Right ())
  (ref62, sc0) <- expectRight ref61 "pos-ldst128-zero" (checkLdst128Off 0)
  ref63 <- ok ref62 "pos-ldst128-zero-word" (sc0 == 0)
  (ref64, scMax) <- expectRight ref63 "pos-ldst128-max" (checkLdst128Off 65520)
  ref65 <- ok ref64 "pos-ldst128-max-word" (scMax == 4095)
  (ref65a, qRound) <- expectRight ref65 "pos-ldst128-roundtrip" (encLdrQ128 3 7 4080)
  ref65b <- ok ref65a "pos-ldst128-lo12" (verifyLdst128Lo12 0x100004FF0 qRound == Right ())
  (ref66, reopened) <- expectRight ref65b "pos-reopen" (reopenJit sealedMac JitWritesOn)
  ref67 <- ok ref66 "pos-reopen-facts" (jbState reopened == JitMappedRW && jbFlushed reopened)
  (ref68, resealed) <- expectRight ref67 "pos-reseal" (sealJit reopened JitWritesOff)
  ref69 <- ok ref68 "pos-reseal-branch" (branchToJit resealed == Right ())
  (ref70, linReopen) <- expectRight ref69 "pos-linux-reopen" (reopenJit sealedLin JitWritesOff)
  ref71 <- ok ref70 "pos-linux-reopen-facts" (jbState linReopen == JitMappedRW)
  ref72 <- ok ref71 "pos-flush-idempotent" (flushJit linReopen == Right linReopen)
  ref73 <- ok ref72 "pos-prot-rw-safe" (checkProtNoWX (protForState JitMappedRW) == Right ())
  ref74 <- ok ref73 "pos-prot-rx-safe" (checkProtNoWX (protForState JitSealedRX) == Right ())
  ref75 <- ok ref74 "pos-prot-rx-only" (checkProtNoWX protRead == Right () && checkProtNoWX (protRead .|. protExec) == Right ())
  (ref76, emptyCtors) <- expectRight ref75 "pos-modinit-empty" (verifyModInitFunc B.empty)
  ref77 <- ok ref76 "pos-modinit-empty-words" (emptyCtors == [])
  ref78 <- ok ref77 "pos-modinit-dup" (verifyModInitFunc (encodeModInitFunc [0x100004000, 0x100004000]) == Right [0x100004000, 0x100004000])
  (ref79, splitBack) <- expectRight ref78 "pos-words-split" (bytesToWords (wordsToBytes gw))
  ref80 <- ok ref79 "pos-words-count" (splitBack == gw)
  ref81 <- ok ref80 "pos-split64-join" (join64 0x00004000 0x00000001 == 0x100004000)
  -- Negative (-): refusal and adversarial inputs.
  ref82 <- okFails ref81 "neg-got-range-hi" (checkGotLdPrel19Range 1048576)
  ref83 <- okFails ref82 "neg-got-range-lo" (checkGotLdPrel19Range (-1048580))
  ref84 <- okFails ref83 "neg-got-unaligned" (checkGotLdPrel19Range 14)
  ref85 <- okFails ref84 "neg-got-rt-reserved" (encLdrGotLiteral 31 12)
  ref86 <- okFails ref85 "neg-got-word-mismatch" (verifyGotLiteral 0 12 0x58000064)
  ref87 <- okFails ref86 "neg-ldst128-unaligned" (checkLdst128Off 8)
  ref88 <- okFails ref87 "neg-ldst128-range" (checkLdst128Off 65536)
  ref89 <- okFails ref88 "neg-ldst128-lo12-align" (verifyLdst128Lo12 0x1005 0x3DC00820)
  ref90 <- okFails ref89 "neg-ldst128-opcode" (verifyLdst128Lo12 0x100000020 0xF9400020)
  ref91 <- okFails ref90 "neg-ldst128-companion" (verifyLdst128Lo12 0x100000020 0x3DC00C20)
  ref92 <- okFails ref91 "neg-large-pair-elf" (checkLargeGotPair 308 7)
  ref93 <- okFails ref92 "neg-large-pair-macho" (checkLargeGotPair 309 6)
  ref94 <- okFails ref93 "neg-ptgot-type" (verifyPointerToGot (relocRec {mrType = 6}))
  ref95 <- okFails ref94 "neg-ptgot-pcrel" (verifyPointerToGot (relocRec {mrPcrel = False}))
  ref96 <- okFails ref95 "neg-ptgot-length" (verifyPointerToGot (relocRec {mrLength = 3}))
  ref97 <- okFails ref96 "neg-ptgot-extern" (verifyPointerToGot (relocRec {mrExtern = False}))
  ref98 <- okFails ref97 "neg-wx-combined" (checkProtNoWX 7)
  ref99 <- okFails ref98 "neg-wx-pair" (checkProtNoWX 6)
  ref100 <- okFails ref99 "neg-write-sealed" (writeJitWord sealedMac JitWritesOn 0)
  ref101 <- okFails ref100 "neg-write-gate" (writeJitWord mapped JitWritesOff 0)
  ref102 <- okFails ref101 "neg-write-bounds" (writeJitWord mapped JitWritesOn 16384)
  ref103 <- okFails ref102 "neg-write-unaligned" (writeJitWord mapped JitWritesOn 2)
  ref104 <- okFails ref103 "neg-seal-unflushed" (writeJitWord mapped JitWritesOn 0 >>= (`sealJit` JitWritesOff))
  ref105 <- okFails ref104 "neg-seal-gate" (flushJit mapped >>= (`sealJit` JitWritesOn))
  ref106 <- okFails ref105 "neg-seal-twice" (sealJit sealedMac JitWritesOff)
  ref107 <- okFails ref106 "neg-branch-writable" (branchToJit mapped)
  let staleSealed =
        JitBuffer
          { jbOs = JitMacOS
          , jbBase = 0x100000000
          , jbSizeBytes = 16384
          , jbState = JitSealedRX
          , jbFlushed = False
          }
  ref108 <- okFails ref107 "neg-branch-unflushed" (branchToJit staleSealed)
  ref109 <- okFails ref108 "neg-map-unaligned" (mapJit JitMacOS 1 100)
  ref110 <- okFails ref109 "neg-map-zero" (mapJit JitLinux 0x200000 0)
  ref111 <- okFails ref110 "neg-map-negative" (roundUpPage JitLinux (-5))
  ref112 <- okFails ref111 "neg-reopen-unsealed" (reopenJit mapped JitWritesOn)
  ref113 <- okFails ref112 "neg-reopen-gate" (reopenJit sealedMac JitWritesOff)
  ref114 <- okFails ref113 "neg-flush-sealed" (flushJit sealedMac)
  ref115 <- okFails ref114 "neg-modinit-size7" (verifyModInitFunc (B.pack [0, 0, 0, 0, 0, 0, 0]))
  ref116 <- okFails ref115 "neg-modinit-size12" (verifyModInitFunc (B.pack (replicate 12 0)))
  ref117 <- okFails ref116 "neg-modinit-order" (verifyModInitFunc (B.append (word64LEof 0x100004008) (word64LEof 0x100004000)))
  ref118 <- okFails ref117 "neg-blob-truncated" (verifyJitWxBlob (B.take 10 (encodeJitWxBlob gw)))
  ref119 <- okFails ref118 "neg-blob-magic" (verifyJitWxBlob (B.pack [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0]))
  ref120 <- okFails ref119 "neg-blob-trailing" (verifyJitWxBlob (B.snoc (encodeJitWxBlob gw) 0))
  ref121 <- okFails ref120 "neg-words-unaligned" (bytesToWords (B.pack [0x01, 0x02, 0x03]))
  let (passed, failed) = ref121
      total = passed + failed
  putStrLn (show passed ++ "/" ++ show total ++ " checks passed")
  if failed == 0 then return () else exitFailure

-- | Local 64-bit little-endian encoder for the unordered-table probe
-- (kept out of the oracle so the negative leg builds its own input).
word64LEof :: Word64 -> B.ByteString
word64LEof w =
  B.pack
    [ fromIntegral (w .&. 0xFF)
    , fromIntegral ((w `shiftR` 8) .&. 0xFF)
    , fromIntegral ((w `shiftR` 16) .&. 0xFF)
    , fromIntegral ((w `shiftR` 24) .&. 0xFF)
    , fromIntegral ((w `shiftR` 32) .&. 0xFF)
    , fromIntegral ((w `shiftR` 40) .&. 0xFF)
    , fromIntegral ((w `shiftR` 48) .&. 0xFF)
    , fromIntegral ((w `shiftR` 56) .&. 0xFF)
    ]

-- ------------------------------------------------------------ CLI

doDump :: String -> IO ()
doDump path =
  case goodWords of
    Right gw -> B.writeFile path (encodeJitWxBlob gw)
    Left e -> do
      hPutStrLn stderr ("FAIL: good-words: " ++ e)
      exitFailure

doVerify :: String -> IO ()
doVerify path = do
  bs <- B.readFile path
  case verifyJitWxBlob bs of
    Right ws -> putStrLn ("VERIFY-OK words=" ++ show (length ws))
    Left e -> putStrLn ("VERIFY-REJECT " ++ e)

usageFail :: IO ()
usageFail = do
  hPutStrLn stderr "usage: AArch64NcgSlice9Check [--dump-good PATH | PATH]"
  exitFailure

main :: IO ()
main = do
  args <- getArgs
  if null args
    then runSuite
    else
      if args == ["--help"]
        then putStrLn "usage: AArch64NcgSlice9Check [--dump-good PATH | PATH]"
        else
          if take 1 args == ["--dump-good"] && length args == 2
            then doDump (concat (drop 1 args))
            else
              if length args == 1
                then doVerify (concat args)
                else usageFail
