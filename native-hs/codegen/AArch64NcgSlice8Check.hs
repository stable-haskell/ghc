-- SPDX-License-Identifier: Apache-2.0
-- | Strict self-check for 'AArch64NcgPacBti': ARMv8.3 pointer-authentication
-- and ARMv8.5 BTI hint words, A-key versus B-key pairing, the
-- @DW_CFA_AARCH64_negate_ra_state@ signed-frame marker, ELF64
-- @.note.gnu.property@ records, and Darwin chained-fixup GOT pointers,
-- plus a canonical word blob container with @VERIFY-OK@\/@VERIFY-REJECT@
-- file verdicts.
--
-- With no arguments the suite runs and prints @P\/T checks passed@,
-- exiting 0 only when every check passes. @--dump-good PATH@ writes the
-- canonical good blob; with a single file path the blob is verified and
-- the verdict printed (exit 0 either way).
--
-- See Note [AArch64 NCG PAC and BTI signing] in AArch64NcgPacBti.
-- See Note [AArch64 NCG GNU property notes] in AArch64NcgPacBti.
-- See Note [AArch64 NCG chained fixups] in AArch64NcgPacBti.
module Main (main) where

import qualified Data.ByteString as B
import AArch64NcgPacBti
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

-- | Canonical signed-frame CFA bytes: @def_cfa x29+30@ then the
-- @negate_ra_state@ marker.
signedCfa :: B.ByteString
signedCfa = B.pack [0x0C, 0x1D, 0x1E, dwCfaAarch64NegateRaState]

-- | Canonical unsigned-frame CFA bytes: @def_cfa sp+0@, no marker.
unsignedCfa :: B.ByteString
unsignedCfa = B.pack [0x0C, 0x1F, 0x00]

-- | Split bytes into little-endian words (the note body is 8-aligned,
-- so a 40-byte body always splits cleanly).
bytesToWords :: B.ByteString -> Either String [Word32]
bytesToWords bs =
  if B.length bs `mod` 4 /= 0
    then Left "slice8: word split of unaligned bytes"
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

-- | Split a 64-bit chained word into two blob words (low, high).
split64 :: Word64 -> [Word32]
split64 w = [fromIntegral (w .&. 0xFFFFFFFF), fromIntegral ((w `shiftR` 32) .&. 0xFFFFFFFF)]

-- | Join two blob words back into a 64-bit chained word.
join64 :: Word32 -> Word32 -> Word64
join64 lo hi = fromIntegral lo + (fromIntegral hi `shiftL` 32)

-- | Canonical blob words: six PAC\/AUTH\/RET words, four BTI words,
-- the ten words of the @BTI|PAC@ property note, and the four words of
-- a rebase plus a bind chained pointer.
goodWords :: Either String [Word32]
goodWords = do
  noteBytes <- encodeNoteGnuProperty (gnuPropertyFeatureBti .|. gnuPropertyFeaturePac)
  noteWords <- bytesToWords noteBytes
  rebaseW <- encodeChainedPtr (ChainedRebase {cfTarget = 0x100004000})
  bindW <- encodeChainedPtr (ChainedBind {cfOrdinal = 5, cfAddend = 16})
  Right
    ( [ encPacIasp
      , encPacIbsp
      , encAutIasp
      , encAutIbsp
      , encRetaa
      , encRetab
      , encBti BtiNone
      , encBti BtiC
      , encBti BtiJ
      , encBti BtiJc
      ]
        ++ noteWords
        ++ split64 rebaseW
        ++ split64 bindW
    )

-- ------------------------------------------------------------ suite

runSuite :: IO ()
runSuite = do
  let ref0 = (0, 0) :: Counts
  -- Regression: exact words re-derived from the ARM ARM field layout
  -- and pinned against the Apple/LLVM toolchain section dumps.
  ref1 <- ok ref0 "reg-paciasp" (encPacIasp == 0xD503233F)
  ref2 <- ok ref1 "reg-pacibsp" (encPacIbsp == 0xD503237F)
  ref3 <- ok ref2 "reg-autiasp" (encAutIasp == 0xD50323BF)
  ref4 <- ok ref3 "reg-autibsp" (encAutIbsp == 0xD50323FF)
  ref5 <- ok ref4 "reg-retaa" (encRetaa == 0xD65F0BFF)
  ref6 <- ok ref5 "reg-retab" (encRetab == 0xD65F0FFF)
  ref7 <- ok ref6 "reg-bti-none" (encBti BtiNone == 0xD503241F)
  ref8 <- ok ref7 "reg-bti-c" (encBti BtiC == 0xD503245F)
  ref9 <- ok ref8 "reg-bti-j" (encBti BtiJ == 0xD503249F)
  ref10 <- ok ref9 "reg-bti-jc" (encBti BtiJc == 0xD50324DF)
  (ref11, btiNone) <- expectRight ref10 "reg-dec-bti-none" (decodeBti 0xD503241F)
  ref12 <- ok ref11 "reg-dec-bti-none-word" (btiNone == BtiNone)
  (ref13, btiJc) <- expectRight ref12 "reg-dec-bti-jc" (decodeBti 0xD50324DF)
  ref14 <- ok ref13 "reg-dec-bti-jc-word" (btiJc == BtiJc)
  ref15 <- ok ref14 "reg-negate-ra-state" (dwCfaAarch64NegateRaState == 0x2d)
  ref16 <- ok ref15 "reg-frame-signed" (checkSignedFrameCfa True signedCfa == Right ())
  ref17 <- ok ref16 "reg-frame-unsigned" (checkSignedFrameCfa False unsignedCfa == Right ())
  ref18 <- ok ref17 "reg-pt-gnu-property" (ptGnuProperty == 0x6474E550)
  ref19 <- ok ref18 "reg-sht-note" (shtNote == 7)
  ref20 <- ok ref19 "reg-nt-type0" (ntGnuPropertyType0 == 5)
  ref21 <- ok ref20 "reg-feature-and" (gnuPropertyAarch64Feature1And == 0xC0000000)
  ref22 <- ok ref21 "reg-feature-bits" (gnuPropertyFeatureBti == 0x1 && gnuPropertyFeaturePac == 0x2)
  ref23 <- ok ref22 "reg-note-align" (noteGnuPropertyAlign == 8)
  (ref24, noteBoth) <- expectRight ref23 "reg-note-enc" (encodeNoteGnuProperty 0x3)
  ref25 <- ok ref24 "reg-note-len" (B.length noteBoth == 40)
  ref26 <- ok ref25 "reg-note-aligned" (B.length noteBoth `mod` 8 == 0)
  ref27 <- ok ref26 "reg-note-header" (B.take 12 noteBoth == B.pack [0x04, 0x00, 0x00, 0x00, 0x10, 0x00, 0x00, 0x00, 0x05, 0x00, 0x00, 0x00])
  ref28 <- ok ref27 "reg-note-name" (B.take 8 (B.drop 12 noteBoth) == B.pack [0x47, 0x4E, 0x55, 0x00, 0x00, 0x00, 0x00, 0x00])
  ref29 <- ok ref28 "reg-note-desc" (B.take 16 (B.drop 20 noteBoth) == B.pack [0x00, 0x00, 0x00, 0xC0, 0x04, 0x00, 0x00, 0x00, 0x03, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00])
  (ref30, flagsBoth) <- expectRight ref29 "reg-note-dec" (verifyNoteGnuProperty noteBoth)
  ref31 <- ok ref30 "reg-note-flags" (flagsBoth == 0x3)
  ref32 <- ok ref31 "reg-lc-chained" (lcDyldChainedFixups == 0x80000034)
  ref33 <- ok ref32 "reg-sec-names" (authStubsSegName == "__TEXT" && authStubsSecName == "__auth_stubs" && arm64StubsSecName == "__stubs" && gotSecName == "__got")
  ref34 <- ok ref33 "reg-got-shape" (gotEntryBytes == 8 && maxBindOrdinal == 0xFFFFFF)
  (ref35, rebaseW) <- expectRight ref34 "reg-rebase-enc" (encodeChainedPtr (ChainedRebase {cfTarget = 0x100004000}))
  ref36 <- ok ref35 "reg-rebase-word" (rebaseW == 0x100004000)
  (ref37, bindW) <- expectRight ref36 "reg-bind-enc" (encodeChainedPtr (ChainedBind {cfOrdinal = 5, cfAddend = 16}))
  ref38 <- ok ref37 "reg-bind-word" (bindW == 0x8000000010000005)
  (ref39, rebaseBack) <- expectRight ref38 "reg-rebase-dec" (decodeChainedPtr 0x100004000)
  ref40 <- ok ref39 "reg-rebase-facts" (rebaseBack == ChainedRebase {cfTarget = 0x100004000})
  (ref41, bindBack) <- expectRight ref40 "reg-bind-dec" (decodeChainedPtr 0x8000000010000005)
  ref42 <- ok ref41 "reg-bind-facts" (bindBack == ChainedBind {cfOrdinal = 5, cfAddend = 16})
  ref43 <- ok ref42 "reg-pair-a" (checkSignAuthPair encPacIasp encAutIasp == Right ())
  ref44 <- ok ref43 "reg-pair-b" (checkSignAuthPair encPacIbsp encAutIbsp == Right ())
  ref45 <- ok ref44 "reg-pair-retaa" (checkSignAuthPair encPacIasp encRetaa == Right ())
  ref46 <- ok ref45 "reg-pair-retab" (checkSignAuthPair encPacIbsp encRetab == Right ())
  ref47 <- ok ref46 "reg-landing-indirect" (checkBtiLanding True BtiJc == Right () && checkBtiLanding True BtiJ == Right ())
  ref48 <- ok ref47 "reg-landing-direct" (checkBtiLanding False BtiC == Right () && checkBtiLanding False BtiNone == Right ())
  ref49 <- ok ref48 "reg-magic" (pacBtiMagic == B.pack [0x41, 0x41, 0x52, 0x43, 0x48, 0x36, 0x34, 0x38])
  (ref50, gw) <- expectRight ref49 "reg-good-words" goodWords
  ref51 <- ok ref50 "reg-good-count" (length gw == 24)
  ref52 <- ok ref51 "reg-blob-roundtrip" (verifyPacBtiBlob (encodePacBtiBlob gw) == Right gw)
  ref53 <- ok ref52 "reg-blob-deterministic" (encodePacBtiBlob gw == encodePacBtiBlob gw)
  -- Positive (+): valid boundary inputs and differential links.
  ref54 <- ok ref53 "pos-sign-key-a" (signKey encPacIasp == Right PacKeyA)
  ref55 <- ok ref54 "pos-sign-key-b" (signKey encPacIbsp == Right PacKeyB)
  ref56 <- ok ref55 "pos-auth-key-a" (authKey encAutIasp == Right PacKeyA && authKey encRetaa == Right PacKeyA)
  ref57 <- ok ref56 "pos-auth-key-b" (authKey encAutIbsp == Right PacKeyB && authKey encRetab == Right PacKeyB)
  ref58 <- ok ref57 "pos-cross-aut-ret-a" (checkSignAuthPair encPacIasp encAutIasp == Right () && checkSignAuthPair encPacIasp encRetaa == Right ())
  (ref59, flagsBti) <- expectRight ref58 "pos-flags-bti" (checkFeatureFlags gnuPropertyFeatureBti)
  ref60 <- ok ref59 "pos-flags-bti-word" (flagsBti == 0x1)
  (ref61, flagsPac) <- expectRight ref60 "pos-flags-pac" (checkFeatureFlags gnuPropertyFeaturePac)
  ref62 <- ok ref61 "pos-flags-pac-word" (flagsPac == 0x2)
  (ref63, flagsNone) <- expectRight ref62 "pos-flags-none" (checkFeatureFlags 0)
  ref64 <- ok ref63 "pos-flags-none-word" (flagsNone == 0)
  (ref65, noteBti) <- expectRight ref64 "pos-note-bti" (encodeNoteGnuProperty 0x1)
  (ref66, flagsBtiBack) <- expectRight ref65 "pos-note-bti-dec" (verifyNoteGnuProperty noteBti)
  ref67 <- ok ref66 "pos-note-bti-flags" (flagsBtiBack == 0x1)
  (ref68, rebaseMax) <- expectRight ref67 "pos-rebase-max" (encodeChainedPtr (ChainedRebase {cfTarget = 0x0000FFFFFFFFFFFF}))
  (ref69, rebaseMaxBack) <- expectRight ref68 "pos-rebase-max-dec" (decodeChainedPtr rebaseMax)
  ref70 <- ok ref69 "pos-rebase-max-facts" (rebaseMaxBack == ChainedRebase {cfTarget = 0x0000FFFFFFFFFFFF})
  (ref71, bindMax) <- expectRight ref70 "pos-bind-max" (encodeChainedPtr (ChainedBind {cfOrdinal = 0xFFFFFF, cfAddend = 0xFFFFFFFF}))
  (ref72, bindMaxBack) <- expectRight ref71 "pos-bind-max-dec" (decodeChainedPtr bindMax)
  ref73 <- ok ref72 "pos-bind-max-facts" (bindMaxBack == ChainedBind {cfOrdinal = 0xFFFFFF, cfAddend = 0xFFFFFFFF})
  ref74 <- ok ref73 "pos-ordinal-zero" (checkBindOrdinal 0 16 == Right ())
  ref75 <- ok ref74 "pos-ordinal-edge" (checkBindOrdinal 15 16 == Right ())
  (ref76, splitBack) <- expectRight ref75 "pos-words-note" (bytesToWords noteBoth)
  ref77 <- ok ref76 "pos-words-note-count" (length splitBack == 10)
  ref78 <- ok ref77 "pos-words-note-bytes" (wordsToBytes splitBack == noteBoth)
  ref79 <- ok ref78 "pos-split64-join" (join64 0x00004000 0x00000001 == 0x100004000)
  -- Negative (-): refusal and adversarial inputs.
  ref80 <- okFails ref79 "neg-missing-negate" (checkSignedFrameCfa True unsignedCfa)
  ref81 <- okFails ref80 "neg-spurious-negate" (checkSignedFrameCfa False signedCfa)
  ref82 <- okFails ref81 "neg-pair-cross-a" (checkSignAuthPair encPacIasp encAutIbsp)
  ref83 <- okFails ref82 "neg-pair-cross-b" (checkSignAuthPair encPacIbsp encAutIasp)
  ref84 <- okFails ref83 "neg-pair-cross-ret" (checkSignAuthPair encPacIasp encRetab)
  ref85 <- okFails ref84 "neg-pair-sign-ret" (checkSignAuthPair encAutIasp encRetaa)
  ref86 <- okFails ref85 "neg-landing-indirect-none" (checkBtiLanding True BtiNone)
  ref87 <- okFails ref86 "neg-landing-indirect-c" (checkBtiLanding True BtiC)
  ref88 <- okFails ref87 "neg-landing-direct-j" (checkBtiLanding False BtiJ)
  ref89 <- okFails ref88 "neg-landing-direct-jc" (checkBtiLanding False BtiJc)
  ref90 <- okFails ref89 "neg-bti-reserved-43" (decodeBti 0xD503243F)
  ref91 <- okFails ref90 "neg-bti-reserved-40" (decodeBti 0xD503240F)
  ref92 <- okFails ref91 "neg-bti-nonhint" (decodeBti 0xD65F03C0)
  ref93 <- okFails ref92 "neg-sign-nonsign" (signKey encAutIasp)
  ref94 <- okFails ref93 "neg-auth-nonauth" (authKey encPacIasp)
  ref95 <- okFails ref94 "neg-feature-reserved" (checkFeatureFlags 0x4)
  ref96 <- okFails ref95 "neg-feature-reserved-hi" (checkFeatureFlags 0x80000000)
  ref97 <- okFails ref96 "neg-note-misaligned" (verifyNoteGnuProperty (B.take 39 noteBoth))
  ref98 <- okFails ref97 "neg-note-truncated" (verifyNoteGnuProperty (B.take 32 noteBoth))
  ref99 <- okFails ref98 "neg-note-bad-type" (verifyNoteGnuProperty (B.concat [B.pack [0x04, 0x00, 0x00, 0x00, 0x10, 0x00, 0x00, 0x00, 0x06, 0x00, 0x00, 0x00], B.drop 12 noteBoth]))
  ref100 <- okFails ref99 "neg-note-bad-namesz" (verifyNoteGnuProperty (B.concat [B.pack [0x05, 0x00, 0x00, 0x00], B.drop 4 noteBoth]))
  ref101 <- okFails ref100 "neg-note-bad-prtype" (verifyNoteGnuProperty (B.concat [B.take 20 noteBoth, B.pack [0x01, 0x00, 0x00, 0xC0], B.drop 24 noteBoth]))
  ref102 <- okFails ref101 "neg-note-reserved-flags" (encodeNoteGnuProperty 0x4 >>= verifyNoteGnuProperty)
  ref103 <- okFails ref102 "neg-note-nonzero-trailing" (verifyNoteGnuProperty (B.snoc noteBoth 0x01 `B.append` B.replicate 7 0))
  ref104 <- okFails ref103 "neg-ordinal-range" (checkBindOrdinal 16 16)
  ref105 <- okFails ref104 "neg-ordinal-huge" (checkBindOrdinal 0x1000000 0x2000000)
  ref106 <- okFails ref105 "neg-bind-enc-range" (encodeChainedPtr (ChainedBind {cfOrdinal = 0x1000000, cfAddend = 0}))
  ref107 <- okFails ref106 "neg-bind-addend-range" (encodeChainedPtr (ChainedBind {cfOrdinal = 0, cfAddend = 0x100000000}))
  ref108 <- okFails ref107 "neg-bind-reserved" (decodeChainedPtr 0x8100000000000000)
  ref109 <- okFails ref108 "neg-rebase-range" (encodeChainedPtr (ChainedRebase {cfTarget = 0x0001000000000000}))
  ref110 <- okFails ref109 "neg-rebase-dec-range" (decodeChainedPtr 0x0001000000000000)
  ref111 <- okFails ref110 "neg-blob-truncated" (verifyPacBtiBlob (B.take 10 (encodePacBtiBlob gw)))
  ref112 <- okFails ref111 "neg-blob-magic" (verifyPacBtiBlob (B.pack [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0]))
  ref113 <- okFails ref112 "neg-blob-trailing" (verifyPacBtiBlob (B.snoc (encodePacBtiBlob gw) 0))
  ref114 <- okFails ref113 "neg-words-unaligned" (bytesToWords (B.pack [0x01, 0x02, 0x03]))
  let (passed, failed) = ref114
      total = passed + failed
  putStrLn (show passed ++ "/" ++ show total ++ " checks passed")
  if failed == 0 then return () else exitFailure

-- ------------------------------------------------------------ CLI

doDump :: String -> IO ()
doDump path =
  case goodWords of
    Right gw -> B.writeFile path (encodePacBtiBlob gw)
    Left e -> do
      hPutStrLn stderr ("FAIL: good-words: " ++ e)
      exitFailure

doVerify :: String -> IO ()
doVerify path = do
  bs <- B.readFile path
  case verifyPacBtiBlob bs of
    Right ws -> putStrLn ("VERIFY-OK words=" ++ show (length ws))
    Left e -> putStrLn ("VERIFY-REJECT " ++ e)

usageFail :: IO ()
usageFail = do
  hPutStrLn stderr "usage: AArch64NcgSlice8Check [--dump-good PATH | PATH]"
  exitFailure

main :: IO ()
main = do
  args <- getArgs
  if null args
    then runSuite
    else
      if args == ["--help"]
        then putStrLn "usage: AArch64NcgSlice8Check [--dump-good PATH | PATH]"
        else
          if take 1 args == ["--dump-good"] && length args == 2
            then doDump (concat (drop 1 args))
            else
              if length args == 1
                then doVerify (concat args)
                else usageFail
