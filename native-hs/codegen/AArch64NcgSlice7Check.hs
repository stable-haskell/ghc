-- SPDX-License-Identifier: Apache-2.0
-- | Strict self-check for 'AArch64NcgTlsVeneer': Darwin TLV descriptor
-- and relocation facts, ELF64 TLSDESC numbers, @BL@-range veneer island
-- planning and emission, ULEB128 and @LC_FUNCTION_STARTS@ tables, and
-- fail-closed refusal vectors, plus a canonical word blob container
-- with @VERIFY-OK@\/@VERIFY-REJECT@ file verdicts.
--
-- With no arguments the suite runs and prints @P\/T checks passed@,
-- exiting 0 only when every check passes. @--dump-good PATH@ writes the
-- canonical good blob; with a single file path the blob is verified and
-- the verdict printed (exit 0 either way).
--
-- See Note [AArch64 NCG TLS lowering] in AArch64NcgTlsVeneer.
-- See Note [AArch64 NCG veneer islands] in AArch64NcgTlsVeneer.
-- See Note [AArch64 NCG function starts] in AArch64NcgTlsVeneer.
module Main (main) where

import qualified Data.ByteString as B
import AArch64NcgTlsVeneer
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

-- | Canonical island: @island = 0x1000@ reaching @target = 0x12345678@
-- through @x16@, plus the @x17@ variant (@island = 0x2000@ reaching
-- @0x00ABCDEF@), then the @BR x17@ tail word.
goodWords :: Either String [Word32]
goodWords = do
  v16 <- emitVeneer 16 0x1000 0x12345678
  v17 <- emitVeneer 17 0x2000 0x00ABCDEF
  tail17 <- encBr 17
  Right (v16 ++ v17 ++ [tail17])

-- | Canonical valid descriptor: @_tlv_bootstrap@, zero spare, nonzero init.
goodDesc :: TlvDesc
goodDesc = TlvDesc tlvBootstrap 0 0x24

-- | Canonical function entry offsets (deltas @0x1000@, @0x20@, @0xFE0@).
goodEntries :: [Word64]
goodEntries = [0x1000, 0x1020, 0x2000]

-- ------------------------------------------------------------ suite

runSuite :: IO ()
runSuite = do
  let ref0 = (0, 0) :: Counts
  -- Regression: exact words re-derived from the ARM ARM field layout
  -- and pinned against the Apple/LLVM toolchain section dumps.
  (ref1, v16) <- expectRight ref0 "reg-veneer16" (emitVeneer 16 0x1000 0x12345678)
  ref2 <- ok ref1 "reg-veneer16-words" (v16 == [0x90091A30, 0x9119E210, 0xD61F0200])
  (ref3, v17) <- expectRight ref2 "reg-veneer17" (emitVeneer 17 0x2000 0x00ABCDEF)
  ref4 <- ok ref3 "reg-veneer17-words" (v17 == [0xD00055D1, 0x9137BE31, 0xD61F0220])
  (ref5, tail17) <- expectRight ref4 "reg-br17" (encBr 17)
  ref6 <- ok ref5 "reg-br17-word" (tail17 == 0xD61F0220)
  ref7 <- ok ref6 "reg-macho-tlvp" (arm64RelocTlvpLoadPage21 == 8 && arm64RelocTlvpLoadPageOff12 == 9 && arm64RelocAddend == 10)
  ref8 <- ok ref7 "reg-sectypes" (sThreadLocalRegular == 0x11 && sThreadLocalZerofill == 0x12 && sThreadLocalVariables == 0x13 && sThreadLocalVariablePointers == 0x14 && sThreadLocalInitFunctionPointers == 0x15)
  ref9 <- ok ref8 "reg-names" (threadDataSeg == "__DATA" && threadDataSec == "__thread_data" && threadBssSec == "__thread_bss" && threadVarsSec == "__thread_vars" && tlvBootstrap == "_tlv_bootstrap")
  ref10 <- ok ref9 "reg-elf-tlsdesc" (rAarch64TlsdescAdrPage21 == 562 && rAarch64TlsdescLd64Lo12 == 563 && rAarch64TlsdescAddLo12 == 564 && rAarch64TlsdescCall == 569)
  ref11 <- ok ref10 "reg-limit" (branch26Limit == 134217728 && veneerWordCount == 3 && veneerLenBytes == 12)
  (ref12, fsBytes) <- expectRight ref11 "reg-fs-enc" (encodeFunctionStarts goodEntries)
  ref13 <- ok ref12 "reg-fs-bytes" (fsBytes == B.pack [0x80, 0x20, 0x20, 0xE0, 0x1F, 0x00])
  (ref14, fsBack) <- expectRight ref13 "reg-fs-dec" (decodeFunctionStarts fsBytes)
  ref15 <- ok ref14 "reg-fs-roundtrip" (fsBack == goodEntries)
  ref16 <- ok ref15 "reg-magic" (tlsVeneerMagic == B.pack [0x41, 0x41, 0x52, 0x43, 0x48, 0x36, 0x34, 0x37])
  ref17 <- ok ref16 "reg-direct-plan" (planBranch 0x1000 0x2000 Nothing == Right DirectBranch)
  ref18 <- ok ref17 "reg-veneer-plan" (planBranch 0 (128 * 1024 * 1024) (Just 0x1000) == Right (ViaVeneer 0x1000))
  ref19 <- ok ref18 "reg-needs-far" (needsVeneer 0 (128 * 1024 * 1024) && not (needsVeneer 0x1000 0x2000))
  ref20 <- ok ref19 "reg-tlv-desc" (checkTlvDesc goodDesc == Right ())
  ref21 <- ok ref20 "reg-tlv-align" (checkThreadDataAlign 8 == Right ())
  ref22 <- ok ref21 "reg-tlv-sect" (checkTlvSectionType "__thread_vars" sThreadLocalVariables == Right ())
  ref23 <- ok ref22 "reg-tlvp-pair" (checkTlvpPair 0x1000 0x2000 0xB0000000 0xF9400000 8 9 == Right ())
  ref24 <- ok ref23 "reg-tlv-desc-type" (checkTlvSectionType "__thread_data" sThreadLocalRegular == Right () && checkTlvSectionType "__thread_bss" sThreadLocalZerofill == Right ())
  let descBytes = B.pack ([0x00, 0x01, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00] ++ replicate 8 0x00 ++ [0x24, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00])
  (ref24a, descParsed) <- expectRight ref24 "reg-tlv-desc-bytes" (decodeTlvDesc descBytes)
  ref24b <- ok ref24a "reg-tlv-desc-facts" (descParsed == TlvDesc "_tlv_bootstrap" 0 0x24)
  -- Positive (+): valid boundary inputs and differential links.
  ref25 <- ok ref24b "pos-max-direct" (planBranch 0 134217727 Nothing == Right DirectBranch)
  ref26 <- ok ref25 "pos-min-direct" (planBranch 134217728 0 Nothing == Right DirectBranch)
  ref27 <- ok ref26 "pos-edge-needs" (needsVeneer 0 134217728 && needsVeneer 0 (134217728 + 4) && not (needsVeneer 134217728 0))
  ref28 <- ok ref27 "pos-edge-far" (planBranch 0 (134217728 + 4) (Just 0x10000) == Right (ViaVeneer 0x10000))
  (ref29, back16) <- expectRight ref28 "pos-veneer16-words" (emitVeneer 16 0x1000 0x12345678)
  ref30 <- ok ref29 "pos-veneer16-len" (length back16 == 3)
  (ref31, back17) <- expectRight ref30 "pos-veneer17-words" (emitVeneer 17 0x4000 0x4000)
  ref32 <- ok ref31 "pos-veneer17-identity" (back17 == [0x90000011, 0x91000231, 0xD61F0220])
  (ref33, fsEmpty) <- expectRight ref32 "pos-fs-empty" (encodeFunctionStarts [])
  ref34 <- ok ref33 "pos-fs-empty-bytes" (fsEmpty == B.singleton 0)
  (ref35, fsOne) <- expectRight ref34 "pos-fs-one" (encodeFunctionStarts [0x410])
  ref36 <- ok ref35 "pos-fs-one-bytes" (fsOne == B.pack [0x90, 0x08, 0x00])
  (ref37, fsOneBack) <- expectRight ref36 "pos-fs-one-dec" (decodeFunctionStarts (B.append fsOne (B.replicate 5 0)))
  ref38 <- ok ref37 "pos-fs-one-pad" (fsOneBack == [0x410])
  (ref39, uBig) <- expectRight ref38 "pos-uleb-big" (Right (encUleb128 0xFFFFFFFFFFFFFFFF))
  ref40 <- ok ref39 "pos-uleb-big-bytes" (uBig == B.pack [0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0x01])
  (ref41, uBigBack) <- expectRight ref40 "pos-uleb-big-dec" (decUleb128 uBig)
  ref42 <- ok ref41 "pos-uleb-big-roundtrip" (uBigBack == (0xFFFFFFFFFFFFFFFF, B.empty))
  ref43 <- ok ref42 "pos-uleb-zero" (encUleb128 0 == B.singleton 0)
  ref44 <- ok ref43 "pos-tlsdesc-seq" (checkTlsdescSeq 562 563 564 569 == Right ())
  (ref45, gw) <- expectRight ref44 "pos-good-words" goodWords
  ref46 <- ok ref45 "pos-blob-roundtrip" (verifyTlsVeneerBlob (encodeTlsVeneerBlob gw) == Right gw)
  ref47 <- ok ref46 "pos-blob-deterministic" (encodeTlsVeneerBlob gw == encodeTlsVeneerBlob gw)
  -- Negative (-): refusal and adversarial inputs.
  ref48 <- okFails ref47 "neg-no-island" (planBranch 0 (128 * 1024 * 1024) Nothing)
  ref49 <- okFails ref48 "neg-far-no-island-neg" (planBranch ((128 * 1024 * 1024) + 4) 0 Nothing)
  ref50 <- okFails ref49 "neg-island-unreachable" (planBranch 0 (8 * 1024 * 1024 * 1024) (Just 0x1000))
  ref51 <- okFails ref50 "neg-island-far-site" (planBranch (8 * 1024 * 1024 * 1024) ((8 * 1024 * 1024 * 1024) + (256 * 1024 * 1024)) (Just 0x1000))
  ref52 <- okFails ref51 "neg-scratch-x0" (emitVeneer 0 0x1000 0x12345678)
  ref53 <- okFails ref52 "neg-scratch-lr" (emitVeneer 30 0x1000 0x12345678)
  ref54 <- okFails ref53 "neg-scratch-fp" (emitVeneer 29 0x1000 0x12345678)
  ref55 <- okFails ref54 "neg-scratch-sp" (emitVeneer 31 0x1000 0x12345678)
  ref56 <- okFails ref55 "neg-scratch-check" (checkVeneerScratch 8)
  ref57 <- okFails ref56 "neg-br-sp" (encBr 31)
  ref58 <- okFails ref57 "neg-tlv-boot" (checkTlvDesc (TlvDesc "_tlv_foo" 0 0x24))
  ref59 <- okFails ref58 "neg-tlv-spare" (checkTlvDesc (TlvDesc tlvBootstrap 8 0x24))
  ref60 <- okFails ref59 "neg-tlv-null-init" (checkTlvDesc (TlvDesc tlvBootstrap 0 0))
  ref61 <- okFails ref60 "neg-tlv-align4" (checkThreadDataAlign 4)
  ref62 <- okFails ref61 "neg-tlv-align1" (checkThreadDataAlign 1)
  ref63 <- okFails ref62 "neg-tlv-align0" (checkThreadDataAlign 0)
  ref64 <- okFails ref63 "neg-tlv-sect" (checkTlvSectionType "__thread_vars" sThreadLocalRegular)
  ref65 <- okFails ref64 "neg-tlv-sect-name" (checkTlvSectionType "__data" sThreadLocalVariables)
  ref66 <- okFails ref65 "neg-tlvp-plain-page" (checkTlvpPair 0x1000 0x2000 0x90000080 0xF9400000 3 4)
  ref67 <- okFails ref66 "neg-tlvp-plain-off" (checkTlvpPair 0x1000 0x2000 0x90000080 0xF9400000 8 4)
  ref68 <- okFails ref67 "neg-tlsdesc-adr" (checkTlsdescSeq 561 563 564 569)
  ref69 <- okFails ref68 "neg-tlsdesc-ldr" (checkTlsdescSeq 562 562 564 569)
  ref70 <- okFails ref69 "neg-tlsdesc-add" (checkTlsdescSeq 562 563 563 569)
  ref71 <- okFails ref70 "neg-tlsdesc-call" (checkTlsdescSeq 562 563 564 568)
  ref72 <- okFails ref71 "neg-fs-flat" (encodeFunctionStarts [0x1000, 0x1000])
  ref73 <- okFails ref72 "neg-fs-desc" (encodeFunctionStarts [0x2000, 0x1000])
  ref74 <- okFails ref73 "neg-fs-overrun" (decodeFunctionStarts (B.pack [0x80, 0x20, 0x20]))
  ref75 <- okFails ref74 "neg-fs-trailing" (decodeFunctionStarts (B.pack [0x80, 0x20, 0x20, 0xE0, 0x1F, 0x00, 0x01]))
  ref76 <- okFails ref75 "neg-fs-trunc" (decodeFunctionStarts (B.pack [0x80]))
  ref77 <- okFails ref76 "neg-uleb-trunc" (decUleb128 (B.pack [0x80, 0x80]))
  ref78a <- okFails ref77 "neg-uleb-empty" (decUleb128 B.empty)
  ref78b <- okFails ref78a "neg-uleb-overflow" (decUleb128 (B.replicate 11 0x80))
  ref78c <- okFails ref78b "neg-tlv-desc-trunc" (decodeTlvDesc (B.take 16 descBytes))
  ref78d <- okFails ref78c "neg-tlv-desc-null-boot" (decodeTlvDesc (B.replicate 24 0))
  ref78 <- okFails ref78d "neg-tlv-desc-bad-spare" (decodeTlvDesc (B.pack ([0x00, 0x01, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00] ++ [0x08, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00] ++ [0x24, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00])))
  ref79 <- okFails ref78 "neg-blob-truncated" (verifyTlsVeneerBlob (B.take 10 (encodeTlsVeneerBlob gw)))
  ref80 <- okFails ref79 "neg-blob-magic" (verifyTlsVeneerBlob (B.pack [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0]))
  ref81 <- okFails ref80 "neg-blob-trailing" (verifyTlsVeneerBlob (B.snoc (encodeTlsVeneerBlob gw) 0))
  let (passed, failed) = ref81
      total = passed + failed
  putStrLn (show passed ++ "/" ++ show total ++ " checks passed")
  if failed == 0 then return () else exitFailure

-- ------------------------------------------------------------ CLI

doDump :: String -> IO ()
doDump path =
  case goodWords of
    Right gw -> B.writeFile path (encodeTlsVeneerBlob gw)
    Left e -> do
      hPutStrLn stderr ("FAIL: good-words: " ++ e)
      exitFailure

doVerify :: String -> IO ()
doVerify path = do
  bs <- B.readFile path
  case verifyTlsVeneerBlob bs of
    Right ws -> putStrLn ("VERIFY-OK words=" ++ show (length ws))
    Left e -> putStrLn ("VERIFY-REJECT " ++ e)

usageFail :: IO ()
usageFail = do
  hPutStrLn stderr "usage: AArch64NcgSlice7Check [--dump-good PATH | PATH]"
  exitFailure

main :: IO ()
main = do
  args <- getArgs
  if null args
    then runSuite
    else
      if args == ["--help"]
        then putStrLn "usage: AArch64NcgSlice7Check [--dump-good PATH | PATH]"
        else
          if take 1 args == ["--dump-good"] && length args == 2
            then doDump (concat (drop 1 args))
            else
              if length args == 1
                then doVerify (concat args)
                else usageFail
