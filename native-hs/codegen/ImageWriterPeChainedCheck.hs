-- SPDX-License-Identifier: Apache-2.0
-- | Acceptance gate for the Slot 8B PE32+ SEH/TLS + chained-fixups lane.
--
-- Builds deterministic @.pdata@ @RUNTIME_FUNCTION@ tables, @.xdata@
-- @UNWIND_INFO@ frames, @IMAGE_TLS_DIRECTORY64@ directories plus
-- callback tables, and Mach-O 64 @LC_DYLD_CHAINED_FIXUPS@ payloads
-- with 'ImageWriterPeChained', audits them back, replays the real
-- 'MachOWriter'\/'ElfWriter' emitter outputs through the Slot 8D
-- auditors (proving lane coexistence and the Codesign page-hash bound),
-- and cross-checks the emitted images with third-party readers
-- whenever they are installed.
--
-- INV-QUAL-007 triad for the Slot 8B defect class (missing PE unwind,
-- TLS-callback, and chained-rebase coverage over image-writer output):
--
-- Regression: the exact 12-byte @RUNTIME_FUNCTION@ golden record, the
-- exact 8-byte @UNWIND_INFO@ golden frame, the 40-byte TLS directory
-- shape, the chained-fixups header pins (version 0, starts 1, page
-- 4096, stride 8), and two full emission runs over identical inputs
-- staying byte-identical are all pinned.
--
-- Positive (+): valid boundary and real-corpus inputs pass, namely a
-- 256-function @.pdata@ corpus, multi-frame @.xdata@ bodies with
-- sorted offsets and known opcodes, in-@.text@ TLS callbacks, rebases
-- within the 64 MB image span and one Codesign page, @W^X@ section
-- sets, and real Mach-O\/ELF64 emitter images verifying through the
-- Slot 8D auditors.
--
-- Negative (-): corrupt, truncated, and malicious inputs are rejected
-- fail-closed, namely unsorted\/overlapping @.pdata@ RVAs, inverted
-- ranges, misaligned unwind RVAs, unknown unwind opcodes, truncated
-- or trailing unwind frames, inverted TLS ranges, callbacks outside
-- executable @.text@, missing or premature terminators, unaligned
-- chained-fixup stride\/chain pointers, out-of-bounds rebase targets,
-- truncated chains, and @W^X@ violations across @.pdata@\/@.text@.
module Main (main) where

import qualified Data.ByteString as B
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Word (Word8, Word32, Word64)
import System.Directory (findExecutable)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitFailure)
import System.IO (hPutStrLn, stderr)
import System.Process (readProcessWithExitCode)
import CodeAtom (ArchABI (..), mkAtom)
import ElfWriter (ElfKind (..), ElfMachine (..), emitElf)
import ImageWriterCodesign (auditMachOCodesign)
import ImageWriterElfAudit (auditElfImage)
import ImageWriterPeChained
  ( ChainedFixupsReport (..)
  , PeUnwind (..)
  , PdataReport (..)
  , RuntimeFunction (..)
  , SectionPerm (..)
  , TlsReport (..)
  , XdataReport (..)
  , auditChainedFixups
  , auditPdata
  , auditSectionWX
  , auditTlsDirectory
  , auditXdata
  , emitChainedFixups
  , emitPdata
  , emitTlsCallbacks
  , emitTlsDirectory
  , emitXdata
  )
import MachOWriter (emitMachO)

-- ------------------------------------------------------------ harness

type Counts = IORef (Int, Int)

bump :: Counts -> Bool -> IO ()
bump ref True = modifyIORef' ref (\(p, f) -> (p + 1, f))
bump ref False = modifyIORef' ref (\(p, f) -> (p, f + 1))

ok :: Counts -> String -> Bool -> IO ()
ok ref name cond = do
  bump ref cond
  if cond
    then return ()
    else hPutStrLn stderr ("FAIL: " ++ name)

okFails :: Counts -> String -> Either String a -> IO ()
okFails ref name r = case r of
  Right _ -> do
    bump ref False
    hPutStrLn stderr ("FAIL (expected failure): " ++ name)
  Left _ -> bump ref True

okContains :: Counts -> String -> String -> String -> IO ()
okContains ref name needle haystack = ok ref name (contains needle haystack)
  where
    contains nd hs =
      let (_, after) = B.breakSubstring (packStr nd) (packStr hs)
       in not (B.null after)
    packStr = B.pack . map (fromIntegral . fromEnum)

expectRight :: Counts -> String -> Either String a -> IO a
expectRight ref name r = case r of
  Right a -> bump ref True >> return a
  Left e -> do
    bump ref False
    hPutStrLn stderr ("FAIL: " ++ name ++ ": " ++ e)
    error ("fatal: " ++ name)

-- ------------------------------------------------------------ fixtures

-- | @movz x0, #42; ret@: position-independent, no relocations.
ret42 :: B.ByteString
ret42 = B.pack [0x40, 0x05, 0x80, 0xD2, 0xC0, 0x03, 0x5F, 0xD6]

-- | Small sorted @.pdata@ corpus: (begin, end, unwind-RVA).
pdataCorpus :: [RuntimeFunction]
pdataCorpus =
  [ RuntimeFunction 0x1000 0x1040 0x3000
  , RuntimeFunction 0x1100 0x1180 0x3010
  , RuntimeFunction 0x2000 0x2100 0x3020
  ]

-- | @.text@ bounds covering the corpus.
textBegin :: Word32
textBegin = 0x1000

textEnd :: Word32
textEnd = 0x3000

-- | @.xdata@ bounds covering the corpus unwind RVAs.
xdataBegin :: Word32
xdataBegin = 0x3000

xdataEnd :: Word32
xdataEnd = 0x4000

-- | Sorted @.xdata@ frame corpus with known opcodes.
xdataCorpus :: [PeUnwind]
xdataCorpus =
  [ PeUnwind 4 [(0x04, 0x02), (0x07, 0x00)]
  , PeUnwind 8 [(0x02, 0x03), (0x06, 0x00), (0x0A, 0x04)]
  ]

-- | Canonical image base shared by the TLS and chained fixtures.
imageBase :: Word64
imageBase = 0x140000000

-- | TLS raw-data range (outside @.text@: it is data, not code).
tlsRawStart :: Word64
tlsRawStart = 0x140003000

tlsRawEnd :: Word64
tlsRawEnd = 0x140003020

-- | TLS index-slot VA (nonzero).
tlsIndexVA :: Word64
tlsIndexVA = 0x140005000

-- | TLS callback-table VA (8-byte aligned, nonzero).
tlsCallbacksVA :: Word64
tlsCallbacksVA = 0x140004000

-- | TLS callbacks inside executable @.text@ VA range.
tlsCallbacks :: [Word64]
tlsCallbacks = [0x140001000, 0x140001040]

-- | Chained-fixup rebase targets inside the 64 MB image span.
chainedTargets :: [Word64]
chainedTargets = [0x140001000, 0x140001008, 0x140001010, 0x140002000]

-- | @W^X@-clean section set.
goodSections :: [SectionPerm]
goodSections =
  [ SectionPerm ".text" 0x60000020
  , SectionPerm ".pdata" 0x40000040
  , SectionPerm ".xdata" 0x40000040
  , SectionPerm ".tls" 0x40000040
  ]

getU32LEc :: B.ByteString -> Int -> Either String Word32
getU32LEc bs off
  | off < 0 || off + 4 > B.length bs = Left "check: out of bounds (u32)"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
            .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 16)
            .|. (fromIntegral (B.index bs (off + 3)) `shiftL` 24)
        )

getU64LEc :: B.ByteString -> Int -> Either String Word64
getU64LEc bs off
  | off < 0 || off + 8 > B.length bs = Left "check: out of bounds (u64)"
  | otherwise = do
      lo <- getU32LEc bs off
      hi <- getU32LEc bs (off + 4)
      Right (fromIntegral lo .|. (fromIntegral hi `shiftL` 32))

patchU32LE :: B.ByteString -> Int -> Word32 -> Either String B.ByteString
patchU32LE bs off w
  | off < 0 || off + 4 > B.length bs = Left "patchU32LE: out of bounds"
  | otherwise =
      Right
        ( B.concat
            [ B.take off bs
            , B.pack
                [ fromIntegral (w .&. 0xFF)
                , fromIntegral ((w `shiftR` 8) .&. 0xFF)
                , fromIntegral ((w `shiftR` 16) .&. 0xFF)
                , fromIntegral ((w `shiftR` 24) .&. 0xFF)
                ]
            , B.drop (off + 4) bs
            ]
        )

patchU8 :: B.ByteString -> Int -> Word8 -> Either String B.ByteString
patchU8 bs off w
  | off < 0 || off + 1 > B.length bs = Left "patchU8: out of bounds"
  | otherwise =
      Right (B.concat [B.take off bs, B.singleton w, B.drop (off + 1) bs])

-- ------------------------------------------------------------ .pdata unit

unitPdata :: Counts -> IO B.ByteString
unitPdata ref = do
  -- Regression: exact 12-byte golden record.
  single <-
    expectRight
      ref
      "pd-emit-single"
      (emitPdata [RuntimeFunction 0x1000 0x1040 0x2000])
  ok
    ref
    "pd-golden-bytes"
    ( B.unpack single
        == [0x00, 0x10, 0x00, 0x00, 0x40, 0x10, 0x00, 0x00, 0x00, 0x20, 0x00, 0x00]
    )
  rep <- expectRight ref "pd-audit-single" (auditPdata single 0x1000 0x2000 0x2000 0x3000)
  ok ref "pd-report-fns" (pdrFunctions rep == [RuntimeFunction 0x1000 0x1040 0x2000])
  ok ref "pd-report-size" (pdrByteSize rep == 12)
  -- Positive: multi-function corpus, determinism, empty table.
  multi <- expectRight ref "pd-emit-multi" (emitPdata pdataCorpus)
  decoded <- expectRight ref "pd-audit-multi" (auditPdata multi textBegin textEnd xdataBegin xdataEnd)
  ok ref "pd-multi-roundtrip" (pdrFunctions decoded == pdataCorpus)
  multi2 <- expectRight ref "pd-emit-multi2" (emitPdata pdataCorpus)
  ok ref "pd-deterministic" (multi == multi2)
  empty <- expectRight ref "pd-emit-empty" (emitPdata [])
  ok ref "pd-empty-bytes" (B.null empty)
  emptyRep <- expectRight ref "pd-audit-empty" (auditPdata empty textBegin textEnd xdataBegin xdataEnd)
  ok ref "pd-empty-roundtrip" (null (pdrFunctions emptyRep))
  let bigCorpus =
        [ RuntimeFunction (0x1000 + fromIntegral i * 0x10) (0x1000 + fromIntegral i * 0x10 + 8) (0x3000 + fromIntegral i * 4)
        | i <- [0 .. 255 :: Int]
        ]
  big <- expectRight ref "pd-emit-corpus" (emitPdata bigCorpus)
  bigRep <- expectRight ref "pd-audit-corpus" (auditPdata big 0x1000 0x3000 0x3000 0x4000)
  ok ref "pd-corpus-roundtrip" (pdrFunctions bigRep == bigCorpus)
  -- Negative: unsorted, overlapping, inverted, and bad unwind RVAs.
  okFails ref "pd-neg-unsorted" (emitPdata [RuntimeFunction 0x2000 0x2100 0x3000, RuntimeFunction 0x1000 0x1040 0x3010])
  okFails ref "pd-neg-overlap" (emitPdata [RuntimeFunction 0x1000 0x1100 0x3000, RuntimeFunction 0x1080 0x1200 0x3010])
  okFails ref "pd-neg-empty-range" (emitPdata [RuntimeFunction 0x1000 0x1000 0x3000])
  okFails ref "pd-neg-inverted" (emitPdata [RuntimeFunction 0x2000 0x1000 0x3000])
  okFails ref "pd-neg-zero-unwind" (emitPdata [RuntimeFunction 0x1000 0x1040 0x0])
  okFails ref "pd-neg-misaligned-unwind" (emitPdata [RuntimeFunction 0x1000 0x1040 0x3001])
  okFails ref "pd-neg-truncated" (auditPdata (B.take (B.length multi - 1) multi) textBegin textEnd xdataBegin xdataEnd)
  okFails ref "pd-neg-outside-text" (auditPdata single 0x5000 0x6000 xdataBegin xdataEnd)
  okFails ref "pd-neg-outside-xdata" (auditPdata single 0x1000 0x2000 0x9000 0xA000)
  return multi

-- ------------------------------------------------------------ .xdata unit

unitXdata :: Counts -> IO B.ByteString
unitXdata ref = do
  -- Regression: exact 8-byte golden frame.
  single <- expectRight ref "xd-emit-single" (emitXdata [PeUnwind 4 [(0x04, 0x02), (0x07, 0x00)]])
  ok
    ref
    "xd-golden-bytes"
    (B.unpack single == [0x01, 0x04, 0x02, 0x00, 0x04, 0x02, 0x07, 0x00])
  rep <- expectRight ref "xd-audit-single" (auditXdata single)
  ok ref "xd-report-entries" (xdrEntries rep == [PeUnwind 4 [(0x04, 0x02), (0x07, 0x00)]])
  ok ref "xd-report-size" (xdrByteSize rep == 8)
  -- Positive: multi-frame corpus, determinism, empty table.
  multi <- expectRight ref "xd-emit-multi" (emitXdata xdataCorpus)
  multiRep <- expectRight ref "xd-audit-multi" (auditXdata multi)
  ok ref "xd-multi-roundtrip" (xdrEntries multiRep == xdataCorpus)
  multi2 <- expectRight ref "xd-emit-multi2" (emitXdata xdataCorpus)
  ok ref "xd-deterministic" (multi == multi2)
  empty <- expectRight ref "xd-emit-empty" (emitXdata [])
  ok ref "xd-empty-bytes" (B.null empty)
  emptyRep <- expectRight ref "xd-audit-empty" (auditXdata empty)
  ok ref "xd-empty-roundtrip" (null (xdrEntries emptyRep))
  -- Negative: emission refuses bad opcode tables.
  okFails ref "xd-neg-zero-opcodes" (emitXdata [PeUnwind 4 []])
  okFails ref "xd-neg-unsorted" (emitXdata [PeUnwind 4 [(0x07, 0x02), (0x04, 0x00)]])
  okFails ref "xd-neg-unknown-op" (emitXdata [PeUnwind 4 [(0x04, 0x0C)]])
  -- Negative: truncated and corrupted frames fail closed.
  okFails ref "xd-neg-trunc-header" (auditXdata (B.take 3 multi))
  okFails ref "xd-neg-trunc-array" (auditXdata (B.take (B.length multi - 2) multi))
  okFails ref "xd-neg-trailing" (auditXdata (B.snoc multi 0x00))
  badVer <- expectRight ref "xd-patch-version" (patchU8 multi 0 0x09)
  case auditXdata badVer of
    Right _ -> ok ref "xd-neg-flags" False
    Left e -> okContains ref "xd-neg-flags" "version+flags" e
  badOp <- expectRight ref "xd-patch-opcode" (patchU8 multi 5 0x0D)
  okFails ref "xd-neg-bad-opcode" (auditXdata badOp)
  -- A single-opcode frame carries two zero padding bytes at offsets 6-7.
  padFrame <- expectRight ref "xd-emit-padframe" (emitXdata [PeUnwind 4 [(0x04, 0x02)]])
  badPad <- expectRight ref "xd-patch-pad" (patchU8 padFrame 6 0x01)
  okFails ref "xd-neg-bad-pad" (auditXdata badPad)
  return multi

-- ------------------------------------------------------------ .tls unit

unitTls :: Counts -> IO (B.ByteString, B.ByteString)
unitTls ref = do
  -- Regression: exact 40-byte directory shape.
  dir <- expectRight ref "tls-emit-dir" (emitTlsDirectory tlsRawStart tlsRawEnd tlsIndexVA tlsCallbacksVA)
  ok ref "tls-dir-size" (B.length dir == 40)
  rawStart <- expectRight ref "tls-raw-start" (getU64LEc dir 0)
  ok ref "tls-raw-start-val" (rawStart == tlsRawStart)
  zeroFill <- expectRight ref "tls-zerofill" (getU32LEc dir 32)
  ok ref "tls-zerofill-val" (zeroFill == 0)
  cbs <- expectRight ref "tls-emit-cbs" (emitTlsCallbacks tlsCallbacks)
  ok ref "tls-cbs-size" (B.length cbs == 24)
  term <- expectRight ref "tls-terminator" (getU64LEc cbs 16)
  ok ref "tls-terminator-val" (term == 0)
  rep <- expectRight ref "tls-audit" (auditTlsDirectory dir cbs imageBase textBegin textEnd)
  ok ref "tls-report-range" (tlrRawStart rep == tlsRawStart && tlrRawEnd rep == tlsRawEnd)
  ok ref "tls-report-cbs" (tlrCallbacks rep == tlsCallbacks)
  dir2 <- expectRight ref "tls-emit-dir2" (emitTlsDirectory tlsRawStart tlsRawEnd tlsIndexVA tlsCallbacksVA)
  ok ref "tls-deterministic" (dir == dir2)
  -- Negative: bad directory shapes fail closed.
  okFails ref "tls-neg-inverted" (emitTlsDirectory tlsRawEnd tlsRawStart tlsIndexVA tlsCallbacksVA)
  okFails ref "tls-neg-zero-index" (emitTlsDirectory tlsRawStart tlsRawEnd 0 tlsCallbacksVA)
  okFails ref "tls-neg-zero-va" (emitTlsDirectory tlsRawStart tlsRawEnd tlsIndexVA 0)
  okFails ref "tls-neg-misaligned-va" (emitTlsDirectory tlsRawStart tlsRawEnd tlsIndexVA 0x140004001)
  okFails ref "tls-neg-empty-cbs" (emitTlsCallbacks [])
  okFails ref "tls-neg-zero-cb" (emitTlsCallbacks [0x140001000, 0])
  okFails ref "tls-neg-trunc-dir" (auditTlsDirectory (B.take 32 dir) cbs imageBase textBegin textEnd)
  okFails ref "tls-neg-trailing-dir" (auditTlsDirectory (B.snoc dir 0x00) cbs imageBase textBegin textEnd)
  -- Negative: callbacks outside executable .text fail closed.
  outside <- expectRight ref "tls-emit-outside" (emitTlsCallbacks [0x140009000])
  okFails ref "tls-neg-outside-text" (auditTlsDirectory dir outside imageBase textBegin textEnd)
  belowBase <- expectRight ref "tls-emit-below" (emitTlsCallbacks [0x13FFFFFF00])
  okFails ref "tls-neg-below-base" (auditTlsDirectory dir belowBase imageBase textBegin textEnd)
  noTerm <- expectRight ref "tls-strip-term" (Right (B.take 16 cbs))
  okFails ref "tls-neg-missing-term" (auditTlsDirectory dir noTerm imageBase textBegin textEnd)
  earlyTerm <- expectRight ref "tls-early-term" (patchU32LE cbs 8 0)
  earlyTerm2 <- expectRight ref "tls-early-term2" (patchU32LE earlyTerm 12 0)
  okFails ref "tls-neg-early-term" (auditTlsDirectory dir earlyTerm2 imageBase textBegin textEnd)
  return (dir, cbs)

-- ------------------------------------------------------------ chained-fixups unit

unitChained :: Counts -> IO B.ByteString
unitChained ref = do
  -- Regression: exact header pins.
  blob <- expectRight ref "cf-emit" (emitChainedFixups imageBase chainedTargets)
  version <- expectRight ref "cf-version" (getU32LEc blob 0)
  ok ref "cf-version-val" (version == 0)
  starts <- expectRight ref "cf-starts" (getU32LEc blob 4)
  ok ref "cf-starts-val" (starts == 1)
  pageSize <- expectRight ref "cf-pagesize" (getU32LEc blob 8)
  ok ref "cf-pagesize-val" (pageSize == 4096)
  stride <- expectRight ref "cf-stride" (getU32LEc blob 12)
  ok ref "cf-stride-val" (stride == 8)
  count <- expectRight ref "cf-count" (getU32LEc blob 16)
  ok ref "cf-count-val" (count == fromIntegral (length chainedTargets))
  chainOff <- expectRight ref "cf-chainoff" (getU32LEc blob 20)
  ok ref "cf-chainoff-val" (chainOff == 40)
  ok ref "cf-size" (B.length blob == 40 + 8 * length chainedTargets)
  -- Positive: the payload fits one Codesign page
  -- (See Note [Chained-fixups rebase contract] in 'ImageWriterPeChained').
  ok ref "cf-page-bound" (B.length blob <= 4096)
  rep <- expectRight ref "cf-audit" (auditChainedFixups blob)
  ok ref "cf-report-base" (cfrImageBase rep == imageBase)
  ok ref "cf-report-targets" (cfrTargets rep == chainedTargets)
  blob2 <- expectRight ref "cf-emit2" (emitChainedFixups imageBase chainedTargets)
  ok ref "cf-deterministic" (blob == blob2)
  let corpus = [imageBase + 0x1000 + fromIntegral i * 8 | i <- [0 .. 255 :: Int]]
  bigBlob <- expectRight ref "cf-emit-corpus" (emitChainedFixups imageBase corpus)
  ok ref "cf-corpus-page-bound" (B.length bigBlob <= 4096)
  bigRep <- expectRight ref "cf-audit-corpus" (auditChainedFixups bigBlob)
  ok ref "cf-corpus-roundtrip" (cfrTargets bigRep == corpus)
  -- Negative: bad targets refused at emission.
  okFails ref "cf-neg-zero-target" (emitChainedFixups imageBase [0])
  okFails ref "cf-neg-below-base" (emitChainedFixups imageBase [imageBase - 8])
  okFails ref "cf-neg-above-span" (emitChainedFixups imageBase [imageBase + 0x4000000])
  -- Negative: corrupted headers, strides, pointers, and chains.
  badVer <- expectRight ref "cf-patch-version" (patchU32LE blob 0 1)
  okFails ref "cf-neg-version" (auditChainedFixups badVer)
  badStride <- expectRight ref "cf-patch-stride" (patchU32LE blob 12 7)
  case auditChainedFixups badStride of
    Right _ -> ok ref "cf-neg-stride" False
    Left e -> okContains ref "cf-neg-stride" "stride" e
  badOff <- expectRight ref "cf-patch-chainoff" (patchU32LE blob 20 44)
  case auditChainedFixups badOff of
    Right _ -> ok ref "cf-neg-chainoff" False
    Left e -> okContains ref "cf-neg-chainoff" "chain" e
  okFails ref "cf-neg-trunc-header" (auditChainedFixups (B.take 24 blob))
  okFails ref "cf-neg-trunc-chain" (auditChainedFixups (B.take (B.length blob - 4) blob))
  okFails ref "cf-neg-trailing" (auditChainedFixups (B.snoc blob 0x00))
  oob <- expectRight ref "cf-patch-target" (patchU32LE blob 40 0x00)
  oob2 <- expectRight ref "cf-patch-target2" (patchU32LE oob 44 0x00)
  okFails ref "cf-neg-target-bounds" (auditChainedFixups oob2)
  return blob

-- ------------------------------------------------------------ W^X unit

unitWX :: Counts -> IO ()
unitWX ref = do
  -- Positive: the clean section set verifies.
  _ <- expectRight ref "wx-good" (auditSectionWX goodSections)
  -- Negative: every W^X violation fails closed.
  okFails
    ref
    "wx-neg-text-wx"
    (auditSectionWX [SectionPerm ".text" 0xE0000020, SectionPerm ".pdata" 0x40000040])
  okFails
    ref
    "wx-neg-pdata-wx"
    (auditSectionWX [SectionPerm ".text" 0x60000020, SectionPerm ".pdata" 0xE0000040])
  okFails
    ref
    "wx-neg-pdata-exec"
    (auditSectionWX [SectionPerm ".text" 0x60000020, SectionPerm ".pdata" 0x60000020])
  okFails ref "wx-neg-no-text" (auditSectionWX [SectionPerm ".pdata" 0x40000040])
  okFails
    ref
    "wx-neg-text-writable"
    (auditSectionWX [SectionPerm ".text" 0xC0000020, SectionPerm ".pdata" 0x40000040])
  okFails
    ref
    "wx-neg-text-noexec"
    (auditSectionWX [SectionPerm ".text" 0x40000040, SectionPerm ".pdata" 0x40000040])
  case auditSectionWX [SectionPerm ".text" 0xE0000020] of
    Right _ -> ok ref "wx-neg-message" False
    Left e -> okContains ref "wx-neg-message" "W^X" e

-- ------------------------------------------------------------ integration + external oracles

unitIntegration :: Counts -> IO (B.ByteString, B.ByteString)
unitIntegration ref = do
  let atomsMacho = [mkAtom DarwinArm64 "s8b.entry" ret42 B.empty 4 [] ["_main"] []]
  macho <- expectRight ref "int-macho-emit" (emitMachO atomsMacho "_main" "pechained8b")
  _ <- expectRight ref "int-macho-codesign" (auditMachOCodesign macho)
  let atomsElf = [mkAtom LinuxArm64 "s8b.entry" ret42 B.empty 4 [] ["main"] []]
  elfImg <- expectRight ref "int-elf-emit" (emitElf ElfExec ElfAarch64 atomsElf "main")
  _ <- expectRight ref "int-elf-wx" (auditElfImage elfImg)
  macho2 <- expectRight ref "int-macho-emit2" (emitMachO atomsMacho "_main" "pechained8b")
  ok ref "int-macho-deterministic" (macho == macho2)
  -- The chained payload must stay within the Codesign page-hash
  -- bound on real emitter output companions.
  chained <- expectRight ref "int-chained-emit" (emitChainedFixups imageBase chainedTargets)
  ok ref "int-chained-page-bound" (B.length chained <= 4096)
  _ <- expectRight ref "int-chained-audit" (auditChainedFixups chained)
  -- A W+X PT_LOAD on the real ELF image still fails the W^X audit.
  phoff <- expectRight ref "int-elf-phoff" (getU64LEc elfImg 32)
  let loadFlagsOff = fromIntegral phoff + 56 + 4
  wxImg <- expectRight ref "int-elf-patch-wx" (patchU32LE elfImg loadFlagsOff 7)
  case auditElfImage wxImg of
    Right _ -> ok ref "int-elf-neg-wx" False
    Left e -> okContains ref "int-elf-neg-wx" "W+X" e
  return (macho, elfImg)

runTool :: Counts -> FilePath -> [String] -> IO ()
runTool ref tool args = do
  found <- findExecutable tool
  case found of
    Nothing -> putStrLn ("SKIP: " ++ tool ++ " not on PATH (oracle deferred)")
    Just toolPath -> do
      (code, out, err) <- readProcessWithExitCode toolPath args ""
      let pass = code == ExitSuccess && not (null out)
      ok ref ("ext-" ++ tool) pass
      if pass
        then return ()
        else hPutStrLn stderr ("FAIL: " ++ tool ++ " output: " ++ take 500 (out ++ err))

unitExternal :: Counts -> FilePath -> FilePath -> IO ()
unitExternal ref machoPath elfPath = do
  runTool ref "otool" ["-l", machoPath]
  runTool ref "llvm-readobj" ["--file-headers", machoPath]
  runTool ref "llvm-readobj" ["--file-headers", elfPath]
  runTool ref "llvm-objdump" ["--section-headers", elfPath]

-- ------------------------------------------------------------ main

run :: Counts -> Maybe String -> IO ()
run ref emitDir = do
  pdBlob <- unitPdata ref
  xdBlob <- unitXdata ref
  (tlsDir, tlsCbs) <- unitTls ref
  cfBlob <- unitChained ref
  unitWX ref
  (macho, elfImg) <- unitIntegration ref
  case emitDir of
    Nothing -> return ()
    Just dir -> do
      B.writeFile (dir ++ "/pdata.bin") pdBlob
      B.writeFile (dir ++ "/xdata.bin") xdBlob
      B.writeFile (dir ++ "/tls-dir.bin") tlsDir
      B.writeFile (dir ++ "/tls-callbacks.bin") tlsCbs
      B.writeFile (dir ++ "/chained-fixups.bin") cfBlob
      B.writeFile (dir ++ "/sample-macho.bin") macho
      B.writeFile (dir ++ "/sample-elfexec.bin") elfImg
      unitExternal ref (dir ++ "/sample-macho.bin") (dir ++ "/sample-elfexec.bin")
      -- Count the external-oracle outcomes once against the samples.
      ok
        ref
        "ext-samples-present"
        ( (B.length macho > 4096)
            && (B.length elfImg > 64)
            && (B.length cfBlob == 40 + 8 * length chainedTargets)
        )

main :: IO ()
main = do
  args <- getArgs
  emitDir <- case args of
    [] -> return Nothing
    [dir] -> return (Just dir)
    (_ : _ : _) -> do
      hPutStrLn stderr "usage: image-writer-pe-chained-check [--emit-dir DIR]"
      exitFailure
  ref <- newIORef (0, 0)
  run ref emitDir
  (passed, failed) <- readIORef ref
  putStrLn ("IMAGE-WRITER-PE-CHAINED: " ++ show passed ++ " passed, " ++ show failed ++ " failed")
  if failed == 0
    then return ()
    else exitFailure
