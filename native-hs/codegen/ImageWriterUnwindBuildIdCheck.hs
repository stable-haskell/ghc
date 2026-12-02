-- SPDX-License-Identifier: Apache-2.0
-- | Acceptance gate for the Slot 8B unwind/build-ID lane.
--
-- Builds deterministic @LC_FUNCTION_STARTS@ tables, single-page
-- @__unwind_info@ bodies, and @.note.gnu.build-id@ payloads with
-- 'ImageWriterUnwindBuildId', audits them back, replays the real
-- 'MachOWriter'/'ElfWriter' emitter outputs through the Slot 8D
-- auditors (proving lane coexistence), and cross-checks the emitted
-- images with third-party readers (@otool@, @llvm-readobj@,
-- @llvm-objdump@) whenever they are installed.
--
-- INV-QUAL-007 triad for the Slot 8B defect class (missing unwind and
-- build-ID coverage over image-writer output):
--
-- Regression: the exact ULEB128 golden bytes for @[0x1000]@, the exact
-- 12-byte note header plus @"GNU"@ name, the @__unwind_info@ version-1
-- single-regular-page shape, and two full emission runs over identical
-- inputs staying byte-identical are all pinned.
--
-- Positive (+): valid boundary and real-corpus inputs pass, namely
-- multi-function delta tables (including a 256-function corpus and the
-- empty table), single-page unwind bodies with sorted offsets, notes
-- whose digests match the canonical @code <> rodata@ order, aligned
-- @PT_NOTE@ placements, real Mach-O/ELF64 emitter images verifying
-- through the Slot 8D auditors, and clean third-party reader runs.
--
-- Negative (-): corrupt, truncated, and malicious inputs are rejected
-- fail-closed, namely unsorted/overlapping function addresses, zero
-- (non-positive) deltas, truncated ULEBs, missing terminators,
-- trailing bytes, accumulator-overflowing (negative-wrap) deltas,
-- unsorted/duplicate unwind offsets, zero compact encodings, truncated
-- unwind headers/pages/entries, corrupted @n_namesz@/@n_descsz@/
-- @n_type@/name/digest note fields, misaligned note placements, and
-- swapped canonical section order.
module Main (main) where

import qualified Data.ByteString as B
import Data.Bits (shiftL, shiftR, xor, (.&.), (.|.))
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Word (Word32, Word64)
import System.Directory (findExecutable)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitFailure)
import System.IO (hPutStrLn, stderr)
import System.Process (readProcessWithExitCode)
import CodeAtom (ArchABI (..), mkAtom)
import ElfWriter (ElfKind (..), ElfMachine (..), emitElf)
import ImageWriterCodesign (auditMachOCodesign)
import ImageWriterElfAudit (auditElfImage)
import ImageWriterUnwindBuildId
  ( BuildIdReport (..)
  , FunctionStartsReport (..)
  , UnwindReport (..)
  , auditBuildIdNote
  , auditFunctionStarts
  , auditNotePlacement
  , auditUnwindInfo
  , decodeFunctionStarts
  , emitBuildIdNote
  , emitFunctionStarts
  , emitUnwindInfo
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

-- | Fixed 8-byte rodata section for the canonical build-ID digest.
rodata8 :: B.ByteString
rodata8 = B.pack [0xDE, 0xAD, 0xBE, 0xEF, 0x00, 0x11, 0x22, 0x33]

-- | Small multi-function address corpus (sorted, disjoint).
funcAddrs :: [Word64]
funcAddrs = [0x1000, 0x1040, 0x2000, 0x10000]

-- | Sorted (@offset, @encoding@) unwind corpus with nonzero encodings.
unwindCorpus :: [(Word32, Word32)]
unwindCorpus = [(0x100, 0x02000000), (0x140, 0x01000000), (0x300, 0x02000001)]

flipByte :: Int -> B.ByteString -> B.ByteString
flipByte off bs
  | off < 0 || off >= B.length bs = bs
  | otherwise =
      B.concat [B.take off bs, B.singleton (B.index bs off `xor` 0xFF), B.drop (off + 1) bs]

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

-- ------------------------------------------------------------ function-starts unit

unitFunctionStarts :: Counts -> IO B.ByteString
unitFunctionStarts ref = do
  -- Regression: exact golden bytes for the single-function table.
  single <- expectRight ref "fs-emit-single" (emitFunctionStarts [0x1000])
  ok ref "fs-golden-bytes" (B.unpack single == [0x80, 0x20, 0x00])
  rep <- expectRight ref "fs-audit-single" (auditFunctionStarts single [0x1000])
  ok ref "fs-report-addrs" (fsrAddresses rep == [0x1000])
  ok ref "fs-report-size" (fsrByteSize rep == 3)
  -- Positive: empty table, multi-function corpus, determinism.
  empty <- expectRight ref "fs-emit-empty" (emitFunctionStarts [])
  ok ref "fs-empty-bytes" (B.unpack empty == [0x00])
  decodedEmpty <- expectRight ref "fs-decode-empty" (decodeFunctionStarts empty)
  ok ref "fs-empty-roundtrip" (null decodedEmpty)
  multi <- expectRight ref "fs-emit-multi" (emitFunctionStarts funcAddrs)
  decoded <- expectRight ref "fs-decode-multi" (decodeFunctionStarts multi)
  ok ref "fs-multi-roundtrip" (decoded == funcAddrs)
  multi2 <- expectRight ref "fs-emit-multi2" (emitFunctionStarts funcAddrs)
  ok ref "fs-deterministic" (multi == multi2)
  let corpus = [0x1000 + fromIntegral i * 0x10 | i <- [0 .. 255 :: Int]]
  big <- expectRight ref "fs-emit-corpus" (emitFunctionStarts corpus)
  decodedBig <- expectRight ref "fs-decode-corpus" (decodeFunctionStarts big)
  ok ref "fs-corpus-roundtrip" (decodedBig == corpus)
  _ <- expectRight ref "fs-audit-corpus" (auditFunctionStarts big corpus)
  -- Negative: unsorted/overlapping addresses refused at emission.
  okFails ref "fs-neg-unsorted" (emitFunctionStarts [0x2000, 0x1000 :: Word64])
  okFails ref "fs-neg-overlap" (emitFunctionStarts [0x1000, 0x1000 :: Word64])
  okFails ref "fs-neg-zero-addr" (emitFunctionStarts [0x0 :: Word64])
  -- Negative: truncated streams, missing terminators, trailing bytes.
  okFails ref "fs-neg-truncated" (decodeFunctionStarts (B.take (B.length multi - 1) multi))
  okFails ref "fs-neg-mid-uleb" (decodeFunctionStarts (B.take 1 single))
  okFails ref "fs-neg-empty-input" (decodeFunctionStarts B.empty)
  okFails ref "fs-neg-trailing" (decodeFunctionStarts (B.snoc multi 0x01))
  -- Negative: a delta that wraps the Word64 accumulator steps
  -- backwards, which is the unsigned encoding of a negative delta.
  let wrapStream = B.pack (replicate 9 0xFF ++ [0x01, 0x01, 0x00])
  case decodeFunctionStarts wrapStream of
    Right _ -> ok ref "fs-neg-negative-wrap" False
    Left e -> okContains ref "fs-neg-negative-wrap" "negative" e
  return multi

-- ------------------------------------------------------------ unwind unit

unitUnwind :: Counts -> IO B.ByteString
unitUnwind ref = do
  body <- expectRight ref "uw-emit" (emitUnwindInfo unwindCorpus)
  -- Regression: exact single-regular-page shape and size.
  ok ref "uw-size" (B.length body == 28 + 12 + 12 + 3 * 8)
  ok ref "uw-version-byte" (B.index body 0 == 1)
  rep <- expectRight ref "uw-audit" (auditUnwindInfo body)
  ok ref "uw-roundtrip" (uwrEntries rep == unwindCorpus)
  body2 <- expectRight ref "uw-emit2" (emitUnwindInfo unwindCorpus)
  ok ref "uw-deterministic" (body == body2)
  -- Positive: the empty profile audits to no entries.
  emptyBody <- expectRight ref "uw-emit-empty" (emitUnwindInfo [])
  ok ref "uw-empty-size" (B.length emptyBody == 28)
  emptyRep <- expectRight ref "uw-audit-empty" (auditUnwindInfo emptyBody)
  ok ref "uw-empty-roundtrip" (null (uwrEntries emptyRep))
  -- Negative: emission refuses unsorted, overlapping, and zero encodings.
  okFails ref "uw-neg-unsorted" (emitUnwindInfo [(0x200, 0x02000000), (0x100, 0x02000000)])
  okFails ref "uw-neg-overlap" (emitUnwindInfo [(0x100, 0x02000000), (0x100, 0x01000000)])
  okFails ref "uw-neg-zero-enc" (emitUnwindInfo [(0x100, 0x00000000)])
  -- Negative: truncated and corrupted bodies fail closed.
  okFails ref "uw-neg-trunc-header" (auditUnwindInfo (B.take 10 body))
  okFails ref "uw-neg-trunc-page" (auditUnwindInfo (B.take 40 body))
  okFails ref "uw-neg-trunc-entries" (auditUnwindInfo (B.take (B.length body - 4) body))
  okFails ref "uw-neg-trailing" (auditUnwindInfo (B.snoc body 0x00))
  case auditUnwindInfo (flipByte 0 body) of
    Right _ -> ok ref "uw-neg-version" False
    Left e -> okContains ref "uw-neg-version" "version" e
  return body

-- ------------------------------------------------------------ build-ID unit

unitBuildId :: Counts -> IO B.ByteString
unitBuildId ref = do
  let note = emitBuildIdNote ret42 rodata8
  -- Regression: exact 48-byte note with the pinned 12-byte header.
  ok ref "bid-size" (B.length note == 48)
  ok ref
    "bid-header"
    (B.unpack (B.take 16 note)
      == [0x04, 0x00, 0x00, 0x00, 0x20, 0x00, 0x00, 0x00, 0x03, 0x00, 0x00, 0x00, 0x47, 0x4E, 0x55, 0x00])
  rep <- expectRight ref "bid-audit" (auditBuildIdNote note ret42 rodata8)
  ok ref "bid-digest-size" (B.length (bidrDigest rep) == 32)
  ok ref "bid-deterministic" (note == emitBuildIdNote ret42 rodata8)
  -- Positive: aligned PT_NOTE placements verify.
  _ <- expectRight ref "bid-place-0" (auditNotePlacement 0)
  _ <- expectRight ref "bid-place-4" (auditNotePlacement 4)
  _ <- expectRight ref "bid-place-48" (auditNotePlacement 48)
  -- Negative: corrupted note fields fail closed.
  okFails ref "bid-neg-namesz" (auditBuildIdNote (flipByte 0 note) ret42 rodata8)
  okFails ref "bid-neg-descsz" (auditBuildIdNote (flipByte 4 note) ret42 rodata8)
  okFails ref "bid-neg-type" (auditBuildIdNote (flipByte 8 note) ret42 rodata8)
  okFails ref "bid-neg-name" (auditBuildIdNote (flipByte 12 note) ret42 rodata8)
  okFails ref "bid-neg-digest" (auditBuildIdNote (flipByte 20 note) ret42 rodata8)
  okFails ref "bid-neg-truncated" (auditBuildIdNote (B.take 40 note) ret42 rodata8)
  okFails ref "bid-neg-trailing" (auditBuildIdNote (B.snoc note 0x00) ret42 rodata8)
  -- Negative: swapped canonical section order changes the digest.
  okFails ref "bid-neg-swapped-order" (auditBuildIdNote note rodata8 ret42)
  -- Negative: misaligned and negative PT_NOTE placements fail closed.
  okFails ref "bid-neg-misaligned" (auditNotePlacement 3)
  okFails ref "bid-neg-negative-off" (auditNotePlacement (-4))
  return note

-- ------------------------------------------------------------ integration + external oracles

unitIntegration :: Counts -> IO (B.ByteString, B.ByteString)
unitIntegration ref = do
  let atomsMacho = [mkAtom DarwinArm64 "s8b.entry" ret42 B.empty 4 [] ["_main"] []]
  macho <- expectRight ref "int-macho-emit" (emitMachO atomsMacho "_main" "unwind8b")
  _ <- expectRight ref "int-macho-codesign" (auditMachOCodesign macho)
  let atomsElf = [mkAtom LinuxArm64 "s8b.entry" ret42 B.empty 4 [] ["main"] []]
  elfImg <- expectRight ref "int-elf-emit" (emitElf ElfExec ElfAarch64 atomsElf "main")
  _ <- expectRight ref "int-elf-wx" (auditElfImage elfImg)
  macho2 <- expectRight ref "int-macho-emit2" (emitMachO atomsMacho "_main" "unwind8b")
  ok ref "int-macho-deterministic" (macho == macho2)
  -- Negative: a W+X PT_LOAD on the real ELF image fails the W^X audit.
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
  fsBlob <- unitFunctionStarts ref
  uwBlob <- unitUnwind ref
  bidBlob <- unitBuildId ref
  (macho, elfImg) <- unitIntegration ref
  case emitDir of
    Nothing -> return ()
    Just dir -> do
      B.writeFile (dir ++ "/function-starts.bin") fsBlob
      B.writeFile (dir ++ "/unwind-info.bin") uwBlob
      B.writeFile (dir ++ "/buildid-note.bin") bidBlob
      B.writeFile (dir ++ "/buildid-code.bin") ret42
      B.writeFile (dir ++ "/buildid-rodata.bin") rodata8
      B.writeFile (dir ++ "/sample-macho.bin") macho
      B.writeFile (dir ++ "/sample-elfexec.bin") elfImg
      unitExternal ref (dir ++ "/sample-macho.bin") (dir ++ "/sample-elfexec.bin")
      -- Count the external-oracle outcomes once against the samples.
      ok ref "ext-samples-present" ((B.length macho > 4096) && (B.length elfImg > 64) && (B.length bidBlob == 48))

main :: IO ()
main = do
  args <- getArgs
  emitDir <- case args of
    [] -> return Nothing
    [dir] -> return (Just dir)
    (_ : _ : _) -> do
      hPutStrLn stderr "usage: image-writer-unwind-buildid-check [--emit-dir DIR]"
      exitFailure
  ref <- newIORef (0, 0)
  run ref emitDir
  (passed, failed) <- readIORef ref
  putStrLn ("IMAGE-WRITER-UNWIND-BUILDID: " ++ show passed ++ " passed, " ++ show failed ++ " failed")
  if failed == 0
    then return ()
    else exitFailure
