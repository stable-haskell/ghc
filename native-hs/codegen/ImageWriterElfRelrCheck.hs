-- SPDX-License-Identifier: Apache-2.0
-- | Acceptance gate for the Slot 8B RELR + standalone Mach-O lane.
--
-- Builds deterministic ELF64 @DT_RELR@ packed relocation sections and
-- @.dynamic@ fragments plus complete standalone Mach-O 64 @arm64@
-- executables with 'ImageWriterElfRelr', audits them back, replays the
-- real 'ElfWriter' emitter output through the Slot 8D auditor (proving
-- lane coexistence and the @W^X@ contract), and cross-checks the
-- emitted images with third-party readers (@otool@, @llvm-readobj@,
-- Apple @codesign@) whenever they are installed.
--
-- INV-QUAL-007 triad for the Slot 8B defect class (missing packed
-- relative-relocation and signed-standalone-emitter coverage):
--
-- Regression: the exact two-word RELR golden encoding for
-- @[0x1000, 0x1008]@, the four-entry @.dynamic@ shape, the ten-command
-- standalone header pins (@LC_MAIN@, @LC_DATA_IN_CODE@,
-- @LC_DATA_IN_CODE@, @__PAGEZERO@), the ad-hoc CodeDirectory shape, and two full emission
-- CodeDirectory shape, and two full emission runs over identical inputs
-- staying byte-identical are all pinned.
--
-- Positive (+): valid boundary and real-corpus inputs pass, namely
-- dense 63-slot bitmap runs (a 201-offset PIE corpus), sparse
-- multi-base sections, well-formed dynamic fragments, complete
-- standalone images verifying through the Slot 8D codesign auditor,
-- real ELF64 emitter images verifying through the Slot 8D ELF auditor,
-- and clean third-party reader runs.
--
-- Negative (-): corrupt, truncated, and malicious inputs are rejected
-- fail-closed, namely unsorted/overlapping/zero/unaligned RELR
-- offsets, truncated sections, first-word parity inversions, bitmap
-- @LSB@ flips, unaligned pointer strides, empty bitmaps,
-- non-ascending decodes, missing/duplicated dynamic tags, bad
-- @DT_RELRENT@\/@DT_RELRSZ@, unterminated dynamics, tampered Mach-O
-- pages, @W+X@ segments (Mach-O and ELF), invalid @__PAGEZERO@
-- bounds, empty @LC_FUNCTION_STARTS@ payloads, and truncated images.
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
import ImageWriterElfAudit (auditElfImage)
import ImageWriterElfRelr
  ( RelrDynamicReport (..)
  , RelrMachOReport (..)
  , RelrReport (..)
  , auditRelr
  , auditRelrDynamic
  , auditRelrMachO
  , decodeRelr
  , dtRelr
  , dtRelrent
  , dtRelrsz
  , emitRelrDynamic
  , emitRelrMachO
  , encodeRelr
  )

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

-- | @movz x0, #42; ret@: freestanding entry stub, no relocations.
ret42 :: B.ByteString
ret42 = B.pack [0x40, 0x05, 0x80, 0xD2, 0xC0, 0x03, 0x5F, 0xD6]

-- | PIE-style base for the RELR corpora.
relrBase :: Word64
relrBase = 0x555555554000

-- | Small sparse corpus: two bitmap groups plus an isolated address.
sparseCorpus :: [Word64]
sparseCorpus = [0x1000, 0x1008, 0x2000, 0x2008, 0x2010]

-- | Dense 201-offset corpus: 8-byte-stride followers that fill four
-- 63-slot bitmap windows (three full groups of 64 plus a final group
-- of 9: four base addresses plus four bitmap words).
denseCorpus :: [Word64]
denseCorpus = [relrBase + fromIntegral i * 8 | i <- [0 .. 200 :: Int]]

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

patchU64LE :: B.ByteString -> Int -> Word64 -> Either String B.ByteString
patchU64LE bs off w
  | off < 0 || off + 8 > B.length bs = Left "patchU64LE: out of bounds"
  | otherwise = do
      lo <- patchU32LE bs off (fromIntegral (w .&. 0xFFFFFFFF))
      patchU32LE lo (off + 4) (fromIntegral (w `shiftR` 32))

-- | File offset of the @LC_SEGMENT_64@ command carrying @name@.
findSegOff :: B.ByteString -> String -> Either String Int
findSegOff bs name = do
  ncmds <- getU32LEc bs 16
  go 32 (fromIntegral ncmds)
  where
    go :: Int -> Int -> Either String Int
    go off n
      | n == 0 = Left ("check: no " ++ name ++ " segment")
      | n < 0 = Left "check: negative ncmds"
      | otherwise = do
          cmd <- getU32LEc bs off
          size <- getU32LEc bs (off + 4)
          if size < 8 || off + fromIntegral size > B.length bs
            then Left "check: bad load-command size"
            else
              if cmd == 0x19 && isName off
                then Right off
                else go (off + fromIntegral size) (n - 1)
    isName off =
      B.take (length name) (B.drop (off + 8) bs)
        == B.pack (map (fromIntegral . fromEnum) name)

-- | File offset of the load command @cmd@.
findCmdOff :: B.ByteString -> Word32 -> Either String Int
findCmdOff bs want = do
  ncmds <- getU32LEc bs 16
  go 32 (fromIntegral ncmds)
  where
    go :: Int -> Int -> Either String Int
    go off n
      | n == 0 = Left "check: load command not found"
      | n < 0 = Left "check: negative ncmds"
      | otherwise = do
          cmd <- getU32LEc bs off
          size <- getU32LEc bs (off + 4)
          if size < 8 || off + fromIntegral size > B.length bs
            then Left "check: bad load-command size"
            else
              if cmd == want
                then Right off
                else go (off + fromIntegral size) (n - 1)

-- ------------------------------------------------------------ RELR unit

unitRelr :: Counts -> IO B.ByteString
unitRelr ref = do
  -- Regression: exact two-word golden encoding for [0x1000, 0x1008]:
  -- one even base address plus the bitmap word 0b11 (bit 1 marks the
  -- single follower slot at base + 8).
  golden <- expectRight ref "rr-emit-golden" (encodeRelr [0x1000, 0x1008])
  ok
    ref
    "rr-golden-bytes"
    ( B.unpack golden
        == [0x00, 0x10, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x03, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]
    )
  rep <- expectRight ref "rr-audit-golden" (auditRelr golden [0x1000, 0x1008])
  ok ref "rr-report-offsets" (rrOffsets rep == [0x1000, 0x1008])
  ok ref "rr-report-words" (rrWordCount rep == 2)
  -- Positive: empty section, sparse multi-base corpus, determinism.
  empty <- expectRight ref "rr-emit-empty" (encodeRelr [])
  ok ref "rr-empty-bytes" (B.null empty)
  decodedEmpty <- expectRight ref "rr-decode-empty" (decodeRelr empty)
  ok ref "rr-empty-roundtrip" (null decodedEmpty)
  sparse <- expectRight ref "rr-emit-sparse" (encodeRelr sparseCorpus)
  decodedSparse <- expectRight ref "rr-decode-sparse" (decodeRelr sparse)
  ok ref "rr-sparse-roundtrip" (decodedSparse == sparseCorpus)
  ok ref "rr-sparse-words" (B.length sparse == 4 * 8)
  sparse2 <- expectRight ref "rr-emit-sparse2" (encodeRelr sparseCorpus)
  ok ref "rr-deterministic" (sparse == sparse2)
  _ <- expectRight ref "rr-audit-sparse" (auditRelr sparse sparseCorpus)
  -- Positive: dense 63-slot bitmaps across a PIE binary (201 offsets
  -- pack into four address-plus-bitmap groups: 8 words).
  dense <- expectRight ref "rr-emit-dense" (encodeRelr denseCorpus)
  ok ref "rr-dense-words" (B.length dense == 8 * 8)
  decodedDense <- expectRight ref "rr-decode-dense" (decodeRelr dense)
  ok ref "rr-dense-roundtrip" (decodedDense == denseCorpus)
  _ <- expectRight ref "rr-audit-dense" (auditRelr dense denseCorpus)
  -- Negative: emission refuses bad inputs fail-closed.
  okFails ref "rr-neg-unsorted" (encodeRelr [0x2000, 0x1000 :: Word64])
  okFails ref "rr-neg-overlap" (encodeRelr [0x1000, 0x1000 :: Word64])
  okFails ref "rr-neg-zero" (encodeRelr [0x0 :: Word64])
  okFails ref "rr-neg-unaligned" (encodeRelr [0x1001 :: Word64])
  okFails ref "rr-neg-unaligned-stride" (encodeRelr [0x1000, 0x1004 :: Word64])
  -- Negative: truncated sections fail closed.
  okFails ref "rr-neg-truncated" (decodeRelr (B.take (B.length dense - 1) dense))
  okFails ref "rr-neg-truncated-word" (decodeRelr (B.take 7 dense))
  -- Negative: a first word with its LSB set is a bitmap without a
  -- base (odd/even parity inversion on an address word).
  case decodeRelr (B.pack [0x01, 0x10, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]) of
    Right _ -> ok ref "rr-neg-parity-base" False
    Left e -> okContains ref "rr-neg-parity-base" "parity" e
  -- Negative: flipping a bitmap word's LSB back to 0 collapses it to
  -- a tiny even address below the high-water mark.
  let bitmapOff = B.length golden - 8
  flippedBitmap <- expectRight ref "rr-flip-bitmap" (patchU32LE golden bitmapOff 2)
  case decodeRelr flippedBitmap of
    Right _ -> ok ref "rr-neg-parity-bitmap" False
    Left e -> okContains ref "rr-neg-parity-bitmap" "unaligned" e
  -- Negative: an even word off the 8-byte stride is refused.
  let badStride =
        B.concat
          [ B.take 8 golden
          , B.pack [0x02, 0x20, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]
          ]
  case decodeRelr badStride of
    Right _ -> ok ref "rr-neg-stride" False
    Left e -> okContains ref "rr-neg-stride" "stride" e
  -- Negative: an empty bitmap word (only the marker bit) is refused.
  let emptyBitmap = B.concat [B.take 8 golden, B.pack [0x01, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]]
  okFails ref "rr-neg-empty-bitmap" (decodeRelr emptyBitmap)
  -- Negative: a second base below the high-water mark is refused.
  let nonAsc =
        B.concat
          [ B.take 8 golden
          , B.pack [0x00, 0x08, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]
          ]
  case decodeRelr nonAsc of
    Right _ -> ok ref "rr-neg-nonascending" False
    Left e -> okContains ref "rr-neg-nonascending" "non-ascending" e
  return dense

-- ------------------------------------------------------------ dynamic unit

unitDynamic :: Counts -> IO B.ByteString
unitDynamic ref = do
  dense <- expectRight ref "dyn-relr" (encodeRelr denseCorpus)
  let nwords = B.length dense `div` 8
  -- Regression: exact four-entry .dynamic shape (DT_RELR=36,
  -- DT_RELRSZ=35, DT_RELRENT=37, DT_NULL).
  let dyn = emitRelrDynamic 0x400000 nwords
  ok ref "dyn-emit" (B.length dyn == 64)
  tag0 <- expectRight ref "dyn-tag0" (getU64LEc dyn 0)
  ok ref "dyn-tag0-val" (tag0 == dtRelr)
  ok ref "dyn-tag-values" (dtRelrsz == 35 && dtRelrent == 37)
  entsize <- expectRight ref "dyn-entsize" (getU64LEc dyn 40)
  ok ref "dyn-entsize-val" (entsize == 8)
  rep <- expectRight ref "dyn-audit" (auditRelrDynamic dyn nwords)
  ok ref "dyn-report-addr" (rdrAddr rep == 0x400000)
  ok ref "dyn-report-size" (rdrSize rep == fromIntegral nwords * 8)
  let dyn2 = emitRelrDynamic 0x400000 nwords
  ok ref "dyn-deterministic" (dyn == dyn2)
  -- Negative: corrupted dynamic fragments fail closed.
  okFails ref "dyn-neg-truncated" (auditRelrDynamic (B.take (B.length dyn - 8) dyn) nwords)
  noEnt <- expectRight ref "dyn-drop-entrent" (Right (B.take 32 dyn `B.append` B.drop 48 dyn))
  okFails ref "dyn-neg-missing-entrent" (auditRelrDynamic noEnt nwords)
  badEnt <- expectRight ref "dyn-patch-entsize" (patchU64LE dyn 40 16)
  case auditRelrDynamic badEnt nwords of
    Right _ -> ok ref "dyn-neg-bad-entsize" False
    Left e -> okContains ref "dyn-neg-bad-entsize" "DT_RELRENT" e
  badSize <- expectRight ref "dyn-patch-relrsz" (patchU64LE dyn 24 (fromIntegral nwords * 8 + 8))
  case auditRelrDynamic badSize nwords of
    Right _ -> ok ref "dyn-neg-bad-relrsz" False
    Left e -> okContains ref "dyn-neg-bad-relrsz" "DT_RELRSZ" e
  noNull <- expectRight ref "dyn-drop-null" (Right (B.take 48 dyn))
  okFails ref "dyn-neg-missing-null" (auditRelrDynamic noNull nwords)
  return dyn

-- ------------------------------------------------------------ Mach-O + ELF unit

unitMachO :: Counts -> IO (B.ByteString, B.ByteString)
unitMachO ref = do
  img <- expectRight ref "macho-emit" (emitRelrMachO ret42 "relr8b")
  rep <- expectRight ref "macho-audit" (auditRelrMachO img)
  -- Regression pins: twelve load commands, LC_MAIN/LC_BUILD_VERSION/
  -- LC_DATA_IN_CODE present, __PAGEZERO bounds, __LINKEDIT table
  -- coverage, Codesign identity and page budget.
  ncmds <- expectRight ref "macho-ncmds" (getU32LEc img 16)
  ok ref "macho-ncmds-val" (ncmds == 12)
  _ <- expectRight ref "macho-has-buildver" (findCmdOff img 0x32)
  ok ref "macho-ident" (rmorIdent rep == "relr8b")
  ok ref "macho-slots" (rmorSlots rep >= 4 && rmorSlots rep <= 16)
  ok ref "macho-codelimit" (rmorCodeLimit rep > 4096 && rmorCodeLimit rep <= B.length img)
  ok ref "macho-entryoff" (rmorEntryOff rep > 32 && rmorEntryOff rep < 4096)
  filetype <- expectRight ref "macho-filetype" (getU32LEc img 12)
  ok ref "macho-filetype-val" (filetype == 2)
  _ <- expectRight ref "macho-has-main" (findCmdOff img 0x80000028)
  _ <- expectRight ref "macho-has-dataincode" (findCmdOff img 0x29)
  _ <- expectRight ref "macho-has-dylinker" (findCmdOff img 0xE)
  fixOff <- expectRight ref "macho-has-fixups" (findCmdOff img 0x80000034)
  _ <- expectRight ref "macho-has-funcstarts" (findCmdOff img 0x26)
  -- Regression: the chained payload is a real dyld header (version 0,
  -- starts at 32, zero imports with format 1) over four chainless
  -- segments; See Note [Standalone Mach-O layout].
  fixDataOff <- expectRight ref "macho-fixdataoff" (getU32LEc img (fixOff + 8))
  fixDataSize <- expectRight ref "macho-fixdatasize" (getU32LEc img (fixOff + 12))
  ok ref "macho-fixsize" (fixDataSize == 52)
  fixVer <- expectRight ref "macho-fixver" (getU32LEc img (fromIntegral fixDataOff))
  ok ref "macho-fixver-val" (fixVer == 0)
  fixStartsOff <- expectRight ref "macho-fixstartsoff" (getU32LEc img (fromIntegral fixDataOff + 4))
  ok ref "macho-fixstartsoff-val" (fixStartsOff == 32)
  fixStartsCount <- expectRight ref "macho-fixstartscount" (getU32LEc img (fromIntegral fixDataOff + 8))
  ok ref "macho-fixstartscount-val" (fixStartsCount == 20)
  fixImports <- expectRight ref "macho-fiximports" (getU32LEc img (fromIntegral fixDataOff + 16))
  ok ref "macho-fiximports-val" (fixImports == 0)
  fixFormat <- expectRight ref "macho-fixformat" (getU32LEc img (fromIntegral fixDataOff + 20))
  ok ref "macho-fixformat-val" (fixFormat == 1)
  fixSegs <- expectRight ref "macho-fixsegs" (getU32LEc img (fromIntegral fixDataOff + 32))
  ok ref "macho-fixsegs-val" (fixSegs == 4)
  linkOff <- expectRight ref "macho-linkedit" (findSegOff img "__LINKEDIT")
  linkProt <- expectRight ref "macho-linkedit-prot" (getU32LEc img (linkOff + 60))
  ok ref "macho-linkedit-prot-val" (linkProt == 1)
  sigOff <- expectRight ref "macho-has-codesig" (findCmdOff img 0x1D)
  sigDataOff <- expectRight ref "macho-sigdataoff" (getU32LEc img (sigOff + 8))
  ok ref "macho-sigalign" (fromIntegral sigDataOff `mod` (16 :: Int) == 0)
  img2 <- expectRight ref "macho-emit2" (emitRelrMachO ret42 "relr8b")
  ok ref "macho-deterministic" (img == img2)
  -- Negative: fail-closed mutations.
  okFails ref "macho-neg-magic" (auditRelrMachO (flipByte 0 img))
  okFails ref "macho-neg-code-tamper" (auditRelrMachO (flipByte 4096 img))
  okFails ref "macho-neg-truncate" (auditRelrMachO (B.take (B.length img - 200) img))
  textOff <- expectRight ref "macho-textoff" (findSegOff img "__TEXT")
  badMax <- expectRight ref "macho-patch-max" (patchU32LE img (textOff + 56) 7)
  badWX <- expectRight ref "macho-patch-init" (patchU32LE badMax (textOff + 60) 7)
  case auditRelrMachO badWX of
    Right _ -> ok ref "macho-neg-wx" False
    Left e -> okContains ref "macho-neg-wx" "W+X" e
  pzOff <- expectRight ref "macho-pzoff" (findSegOff img "__PAGEZERO")
  -- Shrink the guard page in lockstep (vmaddr 0x4000, matching
  -- vmsize) so the shared codesign disjointness proof still holds and
  -- the lane's own __PAGEZERO pin is what fires.
  shrunkAddr <- expectRight ref "macho-patch-pzaddr" (patchU64LE img (pzOff + 24) 0x4000)
  badVmaddr <- expectRight ref "macho-patch-pzsize-addr" (patchU64LE shrunkAddr (pzOff + 32) 0xFFFFC000)
  case auditRelrMachO badVmaddr of
    Right _ -> ok ref "macho-neg-pagezero-addr" False
    Left e -> okContains ref "macho-neg-pagezero-addr" "vmaddr" e
  -- A shorter (but still aligned and disjoint) guard vmsize keeps the
  -- shared audit green and trips only the lane's vmsize pin.
  badVmsize <- expectRight ref "macho-patch-pzsize" (patchU64LE img (pzOff + 32) 0xFFFFC000)
  case auditRelrMachO badVmsize of
    Right _ -> ok ref "macho-neg-pagezero-size" False
    Left e -> okContains ref "macho-neg-pagezero-size" "vmsize" e
  fsOff <- expectRight ref "macho-fsoff" (findCmdOff img 0x26)
  emptyFs <- expectRight ref "macho-patch-fs" (patchU32LE img (fsOff + 12) 0)
  okFails ref "macho-neg-empty-funcstarts" (auditRelrMachO emptyFs)
  -- A flipped chained-payload byte breaks the covering page digest.
  case auditRelrMachO (flipByte (fromIntegral fixDataOff) img) of
    Right _ -> ok ref "macho-neg-fixups-tamper" False
    Left e -> okContains ref "macho-neg-fixups-tamper" "page hash" e
  -- A shrunken __LINKEDIT file range strands every dyld table outside
  -- it while the tables stay decodable.
  smallLink <- expectRight ref "macho-patch-linksize" (patchU32LE img (linkOff + 48) 8)
  case auditRelrMachO smallLink of
    Right _ -> ok ref "macho-neg-outside-linkedit" False
    Left e -> okContains ref "macho-neg-outside-linkedit" "__LINKEDIT" e
  -- ELF side: a W+X PT_LOAD on real emitter output still fails the
  -- Slot 8D W^X audit (covers the ELF writable+exec negative).
  let atoms = [mkAtom LinuxArm64 "s8b.entry" ret42 B.empty 4 [] ["main"] []]
  elfImg <- expectRight ref "elf-emit" (emitElf ElfExec ElfAarch64 atoms "main")
  _ <- expectRight ref "elf-wx" (auditElfImage elfImg)
  phoff <- expectRight ref "elf-phoff" (getU64LEc elfImg 32)
  let loadFlagsOff = fromIntegral phoff + 56 + 4
  wxImg <- expectRight ref "elf-patch-wx" (patchU32LE elfImg loadFlagsOff 7)
  case auditElfImage wxImg of
    Right _ -> ok ref "elf-neg-wx" False
    Left e -> okContains ref "elf-neg-wx" "W+X" e
  return (img, elfImg)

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

-- | Exit-code-only Apple oracles: @codesign --verify@ and @dyld_info@
-- print nothing on the success path (diagnostics go to stderr), so
-- only the exit code is significant (unlike @otool@, whose output must
-- be nonempty). Runs only where the tool is installed (macOS hosts).
runExitOnly :: Counts -> String -> FilePath -> [String] -> IO ()
runExitOnly ref name tool args = do
  found <- findExecutable tool
  case found of
    Nothing -> putStrLn ("SKIP: " ++ tool ++ " not on PATH (oracle deferred)")
    Just toolPath -> do
      (code, _out, err) <- readProcessWithExitCode toolPath args ""
      let pass = code == ExitSuccess
      ok ref ("ext-" ++ name) pass
      if pass
        then return ()
        else hPutStrLn stderr ("FAIL: " ++ tool ++ " output: " ++ take 500 err)

-- Note: the legacy @dyld_info -fixups@ rebase-opcode printer is not
-- used: it segfaults on this chainless image (zero imports, zero
-- chains), while the modern @-fixup_chains@ printer, @-exports@, dyld
-- itself, and @codesign --verify@ all accept the same bytes.
unitExternal :: Counts -> FilePath -> FilePath -> IO ()
unitExternal ref machoPath elfPath = do
  runTool ref "otool" ["-l", machoPath]
  runTool ref "dyld_info" ["-fixup_chains", machoPath]
  runTool ref "dyld_info" ["-exports", machoPath]
  runTool ref "llvm-readobj" ["--file-headers", machoPath]
  runTool ref "llvm-readobj" ["--file-headers", elfPath]

-- ------------------------------------------------------------ main

run :: Counts -> Maybe String -> IO ()
run ref emitDir = do
  _dense <- unitRelr ref
  dyn <- unitDynamic ref
  (macho, elfImg) <- unitMachO ref
  case emitDir of
    Nothing -> return ()
    Just dir -> do
      B.writeFile (dir ++ "/relr-packed.bin") _dense
      B.writeFile (dir ++ "/relr-dynamic.bin") dyn
      B.writeFile (dir ++ "/sample-macho-standalone.bin") macho
      B.writeFile (dir ++ "/sample-elfexec.bin") elfImg
      unitExternal ref (dir ++ "/sample-macho-standalone.bin") (dir ++ "/sample-elfexec.bin")
      runExitOnly ref "codesign" "codesign" ["--verify", dir ++ "/sample-macho-standalone.bin"]
      -- Count the external-oracle outcomes once against the samples.
      ok ref "ext-samples-present" ((B.length macho > 8192) && (B.length elfImg > 64))

main :: IO ()
main = do
  args <- getArgs
  emitDir <- case args of
    [] -> return Nothing
    [dir] -> return (Just dir)
    (_ : _ : _) -> do
      hPutStrLn stderr "usage: image-writer-elf-relr-check [--emit-dir DIR]"
      exitFailure
  ref <- newIORef (0, 0)
  run ref emitDir
  (passed, failed) <- readIORef ref
  putStrLn ("IMAGE-WRITER-ELF-RELR: " ++ show passed ++ " passed, " ++ show failed ++ " failed")
  if failed == 0
    then return ()
    else exitFailure
