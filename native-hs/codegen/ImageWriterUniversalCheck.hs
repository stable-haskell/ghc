-- SPDX-License-Identifier: Apache-2.0
-- | Acceptance gate for the Slot 8B Universal (fat) Mach-O lane.
--
-- Builds deterministic @arm64@ and @x86_64@ thin slices plus @FAT_MAGIC@
-- and @FAT_MAGIC_64@ containers with 'ImageWriterUniversal', audits them
-- back, replays the @arm64@ slice through the Slot 8D codesign auditor
-- (proving lane coexistence and the @W^X@ contract), and cross-checks
-- the emitted fat file with third-party readers (@lipo@, @otool@, Apple
-- @codesign@) whenever they are installed.
--
-- INV-QUAL-007 triad for the Slot 8B defect class (missing
-- Universal/fat-container and per-slice @LC_UUID@ coverage):
--
-- Regression: the exact big-endian fat header bytes (@0xCAFEBABE@ /
-- @0xCAFEBABF@, @nfat_arch@ 2), the exact page-aligned slice offsets
-- (@16384@ for @arm64@, @4096@-aligned for @x86_64@), the thirteen-command
-- thin-slice shape (@LC_UUID@ plus ad-hoc @LC_CODE_SIGNATURE@), the
-- RFC 4122 version/variant framing of both UUIDs, and two full emission
-- runs over identical inputs staying byte-identical are all pinned.
--
-- Positive (+): valid boundary inputs verify through an independent
-- audit, namely both fat magics, exact @2^14@\/@2^12@ offset alignment,
-- disjoint slice ranges, matching inner @cputype@ values, recomputed
-- @LC_UUID@ digests, recomputed CodeDirectory page hashes, and clean
-- third-party reader runs.
--
-- Negative (-): corrupt, truncated, and malicious inputs are rejected
-- fail-closed, namely overlapping fat slice ranges, misaligned slice
-- offsets, duplicate @cputype@\/@cpusubtype@ pairs, corrupted inner
-- slice Mach-O magic values, @LC_UUID@ digest mismatches, tampered
-- @__LINKEDIT@ pages, truncated containers, bad fat magic values, and
-- swapped slice pairings at emission time.
module Main (main) where

import qualified Data.ByteString as B
import Data.Bits (shiftL, shiftR, xor, (.&.), (.|.))
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Word (Word32)
import System.Directory (findExecutable)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitFailure)
import System.IO (hPutStrLn, stderr)
import System.Process (readProcessWithExitCode)
import ImageWriterCodesign (CodesignReport (..), auditMachOCodesign)
import ImageWriterUniversal
  ( SliceArch (..)
  , SliceInfo (..)
  , UniversalReport (..)
  , auditUniversal
  , cpuArm64
  , cpuX8664
  , emitThinSlice
  , emitUniversal
  , emitUniversal64
  , fatMagic
  , fatMagic64
  )

-- ------------------------------------------------------------ harness

type Counts = IORef (Int, Int)

bump :: Counts -> Bool -> IO ()
bump ref True = modifyIORef' ref (\(p, f) -> (p + 1, f))
bump ref False = modifyIORef' ref (\(p, f) -> (p + 1, f + 1))

ok :: Counts -> String -> Bool -> IO ()
ok ref name cond = do
  bump ref cond
  if cond
    then return ()
    else hPutStrLn stderr ("FAIL: " ++ name)

okFails :: Counts -> String -> Either String a -> IO ()
okFails ref name r = case r of
  Left _failure -> bump ref True
  Right _unexpected -> do
    bump ref False
    hPutStrLn stderr ("FAIL (expected failure): " ++ name)

okContains :: Counts -> String -> String -> String -> IO ()
okContains ref name needle haystack = ok ref name (contains needle haystack)
  where
    contains nd hs =
      let (_, after) = B.breakSubstring (packStr nd) (packStr hs)
       in not (B.null after)
    packStr = B.pack . map (fromIntegral . fromEnum)

expectRight :: Counts -> String -> Either String a -> IO a
expectRight ref name r = case r of
  Right val -> bump ref True >> return val
  Left errMsg -> do
    bump ref False
    hPutStrLn stderr ("FAIL: " ++ name ++ ": " ++ errMsg)
    error ("fatal: " ++ name)

-- ------------------------------------------------------------ fixtures

-- | @movz x0, #42; ret@: freestanding arm64 entry stub, no relocations.
armCode :: B.ByteString
armCode = B.pack [0x40, 0x05, 0x80, 0xD2, 0xC0, 0x03, 0x5F, 0xD6]

-- | @ret@: freestanding x86_64 entry stub, no relocations.
x86Code :: B.ByteString
x86Code = B.pack [0xC3]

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

getU32BEc :: B.ByteString -> Int -> Either String Word32
getU32BEc bs off
  | off < 0 || off + 4 > B.length bs = Left "check: out of bounds (u32be)"
  | otherwise =
      Right
        ( (fromIntegral (B.index bs off) `shiftL` 24)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 16)
            .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 8)
            .|. fromIntegral (B.index bs (off + 3))
        )

patchU32BE :: B.ByteString -> Int -> Word32 -> Either String B.ByteString
patchU32BE bs off w
  | off < 0 || off + 4 > B.length bs = Left "patchU32BE: out of bounds"
  | otherwise =
      Right
        ( B.concat
            [ B.take off bs
            , B.pack
                [ fromIntegral ((w `shiftR` 24) .&. 0xFF)
                , fromIntegral ((w `shiftR` 16) .&. 0xFF)
                , fromIntegral ((w `shiftR` 8) .&. 0xFF)
                , fromIntegral (w .&. 0xFF)
                ]
            , B.drop (off + 4) bs
            ]
        )

-- | File offset of the load command @cmd@ in one little-endian thin slice.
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

-- ------------------------------------------------------------ slice unit

unitSlices :: Counts -> IO (B.ByteString, B.ByteString)
unitSlices ref = do
  arm <- expectRight ref "slice-emit-arm64" (emitThinSlice SliceArm64 armCode "univ8b-arm")
  x86 <- expectRight ref "slice-emit-x86_64" (emitThinSlice SliceX8664 x86Code "univ8b-x86")
  -- Regression: both slices carry MH_MAGIC_64 and their own cputype.
  armMagic <- expectRight ref "slice-arm-magic" (getU32LEc arm 0)
  ok ref "slice-arm-magic-val" (armMagic == 0xFEEDFACF)
  armCpu <- expectRight ref "slice-arm-cpu" (getU32LEc arm 4)
  ok ref "slice-arm-cpu-val" (armCpu == cpuArm64)
  x86Magic <- expectRight ref "slice-x86-magic" (getU32LEc x86 0)
  ok ref "slice-x86-magic-val" (x86Magic == 0xFEEDFACF)
  x86Cpu <- expectRight ref "slice-x86-cpu" (getU32LEc x86 4)
  ok ref "slice-x86-cpu-val" (x86Cpu == cpuX8664)
  -- Regression: thirteen load commands including LC_UUID (0x1B).
  armNcmds <- expectRight ref "slice-arm-ncmds" (getU32LEc arm 16)
  ok ref "slice-arm-ncmds-val" (armNcmds == 13)
  x86Ncmds <- expectRight ref "slice-x86-ncmds" (getU32LEc x86 16)
  ok ref "slice-x86-ncmds-val" (x86Ncmds == 13)
  armUuidCmd <- expectRight ref "slice-arm-uuid-cmd" (findCmdOff arm 0x1B)
  ok ref "slice-arm-uuid-present" (armUuidCmd > 32)
  x86UuidCmd <- expectRight ref "slice-x86-uuid-cmd" (findCmdOff x86 0x1B)
  ok ref "slice-x86-uuid-present" (x86UuidCmd > 32)
  _ <- expectRight ref "slice-arm-codesig" (findCmdOff arm 0x1D)
  _ <- expectRight ref "slice-x86-codesig" (findCmdOff x86 0x1D)
  -- Determinism: two runs over identical inputs stay byte-identical.
  arm2 <- expectRight ref "slice-emit-arm64-again" (emitThinSlice SliceArm64 armCode "univ8b-arm")
  ok ref "slice-arm-deterministic" (arm == arm2)
  x862 <- expectRight ref "slice-emit-x86_64-again" (emitThinSlice SliceX8664 x86Code "univ8b-x86")
  ok ref "slice-x86-deterministic" (x86 == x862)
  -- Negative: emission refuses empty code and empty identifiers.
  okFails ref "slice-neg-empty-code" (emitThinSlice SliceArm64 B.empty "univ8b-arm")
  okFails ref "slice-neg-empty-ident" (emitThinSlice SliceX8664 x86Code "")
  -- Cross-lane: the arm64 slice verifies through the Slot 8D auditor.
  armReport <- expectRight ref "slice-arm-codesign" (auditMachOCodesign arm)
  ok ref "slice-arm-codesign-slots" (csrSlots armReport >= 4)
  ok ref "slice-arm-codesign-ident" (csrIdent armReport == "univ8b-arm")
  return (arm, x86)

-- ------------------------------------------------------------ fat unit

unitFat :: Counts -> B.ByteString -> B.ByteString -> IO B.ByteString
unitFat ref arm x86 = do
  fat <- expectRight ref "fat-emit" (emitUniversal arm x86)
  rep <- expectRight ref "fat-audit" (auditUniversal fat)
  -- Regression: exact big-endian FAT_MAGIC header bytes.
  ok ref "fat-magic-bytes" (B.take 4 fat == B.pack [0xCA, 0xFE, 0xBA, 0xBE])
  magic <- expectRight ref "fat-magic-word" (getU32BEc fat 0)
  ok ref "fat-magic-val" (magic == fatMagic)
  nfat <- expectRight ref "fat-nfat" (getU32BEc fat 4)
  ok ref "fat-nfat-val" (nfat == 2)
  ok ref "fat-report-magic" (urMagic rep == fatMagic)
  ok ref "fat-report-slices" (length (urSlices rep) == 2)
  ok ref "fat-report-uuids" (length (urUuids rep) == 2)
  -- Regression: arm64 slice sits at the first 2^14-aligned offset past
  -- the 48-byte fat header (16384); the x86_64 slice follows at the
  -- first 2^12-aligned offset past it.
  let armOff = 16384
      x86Off = ((armOff + B.length arm + 4095) `div` 4096) * 4096
  armOffGot <- expectRight ref "fat-arm-off" (getU32BEc fat 16)
  ok ref "fat-arm-off-val" (fromIntegral armOffGot == armOff)
  armSizeGot <- expectRight ref "fat-arm-size" (getU32BEc fat 20)
  ok ref "fat-arm-size-val" (fromIntegral armSizeGot == B.length arm)
  armAlignGot <- expectRight ref "fat-arm-align" (getU32BEc fat 24)
  ok ref "fat-arm-align-val" (armAlignGot == 14)
  x86CpuGot <- expectRight ref "fat-x86-cpu" (getU32BEc fat 28)
  ok ref "fat-x86-cpu-val" (x86CpuGot == cpuX8664)
  x86OffGot <- expectRight ref "fat-x86-off" (getU32BEc fat 36)
  ok ref "fat-x86-off-val" (fromIntegral x86OffGot == x86Off)
  x86SizeGot <- expectRight ref "fat-x86-size" (getU32BEc fat 40)
  ok ref "fat-x86-size-val" (fromIntegral x86SizeGot == B.length x86)
  x86AlignGot <- expectRight ref "fat-x86-align" (getU32BEc fat 44)
  ok ref "fat-x86-align-val" (x86AlignGot == 12)
  ok ref "fat-total-size" (B.length fat == x86Off + B.length x86)
  -- Regression: report slices mirror the fat entries in file order.
  case urSlices rep of
    [armInfo, x86Info] -> do
      bump ref True
      ok ref "fat-info-arm-cpu" (siCpu armInfo == cpuArm64)
      ok ref "fat-info-arm-off" (siOff armInfo == armOff)
      ok ref "fat-info-arm-size" (siSize armInfo == B.length arm)
      ok ref "fat-info-x86-cpu" (siCpu x86Info == cpuX8664)
      ok ref "fat-info-x86-off" (siOff x86Info == x86Off)
      ok ref "fat-info-x86-size" (siSize x86Info == B.length x86)
    _notTwo -> do
      bump ref False
      hPutStrLn stderr "FAIL: fat-info-pair: want exactly two slices"
  -- Regression: both UUIDs are 16 bytes with RFC 4122 version/variant
  -- framing (byte 6 high nibble 0100, byte 8 top bits 10).
  case urUuids rep of
    [armUuid, x86Uuid] -> do
      bump ref True
      ok ref "fat-arm-uuid-len" (B.length armUuid == 16)
      ok ref "fat-x86-uuid-len" (B.length x86Uuid == 16)
      ok ref "fat-arm-uuid-ver" (B.index armUuid 6 `div` 16 == 4)
      ok ref "fat-x86-uuid-ver" (B.index x86Uuid 6 `div` 16 == 4)
      ok ref "fat-arm-uuid-var" (B.index armUuid 8 `div` 64 == 2)
      ok ref "fat-x86-uuid-var" (B.index x86Uuid 8 `div` 64 == 2)
      ok ref "fat-uuids-differ" (armUuid /= x86Uuid)
    _notTwoUuids -> do
      bump ref False
      hPutStrLn stderr "FAIL: fat-uuid-pair: want exactly two UUIDs"
  -- Determinism: two runs over identical inputs stay byte-identical.
  fat2 <- expectRight ref "fat-emit-again" (emitUniversal arm x86)
  ok ref "fat-deterministic" (fat == fat2)
  -- Positive: the slices embedded in the fat file verify standalone.
  ok ref "fat-arm-embedded" (B.take (B.length arm) (B.drop armOff fat) == arm)
  ok ref "fat-x86-embedded" (B.take (B.length x86) (B.drop x86Off fat) == x86)
  -- Negative: emission refuses a swapped or duplicated pairing.
  okFails ref "fat-neg-swapped" (emitUniversal x86 arm)
  okFails ref "fat-neg-duplicated" (emitUniversal arm arm)
  okFails ref "fat-neg-truncated-slice" (emitUniversal (B.take 64 arm) x86)
  return fat

-- ------------------------------------------------------------ fat64 unit

unitFat64 :: Counts -> B.ByteString -> B.ByteString -> IO B.ByteString
unitFat64 ref arm x86 = do
  fat64 <- expectRight ref "fat64-emit" (emitUniversal64 arm x86)
  rep <- expectRight ref "fat64-audit" (auditUniversal fat64)
  -- Regression: exact big-endian FAT_MAGIC_64 header bytes.
  ok ref "fat64-magic-bytes" (B.take 4 fat64 == B.pack [0xCA, 0xFE, 0xBA, 0xBF])
  magic <- expectRight ref "fat64-magic-word" (getU32BEc fat64 0)
  ok ref "fat64-magic-val" (magic == fatMagic64)
  nfat <- expectRight ref "fat64-nfat" (getU32BEc fat64 4)
  ok ref "fat64-nfat-val" (nfat == 2)
  ok ref "fat64-report-magic" (urMagic rep == fatMagic64)
  ok ref "fat64-report-slices" (length (urSlices rep) == 2)
  -- Regression: same page-aligned offsets under the wider 72-byte
  -- fat64 header.
  let armOff = 16384
      x86Off = ((armOff + B.length arm + 4095) `div` 4096) * 4096
  case urSlices rep of
    [armInfo, x86Info] -> do
      bump ref True
      ok ref "fat64-info-arm-off" (siOff armInfo == armOff)
      ok ref "fat64-info-x86-off" (siOff x86Info == x86Off)
    _notTwo -> do
      bump ref False
      hPutStrLn stderr "FAIL: fat64-info-pair: want exactly two slices"
  _ <- expectRight ref "fat64-audit-again" (auditUniversal fat64)
  fat642 <- expectRight ref "fat64-emit-again" (emitUniversal64 arm x86)
  ok ref "fat64-deterministic" (fat64 == fat642)
  okFails ref "fat64-neg-swapped" (emitUniversal64 x86 arm)
  return fat64

-- ------------------------------------------------------------ negative unit

unitNegative :: Counts -> B.ByteString -> B.ByteString -> IO ()
unitNegative ref arm x86 = do
  let armOff = 16384
      x86Off = ((armOff + B.length arm + 4095) `div` 4096) * 4096
  fat <- expectRight ref "neg-base-fat" (emitUniversal arm x86)
  -- Negative: a fat slice range overlapping its sibling fails closed
  -- (the 4096-kept offset stays 2^12-aligned so the disjointness pin,
  -- not the alignment pin, is what fires).
  overlap <- expectRight ref "neg-patch-overlap" (patchU32BE fat 36 (fromIntegral (armOff + 4096)))
  case auditUniversal overlap of
    Left errMsg -> okContains ref "neg-overlap" "overlapping" errMsg
    Right _unexpected -> ok ref "neg-overlap" False
  -- Negative: a slice offset below its 2^align granule fails closed
  -- (the size shrinks in lockstep so the bounds pin, not the
  -- alignment pin, is not what fires: the range stays in-file).
  misalignOff <- expectRight ref "neg-patch-misalign-off" (patchU32BE fat 36 (fromIntegral (x86Off + 1)))
  x86SizeGot <- expectRight ref "neg-x86-size" (getU32BEc fat 40)
  misalign <- expectRight ref "neg-patch-misalign-size" (patchU32BE misalignOff 40 (x86SizeGot - 1))
  case auditUniversal misalign of
    Left errMsg -> okContains ref "neg-misalign" "misalign" errMsg
    Right _unexpected -> ok ref "neg-misalign" False
  -- Negative: a duplicated cputype/cpusubtype pair fails closed (the
  -- x86_64 entry is rewritten wholesale into the arm64 pair, keeping
  -- its own placement valid so the duplicate pin fires first).
  dupeCpu <- expectRight ref "neg-patch-dupe-cpu" (patchU32BE fat 28 cpuArm64)
  dupeSub <- expectRight ref "neg-patch-dupe-sub" (patchU32BE dupeCpu 32 0)
  dupeOff <- expectRight ref "neg-patch-dupe-off" (patchU32BE dupeSub 36 (fromIntegral armOff))
  dupe <- expectRight ref "neg-patch-dupe-align" (patchU32BE dupeOff 44 14)
  case auditUniversal dupe of
    Left errMsg -> okContains ref "neg-duplicate" "duplicate" errMsg
    Right _unexpected -> ok ref "neg-duplicate" False
  -- Negative: a corrupted inner slice Mach-O magic fails closed.
  badMagic <- return (flipByte armOff fat)
  case auditUniversal badMagic of
    Left errMsg -> okContains ref "neg-inner-magic" "magic" errMsg
    Right _unexpected -> ok ref "neg-inner-magic" False
  -- Negative: an LC_UUID digest mismatch fails closed (flip one UUID
  -- byte inside the embedded arm64 slice).
  armUuidCmd <- expectRight ref "neg-uuid-cmd" (findCmdOff arm 0x1B)
  let uuidByteOff = armOff + armUuidCmd + 8
  tamperedUuid <- return (flipByte uuidByteOff fat)
  case auditUniversal tamperedUuid of
    Left errMsg -> okContains ref "neg-uuid-digest" "LC_UUID" errMsg
    Right _unexpected -> ok ref "neg-uuid-digest" False
  -- Negative: a tampered __LINKEDIT page (exports trie of the arm64
  -- slice) fails closed on the page-hash proof, not the UUID proof.
  armExportCmd <- expectRight ref "neg-export-cmd" (findCmdOff arm 0x80000033)
  armExportOff <- expectRight ref "neg-export-off" (getU32LEc arm (armExportCmd + 8))
  tamperedPage <- return (flipByte (armOff + fromIntegral armExportOff) fat)
  case auditUniversal tamperedPage of
    Left errMsg -> okContains ref "neg-page-hash" "page hash" errMsg
    Right _unexpected -> ok ref "neg-page-hash" False
  -- Negative: a truncated container fails closed.
  okFails ref "neg-truncated" (auditUniversal (B.take (B.length fat - 200) fat))
  okFails ref "neg-truncated-header" (auditUniversal (B.take 40 fat))
  -- Negative: a bad fat magic fails closed.
  okFails ref "neg-bad-magic" (auditUniversal (flipByte 0 fat))
  -- Negative: an unknown slice cputype fails closed.
  badCpu <- expectRight ref "neg-patch-cpu" (patchU32BE fat 8 0x0100000D)
  case auditUniversal badCpu of
    Left errMsg -> okContains ref "neg-unknown-cpu" "cputype" errMsg
    Right _unexpected -> ok ref "neg-unknown-cpu" False

-- ------------------------------------------------------------ external oracles

-- | Exit-code-only Apple oracles: @codesign --verify@ prints nothing on
-- the success path, so only the exit code is significant.
runExitOnly :: Counts -> String -> FilePath -> [String] -> IO ()
runExitOnly ref name tool args = do
  found <- findExecutable tool
  case found of
    Nothing -> putStrLn ("SKIP: " ++ tool ++ " not on PATH (oracle deferred)")
    Just _toolPath -> do
      (code, _out, err) <- readProcessWithExitCode tool args ""
      let pass = code == ExitSuccess
      ok ref ("ext-" ++ name) pass
      if pass
        then return ()
        else hPutStrLn stderr ("FAIL: " ++ tool ++ " output: " ++ take 500 err)

runToolContains :: Counts -> String -> FilePath -> [String] -> [String] -> IO ()
runToolContains ref name tool args needles = do
  found <- findExecutable tool
  case found of
    Nothing -> putStrLn ("SKIP: " ++ tool ++ " not on PATH (oracle deferred)")
    Just _toolPath -> do
      (code, out, err) <- readProcessWithExitCode tool args ""
      let pass = code == ExitSuccess && all (`isIn` out) needles
      ok ref ("ext-" ++ name) pass
      if pass
        then return ()
        else hPutStrLn stderr ("FAIL: " ++ tool ++ " output: " ++ take 500 (out ++ err))
  where
    isIn needle haystack =
      let (_, after) = B.breakSubstring (packStr needle) (packStr haystack)
       in not (B.null after)
    packStr = B.pack . map (fromIntegral . fromEnum)

unitExternal :: Counts -> FilePath -> FilePath -> IO ()
unitExternal ref dir fatPath = do
  runToolContains ref "lipo" "lipo" ["-info", fatPath] ["arm64", "x86_64"]
  runToolContains
    ref
    "otool-fat"
    "otool"
    ["-vf", fatPath]
    ["fat_magic", "architecture arm64", "architecture x86_64", "align 2^14", "align 2^12"]
  -- Thin each slice back out and prove LC_UUID rides alongside the
  -- ad-hoc LC_CODE_SIGNATURE in both architectures.
  runExitOnly ref "lipo-thin-arm" "lipo" ["-thin", "arm64", fatPath, "-output", dir ++ "/thin-arm64-lipo.bin"]
  runExitOnly ref "lipo-thin-x86" "lipo" ["-thin", "x86_64", fatPath, "-output", dir ++ "/thin-x86_64-lipo.bin"]
  runToolContains
    ref
    "otool-arm"
    "otool"
    ["-l", dir ++ "/thin-arm64-lipo.bin"]
    ["LC_UUID", "LC_CODE_SIGNATURE"]
  runToolContains
    ref
    "otool-x86"
    "otool"
    ["-l", dir ++ "/thin-x86_64-lipo.bin"]
    ["LC_UUID", "LC_CODE_SIGNATURE"]
  runExitOnly ref "codesign" "codesign" ["--verify", fatPath]

-- ------------------------------------------------------------ main

run :: Counts -> Maybe String -> IO ()
run ref emitDir = do
  (arm, x86) <- unitSlices ref
  fat <- unitFat ref arm x86
  _fat64 <- unitFat64 ref arm x86
  unitNegative ref arm x86
  case emitDir of
    Nothing -> return ()
    Just dir -> do
      B.writeFile (dir ++ "/thin-arm64.bin") arm
      B.writeFile (dir ++ "/thin-x86_64.bin") x86
      B.writeFile (dir ++ "/sample-universal.bin") fat
      B.writeFile (dir ++ "/sample-universal64.bin") _fat64
      unitExternal ref dir (dir ++ "/sample-universal.bin")
      -- Count the external-oracle outcomes once against the samples.
      ok ref "ext-samples-present" ((B.length fat > 16384) && (B.length arm > 4096))

main :: IO ()
main = do
  args <- getArgs
  emitDir <- case args of
    [] -> return Nothing
    [dir] -> return (Just dir)
    (_first : _second : _rest) -> do
      hPutStrLn stderr "usage: image-writer-universal-check [--emit-dir DIR]"
      exitFailure
  ref <- newIORef (0, 0)
  run ref emitDir
  (passed, failed) <- readIORef ref
  putStrLn ("IMAGE-WRITER-UNIVERSAL: " ++ show passed ++ " passed, " ++ show failed ++ " failed")
  if failed == 0
    then return ()
    else exitFailure
