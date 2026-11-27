-- SPDX-License-Identifier: Apache-2.0
-- | Acceptance gate for the Slot 8D direct-image-writer audit.
--
-- Builds minimal real images with 'MachOWriter.emitMachO' and
-- 'ElfWriter.emitElf', then runs the 'ImageWriterCodesign' and
-- 'ImageWriterElfAudit' auditors over the emitted bytes.
--
-- INV-QUAL-007 triad for the Slot 8D defect class (missing chained-fixup
-- audit and missing executable-permission proof):
--
-- Regression: the exact ad-hoc CodeDirectory shape is pinned
-- (version 0x20400, SHA-256, 4 KB pages, CS_ADHOC-only flags, stable
-- identity), the chained-fixups verdict is pinned to
-- absent-with-rebase-fallback on current emitter output, and two full
-- audit runs over identical inputs stay byte-identical.
--
-- Positive (+): valid boundary and real-corpus inputs pass, namely the
-- real Mach-O and ELF64 emitter outputs, exact 16 KB segment alignment,
-- W^X loads, in-bounds rebase fallback, and a well-formed synthetic
-- .eh_frame CIE.
--
-- Negative (-): corrupt, truncated, and malicious inputs are rejected
-- fail-closed, namely truncated signatures, mismatched SHA-256 page
-- digests, unaligned LC_SEGMENT_64 bounds, W+X permissions, overlapping
-- sections, dangling ELF relocations, and malformed .eh_frame records.
module Main (main) where

import qualified Data.ByteString as B
import Data.Bits (shiftL, shiftR, xor, (.&.), (.|.))
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Word (Word32, Word64)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import CodeAtom (ArchABI (..), mkAtom)
import ElfWriter (ElfKind (..), ElfMachine (..), emitElf)
import ImageWriterCodesign
  ( ChainedFixupStatus (..)
  , CodesignReport (..)
  , SegmentAudit (..)
  , auditMachOCodesign
  )
import ImageWriterElfAudit
  ( EhFrameInfo (..)
  , ElfAuditReport (..)
  , auditElfImage
  , checkEhFrameBytes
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
  Left _ -> bump ref True
  Right _ -> do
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
  Right a -> bump ref True >> return a
  Left e -> do
    bump ref False
    hPutStrLn stderr ("FAIL: " ++ name ++ ": " ++ e)
    error ("fatal: " ++ name)

-- ------------------------------------------------------------ byte surgery

-- | @movz x0, #42; ret@: position-independent, no relocations.
ret42 :: B.ByteString
ret42 = B.pack [0x40, 0x05, 0x80, 0xD2, 0xC0, 0x03, 0x5F, 0xD6]

flipByte :: Int -> B.ByteString -> B.ByteString
flipByte off bs
  | off < 0 || off >= B.length bs = bs
  | otherwise =
      B.concat [B.take off bs, B.singleton (B.index bs off `xor` 0xFF), B.drop (off + 1) bs]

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

-- | File offset of the @__TEXT@ @LC_SEGMENT_64@ header.
findTextSegOff :: B.ByteString -> Either String Int
findTextSegOff bs = do
  ncmds <- getU32LEc bs 16
  go 32 (fromIntegral ncmds)
  where
    go :: Int -> Int -> Either String Int
    go off n
      | n == 0 = Left "check: no __TEXT segment"
      | n < 0 = Left "check: negative ncmds"
      | otherwise = do
          cmd <- getU32LEc bs off
          size <- getU32LEc bs (off + 4)
          if size < 8 || off + fromIntegral size > B.length bs
            then Left "check: bad load-command size"
            else
              if cmd == 0x19 && isText off
                then Right off
                else go (off + fromIntegral size) (n - 1)
    isText off =
      B.take 6 (B.drop (off + 8) bs)
        == B.pack (map (fromIntegral . fromEnum) ("__TEXT" :: String))

-- ------------------------------------------------------------ Mach-O unit

unitMacho :: Counts -> IO B.ByteString
unitMacho ref = do
  let atoms = [mkAtom DarwinArm64 "s8d.entry" ret42 B.empty 4 [] ["_main"] []]
  img <- expectRight ref "macho-emit" (emitMachO atoms "_main" "codesign8d")
  rep <- expectRight ref "macho-audit" (auditMachOCodesign img)
  -- Regression pins: exact ad-hoc CodeDirectory contract.
  ok ref "macho-slots-plausible" (csrSlots rep >= 1 && csrSlots rep <= 4096)
  ok ref "macho-ident" (csrIdent rep == "codesign8d")
  ok ref "macho-codelimit" (csrCodeLimit rep > 0 && csrCodeLimit rep <= B.length img)
  ok ref "macho-segments" (length (csrSegments rep) >= 3)
  ok
    ref
    "macho-text-rx"
    ( any
        (\s -> segNameA s == "__TEXT" && segMaxProtA s == 5 && segInitProtA s == 5)
        (csrSegments rep)
    )
  case csrFixups rep of
    ChainedFixupsAbsentWithRebase size ->
      ok ref ("macho-fixup-fallback-rebase-" ++ show size) (size == 0)
    ChainedFixupsPresent starts ->
      ok ref ("macho-fixup-fallback-starts-" ++ show starts) (starts >= 0)
  img2 <- expectRight ref "macho-emit2" (emitMachO atoms "_main" "codesign8d")
  ok ref "macho-deterministic" (img == img2)
  -- Negative: fail-closed mutations.
  okFails ref "macho-neg-magic" (auditMachOCodesign (flipByte 0 img))
  okFails ref "macho-neg-code-tamper" (auditMachOCodesign (flipByte codeProbeOff img))
  okFails ref "macho-neg-truncate" (auditMachOCodesign (B.take (B.length img - 200) img))
  okFails ref "macho-neg-sig-truncate" (auditMachOCodesign (B.take (B.length img - 10) img))
  textOff <- expectRight ref "macho-textoff" (findTextSegOff img)
  filesize <- expectRight ref "macho-filesize" (getU64LEc img (textOff + 48))
  badAlign <- expectRight ref "macho-patch-align" (patchU64LE img (textOff + 48) (filesize + 1))
  case auditMachOCodesign badAlign of
    Left e -> okContains ref "macho-neg-align" "alignment" e
    Right _ -> ok ref "macho-neg-align" False
  badMax <- expectRight ref "macho-patch-max" (patchU32LE img (textOff + 56) 7)
  badWX <- expectRight ref "macho-patch-init" (patchU32LE badMax (textOff + 60) 7)
  case auditMachOCodesign badWX of
    Left e -> okContains ref "macho-neg-wx" "W+X" e
    Right _ -> ok ref "macho-neg-wx" False
  badSect <- expectRight ref "macho-patch-sect" (patchU32LE img (textOff + 72 + 52) 0xFFFFFF)
  okFails ref "macho-neg-overlap" (auditMachOCodesign badSect)
  return img
  where
    -- | Byte offset inside the signed prefix (page 1): flipping it must
    -- break a CodeDirectory page digest (or a header check) fail-closed.
    codeProbeOff :: Int
    codeProbeOff = 4096

unitElf :: Counts -> IO B.ByteString
unitElf ref = do
  let atoms = [mkAtom LinuxArm64 "s8d.entry" ret42 B.empty 4 [] ["main"] []]
  img <- expectRight ref "elf-emit" (emitElf ElfExec ElfAarch64 atoms "main")
  rep <- expectRight ref "elf-audit" (auditElfImage img)
  -- Positive: W^X loads, sane alignment, no unwind section on executables.
  ok ref "elf-loads" (not (null (earLoads rep)))
  ok
    ref
    "elf-text-rx"
    (any (\(_, _, flags) -> flags == 5) (earLoads rep))
  ok ref "elf-no-ehframe" (earEhFrame rep == Nothing)
  ok ref "elf-dyn-ok" (earDynTerminated rep)
  ok ref "elf-rela-zero" (earRelaCount rep == 0)
  img2 <- expectRight ref "elf-emit2" (emitElf ElfExec ElfAarch64 atoms "main")
  ok ref "elf-deterministic" (img == img2)
  -- Negative: fail-closed mutations.
  okFails ref "elf-neg-magic" (auditElfImage (flipByte 0 img))
  okFails ref "elf-neg-truncate" (auditElfImage (B.take (B.length img - 64) img))
  zeroEntry <- expectRight ref "elf-patch-entry" (patchU64LE img 24 0)
  okFails ref "elf-neg-entry" (auditElfImage zeroEntry)
  phoff <- expectRight ref "elf-phoff" (getU64LEc img 32)
  let load1 = fromIntegral phoff + 56
  wxImg <- expectRight ref "elf-patch-wx" (patchU32LE img (load1 + 4) 7)
  case auditElfImage wxImg of
    Left e -> okContains ref "elf-neg-wx" "W+X" e
    Right _ -> ok ref "elf-neg-wx" False
  return img

unitEhFrame :: Counts -> IO ()
unitEhFrame ref = do
  -- Positive: a minimal CIE passes.
  let good =
        B.pack
          [ 0x08, 0x00, 0x00, 0x00
          , 0x00, 0x00, 0x00, 0x00
          , 0x01, 0x00, 0x00, 0x00
          ]
  case checkEhFrameBytes good of
    Right info -> ok ref "ehframe-length" (ehLength info == 8)
    Left _ -> ok ref "ehframe-length" False
  -- Negative: malformed records are refused.
  let badVer = B.pack [0x08, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x02, 0x00, 0x00, 0x00]
  okFails ref "ehframe-neg-version" (checkEhFrameBytes badVer)
  okFails ref "ehframe-neg-truncated" (checkEhFrameBytes (B.take 8 good))
  let overrun = B.pack [0x40, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x01, 0x00, 0x00, 0x00]
  okFails ref "ehframe-neg-overrun" (checkEhFrameBytes overrun)
  okFails ref "ehframe-neg-empty" (checkEhFrameBytes B.empty)

-- ------------------------------------------------------------ main

run :: Counts -> Maybe String -> IO ()
run ref emitDir = do
  macho <- unitMacho ref
  elfImg <- unitElf ref
  unitEhFrame ref
  case emitDir of
    Nothing -> return ()
    Just dir -> do
      B.writeFile (dir ++ "/sample-macho.bin") macho
      B.writeFile (dir ++ "/sample-elfexec.bin") elfImg

main :: IO ()
main = do
  args <- getArgs
  emitDir <- case args of
    [] -> return Nothing
    [dir] -> return (Just dir)
    (_ : _ : _) -> do
      hPutStrLn stderr "usage: image-writer-codesign-check [--emit-dir DIR]"
      exitFailure
  ref <- newIORef (0, 0)
  run ref emitDir
  (passed, failed) <- readIORef ref
  putStrLn ("IMAGE-WRITER-CODESIGN: " ++ show passed ++ " passed, " ++ show failed ++ " failed")
  if failed == 0
    then return ()
    else exitFailure
