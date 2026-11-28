-- SPDX-License-Identifier: Apache-2.0
-- | Acceptance gate for the @ncg-cross-e2e-link@ slice: cross-arch
-- DWARFv5 @.eh_frame@\/@.debug_aranges@, relocatable ELF objects,
-- two-object live linking, and portable unwind verification (Class M).
--
-- With no arguments this runs the internal @+@ \/ @-@ \/ regression
-- triad (see the lane Notes in 'NcgCrossE2ELink'): the exact
-- first-record-only @.eh_frame@ acceptances that passed before the fix
-- (regression: trailing garbage, dangling CIE pointers, and
-- pre-CIE FDEs refused now), valid boundary and real-corpus links
-- executing through 'linkObjects' (positive @+@), and corrupt \/
-- out-of-contract inputs that must fail closed deterministically
-- (negative @-@: bad CIE bytes, overlapping FDEs, duplicate or
-- dangling symbols, bad relocations, malformed @ET_REL@ headers).
--
-- @--dump-good DIR@ writes known-good lane objects
-- (@good-x86_64.o@, @good-aarch64.o@) plus linked unwind tables for
-- the differential harnesses; with file arguments each file is
-- classified through the lane auditors (@VERIFY-OK@ or
-- @VERIFY-REJECT@). External @llvm-readobj@, @llvm-dwarfdump@, and
-- @ld.lld@ runs prove the third-party-reader leg wherever those tools
-- are installed (otherwise @SKIP@).
--
-- The lane profiles live in 'NcgCrossE2ELink':
-- See Note [Cross-arch live-link profile] in NcgCrossE2ELink,
-- See Note [Lane .eh_frame profile] in NcgCrossE2ELink,
-- See Note [Relocatable objects] in NcgCrossE2ELink,
-- See Note [Two-object link] in NcgCrossE2ELink,
-- See Note [Linked address ranges] in NcgCrossE2ELink,
-- See Note [Portable unwind index] in NcgCrossE2ELink, and
-- See Note [Lane ET_REL layout] in NcgCrossE2ELink.
module Main (main) where

import qualified Data.ByteString as B
import Data.Bits ((.|.), shiftL)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, isPrefixOf)
import Data.Word (Word32, Word64)
import System.Directory (findExecutable, getTemporaryDirectory, removeFile)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitFailure)
import System.IO (hPutStrLn, stderr)
import System.Process (readProcessWithExitCode)
import CodeAtom (ArchABI (..), RelocFixup (..), RelocKind (..), mkAtom)
import ElfWriter (ElfKind (..), ElfMachine (..), emitElf)
import ImageWriterElfAudit (EhFrameInfo (..), ElfAuditReport (..), auditElfImage, checkEhFrameBytes)
import MachOVerifier (verifyMachO)
import MachOWriter (emitMachO)
import NcgCrossE2ELink
import PeCoffVerifier (PeInfo (..), verifyPe)
import PeCoffWriter (PeArch (..), PeKind (..), emitPe)

-- ------------------------------------------------------------ harness

type Counts = IORef (Int, Int)

bump :: Counts -> Bool -> IO ()
bump ref True = modifyIORef' ref (\(p, f) -> (p + 1, f))
bump ref False = modifyIORef' ref (\(p, f) -> (p, f + 1))

ok :: Counts -> String -> Bool -> IO ()
ok ref name cond = do
  bump ref cond
  if cond
    then putStrLn ("ok:" ++ name)
    else hPutStrLn stderr ("FAIL:" ++ name)

okFails :: Counts -> String -> Either String a -> IO ()
okFails ref name res = case res of
  Left _ -> ok ref name True
  Right _ -> ok ref name False

okContains :: Counts -> String -> String -> String -> IO ()
okContains ref name needle hay = ok ref name (needle `isInfixOf` hay)

expectRight :: Counts -> String -> Either String a -> IO a
expectRight ref name res = case res of
  Right v -> do
    ok ref name True
    return v
  Left err -> do
    ok ref name False
    hPutStrLn stderr (name ++ ": " ++ err)
    return (error ("x2e-check: impossible: " ++ name))

-- ------------------------------------------------------------ lane fixtures

x86Caller :: NcgObject
x86Caller =
  NcgObject
    "x2e.x86.caller"
    ArchX86_64
    (B.pack [0xE8, 0, 0, 0, 0, 0xC3])
    [("x2e.caller", 0)]
    [NcgReloc 1 RelPc32 "x2e.callee"]
    [(0, 6)]

x86Callee :: NcgObject
x86Callee =
  NcgObject
    "x2e.x86.callee"
    ArchX86_64
    (B.pack [0xC3])
    [("x2e.callee", 0)]
    []
    [(0, 1)]

x86CallerAbs :: NcgObject
x86CallerAbs =
  NcgObject
    "x2e.x86.abs"
    ArchX86_64
    (B.pack ([0x48, 0xB8] ++ replicate 8 0 ++ [0xC3]))
    [("x2e.abs", 0)]
    [NcgReloc 2 RelAbs64 "x2e.callee"]
    [(0, 11)]

aarch64Caller :: NcgObject
aarch64Caller =
  NcgObject
    "x2e.a64.caller"
    ArchAArch64
    (B.pack (replicate 8 0 ++ [0xC0, 0x03, 0x5F, 0xD6]))
    [("x2e.acaller", 0)]
    [NcgReloc 0 RelAbs64 "x2e.acallee"]
    [(0, 12)]

aarch64Callee :: NcgObject
aarch64Callee =
  NcgObject
    "x2e.a64.callee"
    ArchAArch64
    (B.pack [0xC0, 0x03, 0x5F, 0xD6])
    [("x2e.acallee", 0)]
    []
    [(0, 4)]

symAddr :: String -> [(String, Word64)] -> Maybe Word64
symAddr want pairs = case pairs of
  [] -> Nothing
  ((name, addr) : rest) ->
    if name == want
      then Just addr
      else symAddr want rest

getU32LE :: B.ByteString -> Int -> Either String Word32
getU32LE bs off
  | off < 0 || off + 4 > B.length bs = Left "x2e-check: out of bounds (u32le)"
  | otherwise = Right (wordAt off)
  where
    wordAt :: Int -> Word32
    wordAt o =
      fromIntegral (B.index bs o)
        .|. (fromIntegral (B.index bs (o + 1)) `shiftL` 8)
        .|. (fromIntegral (B.index bs (o + 2)) `shiftL` 16)
        .|. (fromIntegral (B.index bs (o + 3)) `shiftL` 24)

getU64LE :: B.ByteString -> Int -> Either String Word64
getU64LE bs off = do
  lo <- getU32LE bs off
  hi <- getU32LE bs (off + 4)
  Right (fromIntegral lo .|. (fromIntegral hi `shiftL` 32))

flipByte :: Int -> B.ByteString -> B.ByteString
flipByte off bs
  | off < 0 || off >= B.length bs = bs
  | otherwise =
      B.concat
        [ B.take off bs
        , B.singleton (B.index bs off + 1)
        , B.drop (off + 1) bs
        ]

-- ------------------------------------------------------------ .eh_frame chain

unitEhFrame :: Counts -> IO ()
unitEhFrame ref = do
  -- Positive: per-arch roundtrips pin counts and ranges.
  x86eh <- expectRight ref "eh:emit-x86" (emitEhFrame ArchX86_64 [(0, 6), (16, 1)])
  x86rep <- expectRight ref "eh:audit-x86" (auditEhFrameChain ArchX86_64 x86eh 32)
  ok ref "eh:x86-census" (ecrCies x86rep == 1 && ecrFdes x86rep == 2)
  ok ref "eh:x86-ranges" (ecrRanges x86rep == [(0, 6), (16, 1)])
  a64eh <- expectRight ref "eh:emit-a64" (emitEhFrame ArchAArch64 [(0, 12), (16, 4)])
  a64rep <- expectRight ref "eh:audit-a64" (auditEhFrameChain ArchAArch64 a64eh 32)
  ok ref "eh:a64-census" (ecrCies a64rep == 1 && ecrFdes a64rep == 2)
  ok ref "eh:a64-ranges" (ecrRanges a64rep == [(0, 12), (16, 4)])
  -- Positive: CIE bytes differ per target exactly as pinned.
  ok ref "eh:cie-codealign" (B.index x86eh 10 == 1 && B.index a64eh 10 == 4)
  ok ref "eh:cie-retcol" (B.index x86eh 12 == 16 && B.index a64eh 12 == 30)
  -- Positive: split-CIE objects verify (two CIEs, FDEs pinned to theirs).
  splitEh <- expectRight ref "eh:emit-split" (splitCieFixture ArchX86_64)
  splitRep <- expectRight ref "eh:audit-split" (auditEhFrameChain ArchX86_64 splitEh 64)
  ok ref "eh:split-census" (ecrCies splitRep == 2 && ecrFdes splitRep == 2)
  -- Positive: deterministic re-emission.
  x86eh2 <- expectRight ref "eh:emit-x86-again" (emitEhFrame ArchX86_64 [(0, 6), (16, 1)])
  ok ref "eh:deterministic" (x86eh == x86eh2)
  -- Regression: the old first-record-only auditor accepted all three of
  -- these; the lane chain auditor refuses each deterministically.
  okFails ref "eh:regression-trailing-garbage" (auditEhFrameChain ArchX86_64 (x86eh <> B.pack [0, 0, 0, 0]) 32)
  okFails ref "eh:regression-fde-before-cie" (auditEhFrameChain ArchX86_64 (B.drop 16 x86eh <> B.take 16 x86eh) 32)
  okFails ref "eh:regression-dangling-cieptr" (auditEhFrameChain ArchX86_64 (danglingFixture x86eh) 32)
  -- Negative: malformed records fail closed.
  okFails ref "eh:neg-empty" (auditEhFrameChain ArchX86_64 B.empty 32)
  okFails ref "eh:neg-truncated" (auditEhFrameChain ArchX86_64 (B.take 10 x86eh) 32)
  okFails ref "eh:neg-version" (auditEhFrameChain ArchX86_64 (flipByte 8 x86eh) 32)
  okFails ref "eh:neg-augmentation" (auditEhFrameChain ArchX86_64 (flipByte 9 x86eh) 32)
  okFails ref "eh:neg-codealign" (auditEhFrameChain ArchX86_64 (flipByte 10 x86eh) 32)
  okFails ref "eh:neg-overlap" (auditEhFrameChain ArchX86_64 (overlapFixture ArchX86_64) 32)
  okFails ref "eh:neg-out-of-range" (auditEhFrameChain ArchX86_64 x86eh 8)
  okFails ref "eh:neg-cross-arch" (auditEhFrameChain ArchAArch64 x86eh 32)
  okFails ref "eh:neg-zero-length" (auditEhFrameChain ArchX86_64 (B.pack [0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0]) 32)
  putStrLn "eh: done"

-- | Two CIEs (first function under CIE 0, second under CIE 1). The
-- second CIE lands right after the first CIE+FDE pair (40 bytes), so
-- its FDE back-pointer is the constant @16 + 4 = 20@.
splitCieFixture :: Arch -> Either String B.ByteString
splitCieFixture arch = do
  first <- emitEhFrame arch [(0, 6)]
  second <- emitEhFrame arch [(32, 4)]
  let fde = B.drop 16 second
      patched =
        B.concat [B.take 4 fde, B.pack [20, 0, 0, 0], B.drop 8 fde]
  Right (first <> B.take 16 second <> patched)

-- | Rewrite the first FDE's CIE pointer to a dangling value.
danglingFixture :: B.ByteString -> B.ByteString
danglingFixture bs =
  B.concat [B.take 20 bs, B.pack [0x7F, 0, 0, 0], B.drop 24 bs]

-- | Two overlapping FDE ranges: a valid section whose second FDE
-- initial location is patched from 16 down to 4 (inside @(0, 6)@).
-- Emission itself refuses overlaps, so the negative leg patches bytes.
overlapFixture :: Arch -> B.ByteString
overlapFixture arch = case emitEhFrame arch [(0, 6), (16, 1)] of
  Right bs -> B.concat [B.take 48 bs, B.pack [4, 0, 0, 0, 0, 0, 0, 0], B.drop 56 bs]
  Left _ -> B.empty

-- ------------------------------------------------------------ PC32 encoder

unitPc32 :: Counts -> IO ()
unitPc32 ref = do
  v0 <- expectRight ref "pc32:zero" (encodePc32 5 5)
  ok ref "pc32:zero-value" (v0 == 0)
  v1 <- expectRight ref "pc32:link-delta" (encodePc32 5 16)
  ok ref "pc32:link-value" (v1 == 11)
  vneg <- expectRight ref "pc32:negative" (encodePc32 16 5)
  ok ref "pc32:negative-value" (vneg == 0xFFFFFFF5)
  vmin <- expectRight ref "pc32:min" (encodePc32 0x80000000 0)
  ok ref "pc32:min-value" (vmin == 0x80000000)
  okFails ref "pc32:neg-overflow-high" (encodePc32 0 0x80000000)
  okFails ref "pc32:neg-overflow-wrap" (encodePc32 0xFFFFFFFFFFFFFFFF 0)
  okFails ref "pc32:neg-underflow" (encodePc32 0x80000001 0)
  putStrLn "pc32: done"

-- ------------------------------------------------------------ objects and link

unitLink :: Counts -> IO ()
unitLink ref = do
  -- Positive: objects validate and carry verified tables.
  boX86 <- expectRight ref "link:build-x86-caller" (buildObject x86Caller)
  _ <- expectRight ref "link:build-x86-callee" (buildObject x86Callee)
  _ <- expectRight ref "link:build-a64-caller" (buildObject aarch64Caller)
  _ <- expectRight ref "link:build-a64-callee" (buildObject aarch64Callee)
  repX86 <- expectRight ref "link:bo-eh-x86" (auditEhFrameChain ArchX86_64 (boEh boX86) 6)
  ok ref "link:bo-eh-census" (ecrCies repX86 == 1 && ecrFdes repX86 == 1)
  -- Positive: the x86 caller/callee link pins exact bytes and symbols.
  linked <- expectRight ref "link:objects-x86" (linkObjects [x86Caller, x86Callee])
  ok ref "link:arch" (liArch linked == ArchX86_64)
  let expectText =
        B.pack ([0xE8, 0x0B, 0, 0, 0, 0xC3] ++ replicate 10 0 ++ [0xC3] ++ replicate 15 0)
  ok ref "link:text-pinned" (liText linked == expectText)
  ok ref "link:caller-addr" (symAddr "x2e.caller" (liSyms linked) == Just 0)
  ok ref "link:callee-addr" (symAddr "x2e.callee" (liSyms linked) == Just 16)
  ok ref "link:pc32-store" (getU32LE (liText linked) 1 == Right 11)
  ok ref "link:eh-census" (ecrFdes (mustEh (auditEhFrameChain ArchX86_64 (liEh linked) 32)) == 2)
  ok ref "link:eh-ranges" (ecrRanges (mustEh (auditEhFrameChain ArchX86_64 (liEh linked) 32)) == [(0, 6), (16, 1)])
  arsRanges <- expectRight ref "link:aranges" (auditLinkedAranges (liAranges linked))
  ok ref "link:aranges-pinned" (arsRanges == [(0, 6), (16, 1)])
  unwindRanges <- expectRight ref "link:unwind" (auditUnwindIndex (liUnwind linked) 32)
  ok ref "link:unwind-pinned" (unwindRanges == [(0, 6), (16, 1)])
  -- Positive: the Abs64 link stores the absolute callee address.
  linkedAbs <- expectRight ref "link:objects-abs" (linkObjects [x86CallerAbs, x86Callee])
  ok ref "link:abs-store" (getU64LE (liText linkedAbs) 2 == Right 16)
  ok ref "link:abs-callee" (symAddr "x2e.callee" (liSyms linkedAbs) == Just 16)
  -- Positive: the AArch64 link rebases across the 16-byte boundary.
  linkedA64 <- expectRight ref "link:objects-a64" (linkObjects [aarch64Caller, aarch64Callee])
  ok ref "link:a64-store" (getU64LE (liText linkedA64) 0 == Right 16)
  ok ref "link:a64-callee" (symAddr "x2e.acallee" (liSyms linkedA64) == Just 16)
  ok ref "link:a64-textlen" (B.length (liText linkedA64) == 32)
  -- Positive: re-linking is byte-identical.
  linked2 <- expectRight ref "link:objects-x86-again" (linkObjects [x86Caller, x86Callee])
  ok ref "link:deterministic" (liText linked == liText linked2 && liEh linked == liEh linked2)
  -- Negative: out-of-contract links fail closed.
  okFails ref "link:neg-empty" (linkObjects [])
  okFails ref "link:neg-arch-mismatch" (linkObjects [x86Caller, aarch64Callee])
  okFails ref "link:neg-dup-sym" (linkObjects [x86Caller, x86Caller])
  okFails ref "link:neg-dangling" (linkObjects [x86Dangling])
  okFails ref "link:neg-reloc-oob" (linkObjects [x86RelocOob, x86Callee])
  okFails ref "link:neg-overlap-func" (linkObjects [x86OverlapFunc, x86Callee])
  okFails ref "link:neg-empty-text" (linkObjects [x86EmptyText, x86Callee])
  putStrLn "link: done"
  where
    mustEh :: Either String EhChainReport -> EhChainReport
    mustEh res = case res of
      Right rep -> rep
      Left _ -> EhChainReport 0 0 []

x86Dangling :: NcgObject
x86Dangling =
  NcgObject
    "x2e.x86.dangling"
    ArchX86_64
    (B.pack [0xE8, 0, 0, 0, 0, 0xC3])
    [("x2e.dangling", 0)]
    [NcgReloc 1 RelPc32 "x2e.missing"]
    [(0, 6)]

x86RelocOob :: NcgObject
x86RelocOob =
  NcgObject
    "x2e.x86.relOob"
    ArchX86_64
    (B.pack [0xE8, 0, 0, 0, 0, 0xC3])
    [("x2e.reloob", 0)]
    [NcgReloc 3 RelAbs64 "x2e.callee"]
    [(0, 6)]

x86OverlapFunc :: NcgObject
x86OverlapFunc =
  NcgObject
    "x2e.x86.overlap"
    ArchX86_64
    (B.pack [0xE8, 0, 0, 0, 0, 0xC3])
    [("x2e.overlap", 0)]
    [NcgReloc 1 RelPc32 "x2e.callee"]
    [(0, 6), (2, 4)]

x86EmptyText :: NcgObject
x86EmptyText =
  NcgObject "x2e.x86.empty" ArchX86_64 B.empty [("x2e.empty", 0)] [] []

-- ------------------------------------------------------------ aranges and unwind index

unitRanges :: Counts -> IO ()
unitRanges ref = do
  -- Positive: linked aranges roundtrip exactly.
  ars <- expectRight ref "ranges:emit" (emitLinkedAranges [(0, 6), (16, 1)])
  back <- expectRight ref "ranges:audit" (auditLinkedAranges ars)
  ok ref "ranges:roundtrip" (back == [(0, 6), (16, 1)])
  ok ref "ranges:header" (B.take 4 ars == B.pack [0x3C, 0, 0, 0])
  -- Positive: adjacency is allowed, single ranges verify.
  adj <- expectRight ref "ranges:emit-adjacent" (emitLinkedAranges [(0, 16), (16, 16)])
  adjBack <- expectRight ref "ranges:audit-adjacent" (auditLinkedAranges adj)
  ok ref "ranges:adjacent" (adjBack == [(0, 16), (16, 16)])
  -- Positive: unwind index roundtrips against the linked text size.
  ui <- expectRight ref "ranges:emit-unwind" (emitUnwindIndex [(0, 6), (16, 1)])
  uiBack <- expectRight ref "ranges:audit-unwind" (auditUnwindIndex ui 32)
  ok ref "ranges:unwind" (uiBack == [(0, 6), (16, 1)])
  -- Negative: corrupt range tables fail closed.
  okFails ref "ranges:neg-empty" (auditLinkedAranges B.empty)
  okFails ref "ranges:neg-version" (auditLinkedAranges (flipByte 4 ars))
  okFails ref "ranges:neg-addrsize" (auditLinkedAranges (flipByte 10 ars))
  okFails ref "ranges:neg-pad" (auditLinkedAranges (flipByte 12 ars))
  okFails ref "ranges:neg-truncate" (auditLinkedAranges (B.take (B.length ars - 8) ars))
  okFails ref "ranges:neg-overlap-emit" (emitLinkedAranges [(0, 16), (8, 8)])
  okFails ref "ranges:neg-backward-emit" (emitLinkedAranges [(16, 1), (0, 6)])
  okFails ref "ranges:neg-unwind-oob" (auditUnwindIndex ui 8)
  putStrLn "ranges: done"

-- ------------------------------------------------------------ relocatable ELF objects

unitRelocElf :: Counts -> IO (B.ByteString, B.ByteString)
unitRelocElf ref = do
  x86o <- expectRight ref "object:emit-x86" (emitRelocElf ArchX86_64 x86Caller)
  a64o <- expectRight ref "object:emit-a64" (emitRelocElf ArchAArch64 aarch64Caller)
  x86sects <- expectRight ref "object:decode-x86" (decodeRelocElfSections x86o)
  a64sects <- expectRight ref "object:decode-a64" (decodeRelocElfSections a64o)
  ok ref "object:names-x86" ([n | (n, _, _) <- x86sects] == laneNames)
  ok ref "object:names-a64" ([n | (n, _, _) <- a64sects] == laneNames)
  ok ref "object:sizes-x86" (all (\(_, _, s) -> s > 0) (tailSections x86sects))
  ok ref "object:sizes-a64" (all (\(_, _, s) -> s > 0) (tailSections a64sects))
  x86textSize <- expectRight ref "object:textsize-x86" (sectionSize ".text" x86sects)
  x86eh <- expectRight ref "object:ehslice-x86" (sectionSlice ".eh_frame" x86o x86sects)
  x86rep <- expectRight ref "object:eh-x86" (auditEhFrameChain ArchX86_64 x86eh x86textSize)
  ok ref "object:eh-census-x86" (ecrCies x86rep == 1 && ecrFdes x86rep == 1)
  x86ars <- expectRight ref "object:arslice-x86" (sectionSlice ".debug_aranges" x86o x86sects)
  x86arsBack <- expectRight ref "object:aranges-x86" (auditLinkedAranges x86ars)
  ok ref "object:aranges-x86" (x86arsBack == [(0, x86textSize)])
  a64textSize <- expectRight ref "object:textsize-a64" (sectionSize ".text" a64sects)
  a64eh <- expectRight ref "object:ehslice-a64" (sectionSlice ".eh_frame" a64o a64sects)
  a64rep <- expectRight ref "object:eh-a64" (auditEhFrameChain ArchAArch64 a64eh a64textSize)
  ok ref "object:eh-census-a64" (ecrCies a64rep == 1 && ecrFdes a64rep == 1)
  x86rela <- expectRight ref "object:relasize-x86" (sectionSize ".rela.text" x86sects)
  ok ref "object:rela-count-x86" (x86rela == 24)
  a64rela <- expectRight ref "object:relasize-a64" (sectionSize ".rela.text" a64sects)
  ok ref "object:rela-count-a64" (a64rela == 24)
  x86o2 <- expectRight ref "object:emit-x86-again" (emitRelocElf ArchX86_64 x86Caller)
  ok ref "object:deterministic" (x86o == x86o2)
  -- Negative: malformed objects fail closed.
  okFails ref "object:neg-arch-mismatch" (emitRelocElf ArchAArch64 x86Caller)
  okFails ref "object:neg-bad-magic" (decodeRelocElfSections (flipByte 0 x86o))
  okFails ref "object:neg-truncate" (decodeRelocElfSections (B.take (B.length x86o - 100) x86o))
  okFails ref "object:neg-machine" (decodeRelocElfSections (flipByte 18 x86o))
  putStrLn "object: done"
  return (x86o, a64o)
  where
    laneNames :: [String]
    laneNames = ["", ".text", ".eh_frame", ".debug_aranges", ".symtab", ".strtab", ".shstrtab", ".rela.text"]
    tailSections :: [(String, Word64, Word64)] -> [(String, Word64, Word64)]
    tailSections sects = case sects of
      [] -> []
      (_ : rest) -> rest
    sectionSize :: String -> [(String, Word64, Word64)] -> Either String Word64
    sectionSize want sects = case [s | (n, _, s) <- sects, n == want] of
      (s : _) -> Right s
      [] -> Left ("x2e-check: missing section: " ++ want)
    sectionSlice :: String -> B.ByteString -> [(String, Word64, Word64)] -> Either String B.ByteString
    sectionSlice want bs sects = case [(o, s) | (n, o, s) <- sects, n == want] of
      ((off, size) : _) ->
        if fromIntegral off + fromIntegral size > B.length bs
          then Left "x2e-check: section out of bounds"
          else Right (B.take (fromIntegral size) (B.drop (fromIntegral off) bs))
      [] -> Left ("x2e-check: missing section: " ++ want)

-- ------------------------------------------------------------ live linked images

unitImages :: Counts -> IO ()
unitImages ref = do
  -- ELF x86_64 executable: entry links Abs64 against the callee atom.
  let entryCode = B.pack ([0x48, 0xB8] ++ replicate 8 0 ++ [0xC3])
      entryAtom = mkAtom LinuxX86_64 "x2e.entry" entryCode B.empty 8 [RelocFixup 2 Abs64 "x2e.callee" 0] ["main"] []
      calleeAtom = mkAtom LinuxX86_64 "x2e.callee" (B.pack [0xC3]) B.empty 1 [] ["x2e.callee"] []
  elfImg <- expectRight ref "image:elf-emit" (emitElf ElfExec ElfX86_64 [entryAtom, calleeAtom] "main")
  elfRep <- expectRight ref "image:elf-audit" (auditElfImage elfImg)
  ok ref "image:elf-loads" (not (null (earLoads elfRep)))
  ok ref "image:elf-no-ehframe" (earEhFrame elfRep == Nothing)
  elfImg2 <- expectRight ref "image:elf-emit-again" (emitElf ElfExec ElfX86_64 [entryAtom, calleeAtom] "main")
  ok ref "image:elf-deterministic" (elfImg == elfImg2)
  okFails ref "image:elf-neg-magic" (auditElfImage (flipByte 0 elfImg))
  okFails ref "image:elf-neg-truncate" (auditElfImage (B.take (B.length elfImg - 64) elfImg))
  -- Mach-O arm64 executable: single ret function.
  let armAtom = mkAtom DarwinArm64 "x2e.main" (B.pack [0xC0, 0x03, 0x5F, 0xD6]) B.empty 4 [] ["_main"] []
  machoImg <- expectRight ref "image:macho-emit" (emitMachO [armAtom] "_main" "x2e")
  _ <- expectRight ref "image:macho-verify" (verifyMachO machoImg)
  machoImg2 <- expectRight ref "image:macho-emit-again" (emitMachO [armAtom] "_main" "x2e")
  ok ref "image:macho-deterministic" (machoImg == machoImg2)
  okFails ref "image:macho-neg-magic" (verifyMachO (flipByte 0 machoImg))
  okFails ref "image:macho-neg-truncate" (verifyMachO (B.take (B.length machoImg - 100) machoImg))
  -- PE amd64 executable: Abs64 edge stays in .reloc (exactly one entry).
  let peEntry = mkAtom LinuxX86_64 "x2e.pe.entry" (B.replicate 8 0) B.empty 8 [RelocFixup 0 Abs64 "x2e.pe.target" 0] ["main"] []
      peTarget = mkAtom LinuxX86_64 "x2e.pe.target" (B.pack [0xC3]) B.empty 4 [] ["x2e.pe.target"] []
  peImg <- expectRight ref "image:pe-emit" (emitPe PeAmd64 PeExe [peEntry, peTarget] "main" [])
  peInfo <- expectRight ref "image:pe-verify" (verifyPe PeAmd64 PeExe peImg)
  ok ref "image:pe-relocs" (piRelocs peInfo == 1)
  peImg2 <- expectRight ref "image:pe-emit-again" (emitPe PeAmd64 PeExe [peEntry, peTarget] "main" [])
  ok ref "image:pe-deterministic" (peImg == peImg2)
  okFails ref "image:pe-neg-magic" (verifyPe PeAmd64 PeExe (flipByte 0 peImg))
  okFails ref "image:pe-neg-truncate" (verifyPe PeAmd64 PeExe (B.take (B.length peImg - 100) peImg))
  putStrLn "image: done"

-- ------------------------------------------------------------ external oracles

runTool :: Counts -> String -> String -> [String] -> [String] -> IO ()
runTool ref name tool args markers = do
  found <- findExecutable tool
  case found of
    Nothing -> putStrLn ("SKIP: " ++ name ++ " (" ++ tool ++ " not on PATH)")
    Just path -> do
      (code, out, err) <- readProcessWithExitCode path args ""
      case code of
        ExitSuccess -> do
          ok ref name True
          mapM_ (\m -> okContains ref (name ++ ":" ++ m) m out) markers
        _ -> do
          ok ref name False
          hPutStrLn stderr (name ++ " failed: " ++ err)

unitTools :: Counts -> B.ByteString -> B.ByteString -> IO ()
unitTools ref x86o a64o = do
  tmp <- getTemporaryDirectory
  let x86path = tmp ++ "/x2e-link-tool-x86.o"
      a64path = tmp ++ "/x2e-link-tool-a64.o"
  B.writeFile x86path x86o
  B.writeFile a64path a64o
  runTool ref "tool:readobj-x86" "llvm-readobj" ["--file-headers", "--sections", "--relocations", "--symbols", x86path] [".eh_frame", "x2e.callee"]
  runTool ref "tool:readobj-a64" "llvm-readobj" ["--file-headers", "--sections", "--symbols", a64path] [".debug_aranges", "x2e.acallee"]
  runTool ref "tool:dwarf-x86" "llvm-dwarfdump" ["--eh-frame", "--debug-aranges", x86path] ["CIE", "FDE"]
  runTool ref "tool:objdump-x86" "llvm-objdump" ["--disassemble", x86path] ["ret"]
  foundLld <- findExecutable "ld.lld"
  case foundLld of
    Nothing -> putStrLn "SKIP: tool:ldlink (ld.lld not on PATH)"
    Just lld -> do
      let linkedPath = tmp ++ "/x2e-link-tool-linked.o"
      (code, _, err) <- readProcessWithExitCode lld ["-r", x86path, "-o", linkedPath] ""
      case code of
        ExitSuccess -> do
          linked <- B.readFile linkedPath
          ok ref "tool:ldlink" (B.take 4 linked == B.pack [0x7F, 0x45, 0x4C, 0x46])
          removeFile linkedPath
        _ -> do
          ok ref "tool:ldlink" False
          hPutStrLn stderr ("tool:ldlink failed: " ++ err)
  removeFile x86path
  removeFile a64path
  putStrLn "tool: done"

-- ------------------------------------------------------------ dump-good and VERIFY

dumpGood :: FilePath -> IO Bool
dumpGood dir = do
  x86o <- eitherToIO "emitRelocElf-x86" (emitRelocElf ArchX86_64 x86Caller)
  a64o <- eitherToIO "emitRelocElf-a64" (emitRelocElf ArchAArch64 aarch64Caller)
  x86link <- eitherToIO "link-x86" (linkObjects [x86Caller, x86Callee])
  a64link <- eitherToIO "link-a64" (linkObjects [aarch64Caller, aarch64Callee])
  B.writeFile (dir ++ "/good-x86_64.o") x86o
  B.writeFile (dir ++ "/good-aarch64.o") a64o
  B.writeFile (dir ++ "/linked-x86_64.eh") (liEh x86link)
  B.writeFile (dir ++ "/linked-x86_64.aranges") (liAranges x86link)
  B.writeFile (dir ++ "/linked-aarch64.eh") (liEh a64link)
  B.writeFile (dir ++ "/linked-aarch64.aranges") (liAranges a64link)
  return True
  where
    eitherToIO :: String -> Either String a -> IO a
    eitherToIO _ (Right v) = return v
    eitherToIO what (Left err) = do
      hPutStrLn stderr ("dump-good failed (" ++ what ++ "): " ++ err)
      exitFailure

verifyObjectFile :: FilePath -> B.ByteString -> IO ()
verifyObjectFile path bs = do
  let verdict = do
        sects <- decodeRelocElfSections bs
        let names = [n | (n, _, _) <- sects]
        if names /= ["", ".text", ".eh_frame", ".debug_aranges", ".symtab", ".strtab", ".shstrtab", ".rela.text"]
          then Left "lane section set drift"
          else Right ()
        textSize <- sectionSize sects ".text"
        eh <- sectionSlice bs sects ".eh_frame"
        _ <- auditEhFrameChain (archOf bs) eh textSize
        ars <- sectionSlice bs sects ".debug_aranges"
        ranges <- auditLinkedAranges ars
        if null ranges
          then Left "empty aranges"
          else Right ()
        relaSize <- sectionSize sects ".rela.text"
        if relaSize == 0 || relaSize `mod` 24 /= 0
          then Left "bad rela size"
          else Right ()
  case verdict of
    Right _ -> putStrLn ("VERIFY-OK " ++ path)
    Left err -> putStrLn ("VERIFY-REJECT " ++ path ++ ": " ++ err)
  where
    archOf :: B.ByteString -> Arch
    archOf bytes
      | B.length bytes > 19 && B.index bytes 18 == 62 = ArchX86_64
      | otherwise = ArchAArch64
    sectionSize :: [(String, Word64, Word64)] -> String -> Either String Word64
    sectionSize sects want = case [s | (n, _, s) <- sects, n == want] of
      (s : _) -> Right s
      [] -> Left ("missing section: " ++ want)
    sectionSlice :: B.ByteString -> [(String, Word64, Word64)] -> String -> Either String B.ByteString
    sectionSlice bytes sects want = case [(o, s) | (n, o, s) <- sects, n == want] of
      ((off, size) : _) -> Right (B.take (fromIntegral size) (B.drop (fromIntegral off) bytes))
      [] -> Left ("missing section: " ++ want)

classifyFile :: FilePath -> IO ()
classifyFile path = do
  bs <- B.readFile path
  if ".o" `isSuffixOf` path
    then verifyObjectFile path bs
    else
      if ".eh" `isSuffixOf` path
        then case checkEhFrameBytes bs of
          Right info ->
            if ehCieCount info >= 1 && ehFdeCount info >= 1
              then putStrLn ("VERIFY-OK " ++ path)
              else putStrLn ("VERIFY-REJECT " ++ path ++ ": empty chain")
          Left err -> putStrLn ("VERIFY-REJECT " ++ path ++ ": " ++ err)
        else
          if ".aranges" `isSuffixOf` path
            then case auditLinkedAranges bs of
              Right ranges ->
                if null ranges
                  then putStrLn ("VERIFY-REJECT " ++ path ++ ": empty aranges")
                  else putStrLn ("VERIFY-OK " ++ path)
              Left err -> putStrLn ("VERIFY-REJECT " ++ path ++ ": " ++ err)
            else putStrLn ("VERIFY-REJECT " ++ path ++ ": unknown artifact kind")
  where
    isSuffixOf :: String -> String -> Bool
    isSuffixOf suf str = reverse suf `isPrefixOf` reverse str

-- ------------------------------------------------------------ main

runSuite :: Counts -> IO ()
runSuite ref = do
  unitEhFrame ref
  unitPc32 ref
  unitLink ref
  unitRanges ref
  (x86o, a64o) <- unitRelocElf ref
  unitImages ref
  unitTools ref x86o a64o

main :: IO ()
main = do
  args <- getArgs
  case args of
    ("--dump-good" : dir : _) -> do
      good <- dumpGood dir
      if good
        then return ()
        else exitFailure
    _ ->
      if any ("--" `isPrefixOf`) args
        then do
          hPutStrLn stderr "usage: x2e-link-check [--dump-good DIR] [FILE ...]"
          exitFailure
        else case args of
          [] -> do
            ref <- newIORef (0, 0)
            runSuite ref
            (passed, failed) <- readIORef ref
            putStrLn ("X2E-LINK: " ++ show passed ++ " passed, " ++ show failed ++ " failed")
            if failed == 0
              then return ()
              else exitFailure
          files -> mapM_ classifyFile files
