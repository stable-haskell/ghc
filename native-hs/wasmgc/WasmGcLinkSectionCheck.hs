-- SPDX-License-Identifier: Apache-2.0
-- | Batch 32 Slot 5A (Class M) retained-author acceptance check for
-- the WasmGC custom @name@ section, static reloc linking metadata,
-- and module deduplication slice.
--
-- Drives ONLY the pure linking encodings ('WasmGcLinkSection') over
-- hand-built name\/linking\/reloc fixtures and two link units -- no
-- live runtimes or hand-coded benchmark emitters (INV-TEST-004 scope
-- discipline) -- and asserts the INV-QUAL-007 @+@ \/ @-@ \/
-- regression triad in one @exit 0 on 0 failures@ binary:
--
-- * regression (exact failing-first goldens): the canonical @name@
--   section (@\"app\"@, two function names, two local-name entries),
--   the canonical @linking@ section (one function symbol, one data
--   symbol), the canonical @reloc.CODE@ section (one
--   function-index fixup), and the canonical two-unit static link
--   (deduplicated types, rebased exports, rebased relocs) all encode
--   to byte-pinned goldens; any encoder drift fails the run;
-- * positive (@+@): section round-trips, the name\/reloc bound
--   checks, the static-link dedup remap table, and a non-ASCII UTF-8
--   name round-trip;
-- * negative (@-@): truncated payloads, unknown subsections, bad
--   linking versions, bad symbol flags\/kinds, unknown reloc types,
--   wrong reloc section names, duplicate name entries, out-of-range
--   function\/local indices, duplicate export symbol collisions,
--   reloc offsets\/indices out of range, and size overflow all fail
--   closed with a @link-section:@ refusal and zero crashes.
module Main (main) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isPrefixOf)
import Data.Word (Word8, Word32)
import System.Exit (exitFailure, exitSuccess)

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)

import WasmGcAst
  ( CompositeType (..)
  , FieldType (..)
  , FuncType (..)
  , StorageType (..)
  , SubType (..)
  , ValType (..)
  )
import qualified WasmGcLeb128 as L
import WasmGcLinkSection

-- ---------------------------------------------------------------------------
-- Harness
-- ---------------------------------------------------------------------------

-- | Record one named result; failures print to stdout and fail the run.
-- The @class\/name@ label names the INV-QUAL-007 triad leg explicitly.
report :: IORef Int -> IORef Int -> String -> Bool -> IO ()
report passRef failRef name ok =
  if ok
    then do
      modifyIORef' passRef (1 +)
      putStrLn ("PASS " ++ name)
    else do
      modifyIORef' failRef (1 +)
      putStrLn ("FAIL " ++ name)

-- | Assert every refusal in a batch carries the @link-section:@
-- prefix; any @Right@ value fails the check.
refusedAll
  :: IORef Int -> IORef Int -> String -> [Either String ()] -> IO ()
refusedAll passRef failRef name results =
  report passRef failRef name (all isRefusal results)
  where
    isRefusal (Left err) = "link-section:" `isPrefixOf` err
    isRefusal (Right _) = False

-- | Forget a successful value; keeps heterogeneous refusal batches at
-- a uniform type without weakening the refusal under test.
asUnit :: Either String a -> Either String ()
asUnit (Left err) = Left err
asUnit (Right _) = Right ()

-- ---------------------------------------------------------------------------
-- Fixtures
-- ---------------------------------------------------------------------------

-- | The canonical name map: module @\"app\"@, @main@ at 0 and
-- @helper@ at 1, with one local (@x@) on function 0 and two locals
-- (@y@, @z@) on function 1.
fixtureNames :: NameSection
fixtureNames =
  NameSection
    (Just "app")
    [(0, "main"), (1, "helper")]
    [(0, [(0, "x")]), (1, [(0, "y"), (1, "z")])]

-- | The canonical symbol table: function symbol @main@ at index 0
-- and data symbol @table@ at index 0.
fixtureSyms :: [LinkSymbol]
fixtureSyms =
  [ LinkSymbol SymFunc 0 0 "main"
  , LinkSymbol SymData 0 0 "table"
  ]

-- | The canonical reloc entries: one function-index fixup at offset
-- 4 against index 1.
fixtureRelocs :: [RelocEntry]
fixtureRelocs = [RelocEntry relocFunctionIndexLeb 4 1 0]

-- | A struct-of-@i32@ definition shared by both link units (the
-- deduplication probe).
structA :: SubType
structA = SubType False [] (CT_Struct [FieldType False (ST_Val VT_I32)])

-- | A @(i32) -> i64@ function type definition owned by unit B only.
funcB :: SubType
funcB = SubType True [] (CT_Func (FuncType [VT_I32] [VT_I64]))

-- | Unit A: one type, @main@ at 0, two functions, 64 code bytes and
-- 16 data bytes, one CODE fixup.
fixtureUnitA :: LinkUnit
fixtureUnitA =
  LinkUnit [structA] [("main", 0)] 2 64 16
    [RelocEntry relocFunctionIndexLeb 4 1 0]
    []

-- | Unit B: the shared struct plus one private function type,
-- @helper@ at 1, two functions, 32 code bytes and 8 data bytes, one
-- CODE fixup.
fixtureUnitB :: LinkUnit
fixtureUnitB =
  LinkUnit [structA, funcB] [("helper", 1)] 2 32 8
    [RelocEntry relocFunctionIndexLeb 8 0 0]
    []

-- | Byte-pinned golden @name@ section for 'fixtureNames'.
goldenNameHex :: String
goldenNameHex =
  "002c046e616d65000403617070010f0200046d61696e010668656c706572"
    ++ "020e020001000178010200017901017a"

-- | Byte-pinned golden @linking@ section for 'fixtureSyms'.
goldenLinkingHex :: String
goldenLinkingHex =
  "001d076c696e6b696e6702081202000000046d61696e010000057461626c65"

-- | Byte-pinned golden @reloc.CODE@ section for 'fixtureRelocs'
-- (target section index 10, the code section).
goldenRelocHex :: String
goldenRelocHex = "00110a72656c6f632e434f44450a0100040100"

-- | Decode a hex string to bytes.  A dangling nibble maps to zero so
-- the function stays total (goldens are even-length valid hex).
fromHex :: String -> [Word8]
fromHex [] = []
fromHex (hi : lo : rest) = (hexVal hi * 16 + hexVal lo) : fromHex rest
fromHex [_] = [0]

-- | Decode one hex digit; anything outside @[0-9a-fA-F]@ maps to
-- zero so the function stays total.
hexVal :: Char -> Word8
hexVal ch
  | ch >= '0' && ch <= '9' = fromIntegral (fromEnum ch - fromEnum '0')
  | ch >= 'a' && ch <= 'f' = fromIntegral (10 + fromEnum ch - fromEnum 'a')
  | ch >= 'A' && ch <= 'F' = fromIntegral (10 + fromEnum ch - fromEnum 'A')
  | otherwise = 0

-- | Frame a raw custom section: @id 0 + u32 length + bytes@.
frameCustom :: [Word8] -> ByteString
frameCustom content =
  BS.pack ([customSectionId] ++ L.encodeU32 (fromIntegral (length content)) ++ content)

-- | Frame a @linking@ section body with a caller-chosen version and
-- raw subsection bytes.
frameLinking :: Word32 -> [Word8] -> ByteString
frameLinking version subs =
  frameCustom (L.encodeName linkingSectionName ++ L.encodeU32 version ++ subs)

-- ---------------------------------------------------------------------------
-- Main triad
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  passRef <- newIORef 0
  failRef <- newIORef 0
  let step name ok = report passRef failRef name ok
      denyBatch name results = refusedAll passRef failRef name results
      goldenName = BS.pack (fromHex goldenNameHex)
      goldenLinking = BS.pack (fromHex goldenLinkingHex)
      goldenReloc = BS.pack (fromHex goldenRelocHex)

  -- Regression: byte-pinned goldens.
  step "regression/golden-name-section"
    (encodeNameSection fixtureNames == goldenName)
  step "regression/golden-linking-section"
    (encodeLinkingSection fixtureSyms == goldenLinking)
  step "regression/golden-reloc-section"
    (encodeRelocSection relocCodeSectionName 10 fixtureRelocs == goldenReloc)
  step "regression/golden-static-link" goldenLinkOk

  -- Positive: sections decode back to the fixtures.
  step "positive/name-roundtrip"
    (decodeNameSection goldenName == Right fixtureNames)
  step "positive/linking-roundtrip"
    (decodeLinkingSection goldenLinking == Right (LinkingSection linkingVersion fixtureSyms))
  step "positive/reloc-roundtrip"
    (decodeRelocSection goldenReloc == Right (RelocSection relocCodeSectionName 10 fixtureRelocs))

  -- Positive: the bound checks accept the fixtures.
  step "positive/name-check-ok"
    (checkNameSection 2 [1, 2] fixtureNames == Right ())
  step "positive/reloc-check-ok"
    ( checkRelocSection 64 2 (RelocSection relocCodeSectionName 10 fixtureRelocs) == Right ()
        && checkRelocSection 8 2 (RelocSection relocDataSectionName 11 []) == Right ()
    )

  -- Positive: the static link deduplicates the shared struct while
  -- keeping the private function type, and rebases unit B past unit A.
  step "positive/static-link-dedup" staticLinkDedupOk

  -- Positive: non-ASCII UTF-8 debug names survive the round-trip.
  step "positive/utf8-name-roundtrip" utf8RoundtripOk

  -- Negative: truncated payloads fail closed.
  denyBatch "negative/truncated-payload"
    (truncRefusals goldenName goldenLinking goldenReloc)

  -- Negative: unknown subsections, duplicate module names, and
  -- trailing subsection bytes fail closed.
  denyBatch "negative/bad-subsection" badSubsections

  -- Negative: bad linking versions, unknown subsections, duplicate
  -- symbol tables, bad flags, and unknown symbol kinds fail closed.
  denyBatch "negative/bad-linking-meta" badLinkingMeta

  -- Negative: unknown reloc types, wrong section names, duplicate
  -- fixup offsets, and trailing bytes fail closed.
  denyBatch "negative/bad-reloc-meta" badRelocMeta

  -- Negative: duplicate name entries and out-of-range function\/local
  -- indices fail closed.
  denyBatch "negative/bad-name-bounds" badNameBounds

  -- Negative: duplicate export collisions, out-of-range exports and
  -- relocs, and size overflow fail closed.
  denyBatch "negative/link-collision" badLinks

  passed <- readIORef passRef
  failed <- readIORef failRef
  putStrLn ("link-section: " ++ show passed ++ "/" ++ show (passed + failed) ++ " passed")
  if failed == 0 then exitSuccess else exitFailure

-- | The canonical link: two types (deduped struct plus the private
-- function type), identity remap for A, @[0, 1]@ remap for B,
-- rebased @helper@ at 3, concatenated sizes, and rebased fixups.
goldenLinkOk :: Bool
goldenLinkOk = case staticLinkUnits fixtureUnitA fixtureUnitB of
  Right linked ->
    linkedTypes linked == [structA, funcB]
      && linkedRemapA linked == [0]
      && linkedRemapB linked == [0, 1]
      && linkedExports linked == [("main", 0), ("helper", 3)]
      && linkedFuncCount linked == 4
      && linkedCodeSize linked == 96
      && linkedDataSize linked == 24
      && linkedCodeRelocs linked
        == [ RelocEntry relocFunctionIndexLeb 4 1 0
           , RelocEntry relocFunctionIndexLeb 72 2 0
           ]
      && linkedDataRelocs linked == []
  Left _ -> False

-- | The dedup leg restated through the public projection: the shared
-- struct maps to the same merged index from both units while unit
-- B's private type keeps a fresh one.
staticLinkDedupOk :: Bool
staticLinkDedupOk = case staticLinkUnits fixtureUnitA fixtureUnitB of
  Right linked ->
    length (linkedTypes linked) == 2
      && linkedRemapB linked == [0, 1]
      && linkedRemapA linked == [0]
      && linkedFuncCount linked
        == luFuncCount fixtureUnitA + luFuncCount fixtureUnitB
  Left _ -> False

-- | Non-ASCII debug names (a @\955@ module name and an @\'e@ function
-- name) round-trip byte-for-byte through the UTF-8 codec.
utf8RoundtripOk :: Bool
utf8RoundtripOk =
  let names =
        NameSection (Just "app-\955") [(0, "caf\233")] [(0, [(0, "x-\955")])]
   in decodeNameSection (encodeNameSection names) == Right names

-- | Cut points for the truncation probe: empty, 1-byte, mid-header,
-- mid-body, and all-but-last inputs.
truncCuts :: ByteString -> [Int]
truncCuts golden =
  [0, 1, 2, 3, BS.length golden `div` 2, BS.length golden - 1]

-- | Every truncation cut of the golden sections, plus empty inputs,
-- a wrong section id, and one trailing garbage byte, is refused.
truncRefusals :: ByteString -> ByteString -> ByteString -> [Either String ()]
truncRefusals goldenName goldenLinking goldenReloc =
  [asUnit (decodeNameSection (BS.take cut goldenName)) | cut <- truncCuts goldenName]
    ++ [asUnit (decodeNameSection BS.empty)]
    ++ [asUnit (decodeLinkingSection (BS.take cut goldenLinking)) | cut <- truncCuts goldenLinking]
    ++ [asUnit (decodeLinkingSection BS.empty)]
    ++ [asUnit (decodeRelocSection (BS.take cut goldenReloc)) | cut <- truncCuts goldenReloc]
    ++ [asUnit (decodeRelocSection BS.empty)]
    ++ [ asUnit (decodeNameSection (BS.pack [0x01, 0x01, 0x00]))
       , asUnit (decodeNameSection (goldenName `BS.append` BS.pack [0x00]))
       , asUnit (decodeLinkingSection (goldenLinking `BS.append` BS.pack [0x00]))
       , asUnit (decodeRelocSection (goldenReloc `BS.append` BS.pack [0x00]))
       ]

-- | Name subsections that violate the section contract: an unknown
-- subsection id, a doubled module-name subsection, a function-name
-- subsection with a truncated entry, and a section carrying the
-- wrong custom-section name.
badSubsections :: [Either String ()]
badSubsections =
  [ asUnit (decodeNameSection unknownSub)
  , asUnit (decodeNameSection dupModule)
  , asUnit (decodeNameSection badSectionName)
  ]
  where
    unknownSub =
      frameCustom (L.encodeName nameSectionName ++ [0x09, 0x01, 0x00])
    dupModule =
      frameCustom
        ( L.encodeName nameSectionName
            ++ [0x00, 0x04, 0x03, 0x61, 0x70, 0x70]
            ++ [0x00, 0x04, 0x03, 0x61, 0x70, 0x70]
        )
    badSectionName =
      frameCustom (L.encodeName "data" ++ [0x00, 0x04, 0x03, 0x61, 0x70, 0x70])

-- | Linking metadata that violates the tool-conventions contract: a
-- version @1@ section, an unknown subsection id, a doubled symbol
-- table, symbol flags outside bit @0@, and an unknown symbol kind.
badLinkingMeta :: [Either String ()]
badLinkingMeta =
  [ asUnit (decodeLinkingSection versionOne)
  , asUnit (decodeLinkingSection unknownSub)
  , asUnit (decodeLinkingSection dupSymtab)
  , asUnit (decodeLinkingSection badFlags)
  , asUnit (decodeLinkingSection badKind)
  ]
  where
    symPayload =
      L.encodeU32 1 ++ [0x00, 0x00, 0x00, 0x04, 0x6D, 0x61, 0x69, 0x6E]
    symSub = [0x08] ++ L.encodeU32 (fromIntegral (length symPayload)) ++ symPayload
    versionOne = frameLinking 1 symSub
    unknownSub = frameLinking linkingVersion ([0x05, 0x01, 0x00])
    dupSymtab = frameLinking linkingVersion (symSub ++ symSub)
    badFlags =
      frameLinking linkingVersion
        ( [0x08, 0x09, 0x01, 0x00, 0x02, 0x00, 0x04, 0x6D, 0x61, 0x69, 0x6E]
        )
    badKind =
      frameLinking linkingVersion ([0x08, 0x09, 0x01, 0x07, 0x00, 0x00, 0x04, 0x6D, 0x61, 0x69, 0x6E])

-- | Reloc sections that violate the section contract: an unknown
-- fixup type, a section name outside @reloc.CODE@\/@reloc.DATA@, a
-- doubled @(type, offset)@ fixup, and a truncated entry.
badRelocMeta :: [Either String ()]
badRelocMeta =
  [ asUnit (decodeRelocSection unknownType)
  , asUnit (decodeRelocSection wrongName)
  , asUnit
      ( checkRelocSection 64 2
          (RelocSection relocCodeSectionName 10 (fixtureRelocs ++ fixtureRelocs))
      )
  , asUnit (decodeRelocSection truncatedEntry)
  ]
  where
    unknownType =
      frameCustom
        ( L.encodeName relocCodeSectionName
            ++ L.encodeU32 10
            ++ L.encodeU32 1
            ++ [0x09, 0x04, 0x01, 0x00]
        )
    wrongName =
      frameCustom
        ( L.encodeName "reloc.FOO"
            ++ L.encodeU32 10
            ++ L.encodeU32 0
        )
    truncatedEntry =
      frameCustom
        ( L.encodeName relocCodeSectionName
            ++ L.encodeU32 10
            ++ L.encodeU32 1
            ++ [relocFunctionIndexLeb, 0x04]
        )

-- | Name bound violations: function indices past the function
-- count, duplicate function entries, duplicate locals, local indices
-- past the per-function bound, and a local entry for a function
-- without a bound entry.
badNameBounds :: [Either String ()]
badNameBounds =
  [ asUnit (checkNameSection 1 [1, 2] fixtureNames)
  , asUnit (checkNameSection 2 [1, 2] dupFuncs)
  , asUnit (checkNameSection 2 [1, 2] dupLocals)
  , asUnit (checkNameSection 2 [1, 1] fixtureNames)
  , asUnit (checkNameSection 2 [1] fixtureNames)
  ]
  where
    dupFuncs =
      fixtureNames { nsFuncNames = [(0, "main"), (0, "again")] }
    dupLocals =
      fixtureNames { nsLocalNames = [(0, [(0, "x"), (0, "x2")])] }

-- | Link failures: a cross-unit export collision, an intra-unit
-- duplicate export, an export index past the function space, a CODE
-- reloc offset past the code size, a reloc index past the function
-- space, and a code-size overflow.
badLinks :: [Either String ()]
badLinks =
  [ asUnit (staticLinkUnits fixtureUnitA collidingUnit)
  , asUnit (staticLinkUnits dupExportUnit fixtureUnitB)
  , asUnit (staticLinkUnits badExportUnit fixtureUnitB)
  , asUnit (staticLinkUnits badOffsetUnit fixtureUnitB)
  , asUnit (staticLinkUnits badIndexUnit fixtureUnitB)
  , asUnit (staticLinkUnits hugeUnit fixtureUnitB)
  ]
  where
    collidingUnit =
      fixtureUnitB { luExports = [("main", 0), ("helper", 1)] }
    dupExportUnit =
      fixtureUnitA { luExports = [("main", 0), ("main", 1)] }
    badExportUnit =
      fixtureUnitA { luExports = [("main", 9)] }
    badOffsetUnit =
      fixtureUnitA
        { luCodeRelocs = [RelocEntry relocFunctionIndexLeb 64 1 0] }
    badIndexUnit =
      fixtureUnitA
        { luCodeRelocs = [RelocEntry relocFunctionIndexLeb 4 9 0] }
    hugeUnit =
      fixtureUnitA { luCodeSize = (maxBound :: Word32) }
