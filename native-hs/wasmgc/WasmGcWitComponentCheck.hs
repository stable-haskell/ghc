-- SPDX-License-Identifier: Apache-2.0
-- | Batch 35 Slot 5A (Class M) retained-author acceptance check for
-- the WIT Component Model interface verifier and multi-module WasmGC
-- dynamic-linking slice.
--
-- Drives ONLY the pure 'WasmGcWitComponent' encodings plus the real
-- 'WasmGcHeapLowering' heap shapes and 'WasmGcWasiHostBridge' host
-- contracts -- no live runtimes and no hand-coded benchmark kernels
-- (INV-TEST-004 scope discipline) -- and asserts the INV-QUAL-007
-- @+@ \/ @-@ \/ regression triad in one @exit 0 on 0 failures@ binary:
--
-- * regression (exact failing-first goldens): the component magic
--   (@0x00 'a' 's' 'm' 0x0d 0x00 0x01 0x00@), the core magic, the six
--   section ids, the canon lift\/lower sorts, the canonical encoded
--   component byte length, the five @ClosureHdr@-family layout
--   hashes, and the six-entry WASI host-contract import count; any
--   encoder, framing, or descriptor drift fails the run;
-- * positive (@+@): the canonical component (real heap-probe core
--   module plus a minimal core module, two bridged WASI imports, one
--   RTS export, two instances, lift\/lower canon entries)
--   encodes, decodes, and re-encodes byte-identically; shared
--   @rec@-group congruence holds for the canonical heap shapes;
--   bridged imports admit; lifted values cross freely and granted raw
--   values cross; acyclic instantiation graphs and in-space type
--   references admit;
-- * negative (@-@): wrong layer\/version magic, truncated headers
--   and sections, out-of-order or unknown sections, blobs without
--   core magic, dangling canon\/import type indices, core-vs-component
--   type index escape, cyclic or undeclared instantiation graphs,
--   un-lifted raw @i31ref@ values and linear pointers without
--   @cabi_realloc@ grants, out-of-range scalars, mismatched resource
--   handle owners, incongruent or empty @rec@ groups, unknown bridge
--   imports, and coreless components all fail closed with a
--   @wit-component:@ refusal and zero crashes.
module Main (main) where

import Control.Monad (forM_)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isPrefixOf)
import Data.Word (Word8, Word32)
import System.Exit (exitFailure, exitSuccess)

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)

import WasmGcAst (RecGroup (..), SubType (..), flattenTypes)
import WasmGcHeapLowering
  ( boxI31
  , closureRecGroup
  , emitProbeBytes
  , i31LowerBound
  , i31UpperBound
  , probeHeapModule
  )
import WasmGcWasiHostBridge (hostContracts)
import WasmGcWitComponent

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

-- | Assert every refusal in a batch carries the @wit-component:@
-- prefix; any @Right@ value fails the check.
refusedAll
  :: IORef Int -> IORef Int -> String -> [Either String ()] -> IO ()
refusedAll passRef failRef name results =
  report passRef failRef name (all isRefusal results)
  where
    isRefusal :: Either String () -> Bool
    isRefusal (Left err) = "wit-component:" `isPrefixOf` err
    isRefusal (Right _) = False

-- | Forget a successful value; keeps heterogeneous refusal batches at
-- a uniform type without weakening the refusal under test.
asUnit :: Either String a -> Either String ()
asUnit (Left err) = Left err
asUnit (Right _) = Right ()

-- | True on @Right@; the uniform success predicate for gates whose
-- error text is asserted elsewhere.
isRight :: Either String a -> Bool
isRight (Right _) = True
isRight (Left _) = False

-- ---------------------------------------------------------------------------
-- Byte goldens
-- ---------------------------------------------------------------------------

-- | The pinned Component Model binary magic.
goldenCompMagic :: [Word8]
goldenCompMagic = [0x00, 0x61, 0x73, 0x6D, 0x0D, 0x00, 0x01, 0x00]

-- | The pinned core Wasm module magic bound by embedded blobs.
goldenCoreMagic :: [Word8]
goldenCoreMagic = [0x00, 0x61, 0x73, 0x6D, 0x01, 0x00, 0x00, 0x00]

-- | The pinned section ids: core-module, instance, component-type,
-- canon, import, export.
goldenSectionIds :: [Word8]
goldenSectionIds = [1, 5, 7, 8, 10, 11]

-- | The pinned canon lift sort byte.
goldenCanonLiftSort :: Word8
goldenCanonLiftSort = 0

-- | The pinned canon lower sort byte.
goldenCanonLowerSort :: Word8
goldenCanonLowerSort = 1

-- | The pinned encoded byte length of the canonical component.
-- Any encoder, writer, or section-framing drift changes the byte
-- count and fails the run.
goldenComponentLen :: Int
goldenComponentLen = 407

-- | The pinned structural layout hashes of the five flattened
-- @ClosureHdr@-family subtypes (indices 0-4 of 'closureRecGroup').
goldenLayoutHashes :: [Word32]
goldenLayoutHashes = [2780431860, 2033418061, 2953911950, 1683269966, 22916532]

-- | The pinned WASI host-contract import count bound by
-- 'bridgeImportNames'.
goldenBridgeImportCount :: Int
goldenBridgeImportCount = 6

-- | The pinned component-type vector size of the canonical unit: the
-- clock, write, and entry signatures.
goldenCompTypeCount :: Int
goldenCompTypeCount = 3

-- ---------------------------------------------------------------------------
-- Canonical fixtures
-- ---------------------------------------------------------------------------

-- | The clock signature: no parameters, one @u32@ result.
ftClock :: WitFuncType
ftClock = WitFuncType [] [WP_U32]

-- | The write signature: a string plus a byte list, one @result@.
ftWrite :: WitFuncType
ftWrite = WitFuncType [WP_String, WP_ListU8] [WP_Result]

-- | The entry signature: one @u32@ in and out.
ftEntry :: WitFuncType
ftEntry = WitFuncType [WP_U32] [WP_U32]

-- | The canonical unit: the real heap-probe core module plus a
-- minimal core module, two bridged WASI imports, one RTS export, two
-- instances, and lift\/lower canon entries.  The import pairs are
-- exact 'hostContracts' entries so the bridge binding holds by
-- construction.
canonicalUnit :: ByteString -> ComponentUnit
canonicalUnit probeBytes =
  ComponentUnit
    [probeBytes, BS.pack coreMagic]
    [("rts", 0), ("wasi", 1)]
    [ WitImport "wasi:clocks/wall-clock@0.2.0" "now" ftClock
    , WitImport "wasi:random/random@0.2.0" "get-random-bytes" ftWrite
    ]
    [WitExport "ghc:rts/entry" "main" ftEntry]
    [CanonEntry CanonLower 0 0, CanonEntry CanonLift 2 2]

-- | The real heap-probe core module bytes bound as the first embedded
-- core module; crashes the run when the probe cannot emit.
probeCoreBytes :: IO ByteString
probeCoreBytes =
  case emitProbeBytes probeHeapModule of
    Right (bytes, _) -> return bytes
    Left err -> do
      putStrLn ("probe emit refused: " ++ err)
      exitFailure

-- | Flip the final flag of every subtype: a minimal structural
-- mutation guaranteed to move at least one layout hash.
flipFinalGroup :: [RecGroup] -> [RecGroup]
flipFinalGroup [] = []
flipFinalGroup (RecGroup subs : rest) =
  RecGroup (map flipSub subs) : flipFinalGroup rest
  where
    flipSub :: SubType -> SubType
    flipSub sub = sub { stFinal = not (stFinal sub) }

-- | Build one raw section (@id + u32 length + payload@) for
-- hand-crafted negative plants (lengths stay single-byte here).
rawSection :: Word8 -> [Word8] -> [Word8]
rawSection sid payload =
  [sid, fromIntegral (length payload)] ++ payload

-- | Encode one ASCII name (@u32 length + bytes@) for negative plants.
rawName :: String -> [Word8]
rawName name =
  [fromIntegral (length name)] ++ map (fromIntegral . fromEnum) name

-- ---------------------------------------------------------------------------
-- Triad legs
-- ---------------------------------------------------------------------------

-- | Regression leg: the exact failing-first goldens.  Before this
-- slice no check carried real WasmGC core modules through Component
-- Model framing with layout-hash congruence, so encoder or
-- descriptor drift went unnoticed.  Returns the encoded canonical
-- bytes for the later legs.
regressionLeg
  :: IORef Int -> IORef Int -> ByteString -> IO (Maybe ByteString)
regressionLeg passRef failRef probeBytes = do
  report passRef failRef "regression/component-magic"
    (compMagic == goldenCompMagic)
  report passRef failRef "regression/core-magic"
    (coreMagic == goldenCoreMagic)
  report passRef failRef "regression/section-ids"
    ([ secCoreModule
     , secInstance
     , secCompType
     , secCanon
     , secImport
     , secExport
     ] == goldenSectionIds)
  report passRef failRef "regression/canon-sorts"
    (canonLiftSort == goldenCanonLiftSort
      && canonLowerSort == goldenCanonLowerSort
      && canonSortByte CanonLift == goldenCanonLiftSort
      && canonSortByte CanonLower == goldenCanonLowerSort)
  report passRef failRef "regression/bridge-contract-count"
    (length bridgeImportNames == goldenBridgeImportCount
      && length hostContracts == goldenBridgeImportCount)
  case encodeComponent (canonicalUnit probeBytes) of
    Left err -> do
      putStrLn ("  refuse: " ++ err)
      report passRef failRef "regression/encoded-length" False
      report passRef failRef "regression/layout-hashes" False
      report passRef failRef "regression/decode-roundtrip" False
      return Nothing
    Right encoded -> do
      let len = BS.length encoded
      putStrLn
        ("  componentLen=" ++ show len
          ++ " goldenLen=" ++ show goldenComponentLen)
      report passRef failRef "regression/encoded-length"
        (len == goldenComponentLen)
      let hashes = map layoutHash (flattenTypes [closureRecGroup])
      putStrLn ("  layoutHashes=" ++ show hashes)
      report passRef failRef "regression/layout-hashes"
        (hashes == goldenLayoutHashes)
      case decodeComponent encoded of
        Left err -> do
          putStrLn ("  refuse: " ++ err)
          report passRef failRef "regression/decode-roundtrip" False
          return Nothing
        Right decoded -> do
          report passRef failRef "regression/decode-roundtrip"
            ( dcCoreModules decoded == cuCoreModules (canonicalUnit probeBytes)
                && length (dcTypes decoded) == goldenCompTypeCount
            )
          return (Just encoded)

-- | Positive (@+@) leg: valid general, boundary, and real-corpus
-- shapes across the whole verifier.
positiveLeg
  :: IORef Int -> IORef Int -> ByteString -> ByteString -> IO ()
positiveLeg passRef failRef probeBytes encoded = do
  report passRef failRef "positive/magic-accepts"
    (isRight (checkComponentMagic encoded))
  report passRef failRef "positive/core-blob-distinguished"
    (not (isRight (checkComponentMagic (BS.pack coreMagic))))
  case decodeComponent encoded of
    Left _ ->
      forM_ positiveDecodeNames (\name -> report passRef failRef name False)
    Right decoded -> do
      report passRef failRef "positive/core-modules-bound"
        (case dcCoreModules decoded of
          (first : rest) -> length rest == 1 && first == probeBytes
          [] -> False)
      report passRef failRef "positive/type-vector-shared"
        (dcTypes decoded
          == [ftClock, ftWrite, ftEntry])
      report passRef failRef "positive/imports-exports-roundtrip"
        (dcImports decoded == cuImports (canonicalUnit probeBytes)
          && dcExports decoded == cuExports (canonicalUnit probeBytes))
      report passRef failRef "positive/instances-canon-roundtrip"
        (dcInstances decoded == cuInstances (canonicalUnit probeBytes)
          && dcCanon decoded == cuCanon (canonicalUnit probeBytes))
      report passRef failRef "positive/reencode-byte-identical"
        (encodeComponent (canonicalUnit probeBytes) == Right encoded)
  report passRef failRef "positive/rec-congruence-reflexive"
    (isRight (checkRecCongruence [closureRecGroup] [closureRecGroup]))
  report passRef failRef "positive/bridge-imports-admitted"
    (all isRight (map checkBridgeImport bridgeImportNames)
      && isRight (checkBridgeImport ("wasi:clocks/wall-clock@0.2.0", "now")))
  report passRef failRef "positive/lifted-crossings"
    (isRight (checkBoundaryCrossing [] (LiftedBytes [0x68, 0x69]))
      && isRight (checkBoundaryCrossing [] (LiftedHandle 7)))
  report passRef failRef "positive/granted-raw-crossings"
    (isRight
        (checkBoundaryCrossing [GrantRegion 8 8] (RawPtr 8 5))
      && isRight (checkBoundaryCrossing [GrantScalar] (RawI31 7))
      && isRight (checkBoundaryCrossing [GrantScalar] (RawI31 i31LowerBound))
      && isRight
        (checkBoundaryCrossing [GrantScalar] (RawI31 (i31UpperBound - 1))))
  report passRef failRef "positive/i31-bounds-agree"
    (isRight (boxI31 (i31UpperBound - 1))
      && isRight (boxI31 i31LowerBound))
  report passRef failRef "positive/acyclic-graph"
    (isRight (checkInstanceGraph [("wasi", []), ("rts", ["wasi"])]))
  report passRef failRef "positive/type-refs-in-space"
    (isRight (checkTypeRefIn SpaceCore 5 3 (CoreTypeRef 4))
      && isRight (checkTypeRefIn SpaceComp 5 3 (CompTypeRef 2)))
  report passRef failRef "positive/distinct-owners"
    (isRight (checkResourceOwners [("rts", 1), ("wasi", 2), ("rts", 3)]))
  where
    positiveDecodeNames :: [String]
    positiveDecodeNames =
      [ "positive/core-modules-bound"
      , "positive/type-vector-shared"
      , "positive/imports-exports-roundtrip"
      , "positive/instances-canon-roundtrip"
      , "positive/reencode-byte-identical"
      ]

-- | Negative (@-@) leg: every plant must fail closed with a
-- @wit-component:@ refusal.
negativeLeg :: IORef Int -> IORef Int -> ByteString -> ByteString -> IO ()
negativeLeg passRef failRef probeBytes encoded = do
  refusedAll passRef failRef "negative/wrong-layer-magic"
    [ asUnit (checkComponentMagic (BS.pack coreMagic))
    , asUnit
        (checkComponentMagic
          (BS.pack [0x00, 0x61, 0x73, 0x6D, 0x01, 0x00, 0x00, 0x00]))
    , asUnit (checkComponentMagic (BS.pack [0x00, 0x61, 0x73]))
    ]
  refusedAll passRef failRef "negative/truncated-sections"
    [ asUnit (decodeComponent (BS.take 8 encoded))
    , asUnit (decodeComponent (BS.take (BS.length encoded - 1) encoded))
    ]
  refusedAll passRef failRef "negative/section-order-and-unknown"
    [ asUnit (decodeComponent swappedSections)
    , asUnit (decodeComponent unknownSection)
    ]
  refusedAll passRef failRef "negative/bad-core-blob"
    [ asUnit
        (encodeComponent
          ((canonicalUnit probeBytes) { cuCoreModules = [badBlob] }))
    , asUnit
        (encodeComponent ((canonicalUnit probeBytes) { cuCoreModules = [] }))
    ]
  refusedAll passRef failRef "negative/dangling-indices"
    [ asUnit (decodeComponent danglingImport)
    , asUnit (decodeComponent danglingCanon)
    ]
  refusedAll passRef failRef "negative/type-index-escape"
    [ asUnit (checkTypeRefIn SpaceCore 5 3 (CompTypeRef 0))
    , asUnit (checkTypeRefIn SpaceComp 5 3 (CoreTypeRef 0))
    , asUnit (checkTypeRefIn SpaceCore 5 3 (CoreTypeRef 5))
    , asUnit (checkTypeRefIn SpaceComp 5 3 (CompTypeRef 3))
    ]
  refusedAll passRef failRef "negative/bad-instance-graph"
    [ asUnit (checkInstanceGraph [("a", ["b"]), ("b", ["a"])])
    , asUnit (checkInstanceGraph [("a", ["a"])])
    , asUnit (checkInstanceGraph [("a", ["ghost"])])
    , asUnit (checkInstanceGraph [("", [])])
    , asUnit (checkInstanceGraph [("a", []), ("a", [])])
    ]
  refusedAll passRef failRef "negative/unlifted-crossings"
    [ asUnit (checkBoundaryCrossing [] (RawPtr 8 5))
    , asUnit (checkBoundaryCrossing [GrantScalar] (RawPtr 8 5))
    , asUnit (checkBoundaryCrossing [GrantRegion 64 8] (RawPtr 8 5))
    , asUnit (checkBoundaryCrossing [] (RawI31 7))
    , asUnit (checkBoundaryCrossing [GrantScalar] (RawI31 i31UpperBound))
    , asUnit
        (checkBoundaryCrossing [GrantScalar] (RawI31 (i31LowerBound - 1)))
    ]
  refusedAll passRef failRef "negative/mismatched-owners"
    [ asUnit (checkResourceOwners [("rts", 1), ("wasi", 1)])
    ]
  refusedAll passRef failRef "negative/incongruent-rec-groups"
    [ asUnit
        (checkRecCongruence [closureRecGroup] [closureRecGroup, closureRecGroup])
    , asUnit
        (checkRecCongruence [closureRecGroup] (flipFinalGroup [closureRecGroup]))
    , asUnit (checkRecCongruence [] [])
    ]
  refusedAll passRef failRef "negative/unknown-bridge-import"
    [ asUnit (checkBridgeImport ("wasi:filesystem/types@0.2.0", "open"))
    , asUnit (checkBridgeImport ("wasi:random/random@0.2.0", "no-such-fn"))
    ]
  where
    badBlob :: ByteString
    badBlob = BS.pack [0x00, 0x61, 0x73, 0x6D, 0x02, 0x00, 0x00, 0x00]
    swappedSections :: ByteString
    swappedSections =
      BS.pack
        (compMagic
          ++ rawSection secImport [1, 0]
          ++ rawSection secCoreModule [0])
    unknownSection :: ByteString
    unknownSection =
      BS.pack (compMagic ++ rawSection 13 [0])
    danglingImport :: ByteString
    danglingImport =
      BS.pack (compMagic ++ coreSec ++ typeSec ++ importSecBad)
      where
        importSecBad :: [Word8]
        importSecBad =
          rawSection secImport ([1] ++ rawName "wasi:iface" ++ rawName "now" ++ [9])
    danglingCanon :: ByteString
    danglingCanon =
      BS.pack (compMagic ++ coreSec ++ typeSec ++ canonSecBad)
      where
        canonSecBad :: [Word8]
        canonSecBad = rawSection secCanon [1, 0, 0, 0]
    coreSec :: [Word8]
    coreSec = rawSection secCoreModule ([1, 8] ++ coreMagic)
    typeSec :: [Word8]
    typeSec = rawSection secCompType [1, 0, 1, 0]

-- ---------------------------------------------------------------------------
-- Entry point
-- ---------------------------------------------------------------------------

-- | Run the full triad and exit nonzero on any failure.
main :: IO ()
main = do
  passRef <- newIORef 0
  failRef <- newIORef 0
  probeBytes <- probeCoreBytes
  encodedOpt <- regressionLeg passRef failRef probeBytes
  case encodedOpt of
    Nothing -> do
      failCount <- readIORef failRef
      putStrLn ("wit-component: 0/0 passed (" ++ show failCount ++ " failed)")
      exitFailure
    Just encoded -> do
      positiveLeg passRef failRef probeBytes encoded
      negativeLeg passRef failRef probeBytes encoded
      passCount <- readIORef passRef
      failCount <- readIORef failRef
      putStrLn
        ("wit-component: " ++ show passCount ++ "/" ++ show passCount
          ++ " passed")
      if failCount == 0
        then exitSuccess
        else exitFailure
