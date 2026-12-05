-- SPDX-License-Identifier: Apache-2.0
-- | Batch 34 Slot 5A (Class M): end-to-end parity bridge for the
-- exception, heap, and WASI legs of the canonical e2e slice.
--
-- The compiled MSTG programs ('WasmGcPipeline') cover arithmetic,
-- allocation, and tail calls; this module pins the three remaining
-- legs that travel with every linked binary, all as pure descriptor
-- checks over the existing slices (no live runtimes and no
-- hand-coded benchmark kernels, INV-TEST-004 scope discipline):
--
-- * exception tags: the canonical two-tag table (tag 0 synchronous
--   Haskell exceptions, tag 1 asynchronous ones, per the RTS
--   convention 'WasmGcExnDispatch' documents) is encoded with
--   'encodeTagSection' and decoded back with 'decodeTagSection';
--   the matching 'TryTable' (a @catch 0@ plus a @catch_all@ arm) is
--   admitted by 'checkTryTable', and 'encodeThrow' round-trips
--   through 'decodeThrowAt';
-- * heap parity: 'checkE2eHeapProbe' re-emits the canonical
--   'probeHeapModule' (algebraic @ConStruct@ allocation with
--   @br_on_cast@ dispatch, @i31ref@ arithmetic, @return_call@ tail
--   loops, mutable-slot blackholing) through 'emitProbeBytes', so
--   the e2e slice observes the same emission the heap slice pins;
-- * WASI canonical ABI: @utf8@ strings lift and lower across a flat
--   @(ptr, len)@ pair, @result<T, E>@ frames round-trip, one
--   allowlisted host import resolves to its capability, and one
--   borrowed resource handle is released with no leak.
--
-- Every refusal propagated from a descriptor slice keeps that
-- slice's prefix; mismatches detected here carry @e2e-bridge:@.
module WasmGcE2eBridge
  ( e2eExnTags
  , e2eTagSectionBytes
  , checkE2eTagSection
  , e2eTryTable
  , checkE2eTryTable
  , e2eThrowBytes
  , checkE2eThrowRoundTrip
  , checkE2eHeapProbe
  , checkE2eWasiStrings
  , checkE2eWasiResult
  , checkE2eWasiHostCaps
  , checkE2eHeapProbeB3
  ) where

import Data.Word (Word8, Word32)

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)

import WasmGcExnDispatch
  ( CatchClause (..)
  , ExnTag (..)
  , TryResult (..)
  , TryTable (..)
  , checkTryTable
  , decodeTagSection
  , decodeThrowAt
  , encodeTagSection
  , encodeThrow
  )
import WasmGcAst (WasmModule (..), WasmModuleSummary (..))
import WasmGcBinaryWriter (writeWasmBuilderB3)
import WasmGcHeapLowering
  ( checkClosureShapes
  , checkRecContractive
  , checkReturnCallTypesB3
  , checkTailPositions
  , emitProbeBytes
  , probeHeapModule
  )
import WasmGcVerifier (verifyWasmGcBytes, verifyWasmModule)
import WasmGcWasiHostBridge
  ( CabiPrim (..)
  , CabiResult (..)
  , CabiScalar (..)
  , ResourceCap (..)
  , borrowResource
  , checkHostImport
  , checkNoLeak
  , decodeCabiResultAt
  , decodeFlatPair
  , defaultHostCaps
  , dropResource
  , emptyHostState
  , encodeCabiResult
  , encodeFlatPair
  , liftListU8
  , liftUtf8
  , lowerUtf8
  )

-- ---------------------------------------------------------------------------
-- Error prefix
-- ---------------------------------------------------------------------------

-- | Attach the @e2e-bridge:@ prefix to any bridge mismatch.
e2eBridgeErr :: String -> Either String a
e2eBridgeErr msg = Left ("e2e-bridge: " ++ msg)

-- ---------------------------------------------------------------------------
-- Exception-tag leg
-- ---------------------------------------------------------------------------

-- | The canonical two-tag table: tag 0 wraps synchronous Haskell
-- exceptions and tag 1 wraps asynchronous ones.  Both point at
-- function type index 0; the owning module must supply at least one
-- function type.
e2eExnTags :: [ExnTag]
e2eExnTags = [ExnTag 0, ExnTag 1]

-- | The encoded @tag@ section (id 13) for the canonical table.
e2eTagSectionBytes :: ByteString
e2eTagSectionBytes = encodeTagSection e2eExnTags

-- | Decode the canonical tag section against the ambient type count
-- and require the exact two-tag table back.
checkE2eTagSection :: Word32 -> Either String [ExnTag]
checkE2eTagSection typeCount =
  case decodeTagSection typeCount e2eTagSectionBytes of
    Right tags
      | tags == e2eExnTags -> Right tags
      | otherwise -> e2eBridgeErr "tag table round-trip mismatch"
    Left err -> Left err

-- | The canonical protected region: no result value, @catch 0@
-- into label 0, @catch_all@ into label 1.
e2eTryTable :: TryTable
e2eTryTable = TryTable TryNoResult [CatchTag 0 0, CatchAll 1]

-- | Admit the canonical 'TryTable' against the ambient type count:
-- two tags in the table, two labels in scope.
checkE2eTryTable :: Word32 -> Either String ()
checkE2eTryTable typeCount =
  case checkTryTable typeCount 2 2 e2eTryTable of
    Right () -> Right ()
    Left err -> Left err

-- | The encoded @throw 0@ instruction.
e2eThrowBytes :: [Word8]
e2eThrowBytes = encodeThrow 0

-- | Round-trip @throw 0@ through the tag-count-bounded decoder.
checkE2eThrowRoundTrip :: Either String Word32
checkE2eThrowRoundTrip =
  case decodeThrowAt 2 (BS.pack e2eThrowBytes) 0 of
    Right (tagIdx, _) | tagIdx == 0 -> Right tagIdx
    Right (tagIdx, _) ->
      e2eBridgeErr ("throw round-trip mismatch: " ++ show tagIdx)
    Left err -> Left err

-- ---------------------------------------------------------------------------
-- Heap-parity leg
-- ---------------------------------------------------------------------------

-- | Re-emit the canonical heap probe (ConStruct allocation with
-- @br_on_cast@ dispatch, @i31ref@ arithmetic, @return_call@ loops,
-- mutable-slot update) through the heap slice's own gate, so the e2e
-- slice observes byte-identical descriptor parity with the heap
-- slice.
checkE2eHeapProbe :: Either String (ByteString, WasmModuleSummary)
checkE2eHeapProbe =
  case emitProbeBytes probeHeapModule of
    Right pair -> Right pair
    Left err -> Left err

-- Note [B3 WasmGC Emit Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'checkE2eHeapProbe' re-emits the canonical probe through the
-- reference gates and the reference writer. 'checkE2eHeapProbeB3'
-- runs the same descriptor gates but resolves tail-call types
-- through the single-pass 'checkReturnCallTypesB3' table and
-- serializes through the fused 'writeWasmBuilderB3' Builder
-- driver: identical bytes, identical refusals, one fused pass.

-- | Re-emit the canonical heap probe through the B3 gates and
-- the fused Builder writer: identical bytes and refusals to
-- 'checkE2eHeapProbe' (See Note [B3 WasmGC Emit Perf]).
checkE2eHeapProbeB3 :: Either String (ByteString, WasmModuleSummary)
checkE2eHeapProbeB3 = do
  checkRecContractive (wmTypes probeHeapModule)
  checkClosureShapes (wmTypes probeHeapModule)
  checkReturnCallTypesB3 probeHeapModule
  checkTailPositions probeHeapModule
  case verifyWasmModule probeHeapModule of
    Left err -> Left err
    Right _ -> Right ()
  bytes <- writeWasmBuilderB3 probeHeapModule
  summary <-
    case verifyWasmGcBytes bytes of
      Left err -> Left err
      Right summary -> Right summary
  if BS.null bytes
    then e2eBridgeErr "empty emission"
    else Right (bytes, summary)

-- ---------------------------------------------------------------------------
-- WASI canonical-ABI leg
-- ---------------------------------------------------------------------------

-- | The canonical greeting carried across the bridge in the string
-- round-trip.
e2eGreeting :: String
e2eGreeting = "hello, wasi!"

-- | Lower the greeting to bytes, lift it back out of a flat memory
-- image at @(ptr, len) = (0, len)@, and require the exact string
-- back; the byte vector additionally round-trips as @list<u8>@ and
-- the flat pair round-trips through its little-endian codec.
checkE2eWasiStrings :: Either String ()
checkE2eWasiStrings = do
  lowered <- case lowerUtf8 e2eGreeting of
    Right bytes -> Right bytes
    Left err -> Left err
  let mem = BS.pack lowered
      len = fromIntegral (length lowered) :: Word32
  lifted <- case liftUtf8 mem 0 len of
    Right text -> Right text
    Left err -> Left err
  if lifted /= e2eGreeting
    then e2eBridgeErr "utf8 round-trip mismatch"
    else Right ()
  listed <- case liftListU8 mem 0 len of
    Right bytes -> Right bytes
    Left err -> Left err
  if listed /= lowered
    then e2eBridgeErr "list<u8> round-trip mismatch"
    else Right ()
  let pair = encodeFlatPair 0 len
  case decodeFlatPair (BS.pack pair) 0 of
    Right ((ptr, gotLen), _) | ptr == 0 && gotLen == len -> Right ()
    Right _ -> e2eBridgeErr "flat pair round-trip mismatch"
    Left err -> Left err

-- | Round-trip @ok@ and @error@ result frames carrying 32-bit
-- payloads.
checkE2eWasiResult :: Either String ()
checkE2eWasiResult = do
  checkFrame (CabiOk (Scalar32 42))
  checkFrame (CabiErr (Scalar32 7))
  where
    checkFrame :: CabiResult -> Either String ()
    checkFrame want =
      case decodeCabiResultAt PrimU32 PrimU32 (BS.pack (encodeCabiResult want)) 0 of
        Right (got, _) | got == want -> Right ()
        Right _ -> e2eBridgeErr "result frame round-trip mismatch"
        Left err -> Left err

-- | Resolve one allowlisted host import, borrow and release its
-- capability handle, and require no live handle to remain.
checkE2eWasiHostCaps :: Either String ()
checkE2eWasiHostCaps = do
  cap <- case checkHostImport defaultHostCaps "wasi:cli/stdout@0.2.0" "get-stdout" of
    Right granted -> Right granted
    Left err -> Left err
  if cap /= CapStdio
    then e2eBridgeErr "stdout import resolved to the wrong capability"
    else Right ()
  (stateA, handle) <- case borrowResource defaultHostCaps emptyHostState CapStdio of
    Right pair -> Right pair
    Left err -> Left err
  stateB <- case dropResource stateA handle of
    Right released -> Right released
    Left err -> Left err
  case checkNoLeak stateB 0 of
    Right () -> Right ()
    Left err -> Left err
