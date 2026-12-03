-- SPDX-License-Identifier: Apache-2.0
-- | Batch 31 Slot 5A (Class M) retained-author acceptance check for the
-- WasmGC exception-tag and cast-dispatch encoding slice.
--
-- Drives ONLY the pure dispatch encoding ('WasmGcExnDispatch') over
-- hand-built tag\/mask\/catch\/dispatch fixtures -- no live runtimes
-- or hand-coded benchmark emitters (INV-TEST-004 scope discipline) --
-- and asserts the INV-QUAL-007 @+@ \/ @-@ \/ regression triad in one
-- @exit 0 on 0 failures@ binary:
--
-- * regression (exact failing-first goldens): the canonical two-tag
--   section (sync tag 0, async tag 1), the canonical @try_table@
--   header (@catch 0\/0@ plus @catch_all 1@), and the canonical
--   two-arm closure dispatch all encode to byte-pinned goldens; any
--   encoder drift fails the run;
-- * positive (@+@): tag round-trips, the full mask\/class delivery
--   table, @throw@\/@throw_ref@ immediates, valid cast dispatches,
--   @exnref@ codecs, probe-module assembly, and a 70-tag probe whose
--   two-byte section length still decodes back exactly
--   (See Note [Multi-byte section lengths in exn probes] in
--   'WasmGcExnDispatch');
-- * negative (@-@): truncated payloads, invalid catch-clause tags,
--   unindexed label targets, type-index mismatches, bad mask bytes,
--   bad tag attributes, and bad cast flags all fail closed with an
--   @exn-dispatch:@ refusal and zero crashes.
--
-- External validators (@wasm-tools validate@, @wasmtime compile@) run
-- against an assembled probe module (type plus tag sections) when
-- present on @PATH@ and report @SKIP@ otherwise; they are
-- informational and never counted.
module Main (main) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isPrefixOf)
import Data.Word (Word8, Word32)
import System.Directory (findExecutable, getTemporaryDirectory, removeFile)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)

import WasmGcAst (FuncType (..), HeapType (..), ValType (..))
import WasmGcExnDispatch
import qualified WasmGcLeb128 as L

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

-- | Assert every refusal in a batch carries the @exn-dispatch:@
-- prefix; any @Right@ value fails the check.
refusedAll
  :: IORef Int -> IORef Int -> String -> [Either String ()] -> IO ()
refusedAll passRef failRef name results =
  report passRef failRef name (all isRefusal results)
  where
    isRefusal (Left err) = "exn-dispatch:" `isPrefixOf` err
    isRefusal (Right _) = False

-- | Forget a successful value; keeps heterogeneous refusal batches at
-- a uniform type without weakening the refusal under test.
asUnit :: Either String a -> Either String ()
asUnit (Left err) = Left err
asUnit (Right _) = Right ()

-- ---------------------------------------------------------------------------
-- Fixtures
-- ---------------------------------------------------------------------------

-- | Ambient signatures: 0 @[] -> []@ (thrower), 1 @[i32] -> []@
-- (payload carrier), plus closure-subtype payload shapes 2-7 so the
-- dispatch fixture indices land in bounds (type count 8).
fixtureSigs :: [FuncType]
fixtureSigs =
  [ FuncType [] []
  , FuncType [VT_I32] []
  , FuncType [] []
  , FuncType [] []
  , FuncType [] []
  , FuncType [] []
  , FuncType [] []
  , FuncType [] []
  ]

-- | Ambient bounds: 8 types, 2 tags, 3 labels.
fixtureTypeCount :: Word32
fixtureTypeCount = 8

fixtureTagCount :: Word32
fixtureTagCount = 2

fixtureLabelBound :: Word32
fixtureLabelBound = 3

-- | The canonical tag list: tag 0 wraps synchronous Haskell
-- exceptions, tag 1 wraps asynchronous ones.
fixtureTags :: [ExnTag]
fixtureTags = [ExnTag 0, ExnTag 1]

-- | The canonical @try_table@ header: empty result, @catch 0 -> 0@
-- plus @catch_all 1@.
fixtureTry :: TryTable
fixtureTry = TryTable TryNoResult [CatchTag 0 0, CatchAll 1]

-- | The canonical closure dispatch: scrutinee type 3, arms to types
-- 5 (label 0) and 7 (label 1), fallthrough label 2.
fixtureDispatch :: CastDispatch
fixtureDispatch = CastDispatch 3 [CastArm 5 0, CastArm 7 1] 2

-- | Byte-pinned golden tag section for 'fixtureTags'.
goldenTagHex :: String
goldenTagHex = "0d050200000001"

-- | Byte-pinned golden @try_table@ header for 'fixtureTry'.
goldenTryHex :: String
goldenTryHex = "1f40020000000201"

-- | Byte-pinned golden dispatch bytes for 'fixtureDispatch'.
goldenDispatchHex :: String
goldenDispatchHex = "fb1800000305fb18000103070c02"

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

-- ---------------------------------------------------------------------------
-- Main triad
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  passRef <- newIORef 0
  failRef <- newIORef 0
  let step name ok = report passRef failRef name ok
      denyBatch name results = refusedAll passRef failRef name results
      goldenTag = BS.pack (fromHex goldenTagHex)
      goldenTry = BS.pack (fromHex goldenTryHex)
      goldenDispatch = BS.pack (fromHex goldenDispatchHex)

  -- Regression: byte-pinned goldens.
  step "regression/golden-tag-section"
    (encodeTagSection fixtureTags == goldenTag)
  step "regression/try-table-bytes"
    (BS.pack (encodeTryTable fixtureTry) == goldenTry)
  step "regression/cast-dispatch-bytes"
    (BS.pack (encodeCastDispatch fixtureDispatch) == goldenDispatch)

  -- Positive: tag section and dispatch bytes decode back.
  step "positive/tag-roundtrip"
    ( decodeTagSection fixtureTypeCount goldenTag == Right fixtureTags
        && BS.pack (encodeTryTable fixtureTry) == goldenTry
        && decodeTryTableAt fixtureTypeCount fixtureTagCount fixtureLabelBound goldenTry 0
          == Right (fixtureTry, BS.length goldenTry)
        && checkTryTable fixtureTypeCount fixtureTagCount fixtureLabelBound fixtureTry == Right ()
    )

  -- Positive: the full mask/class delivery table.
  step "positive/mask-delivery-table" deliveryTableOk

  -- Positive: throw immediates and the try header validate.
  step "positive/throw-try-encoding" throwTryOk

  -- Positive: the canonical dispatch validates and decodes arm by
  -- arm back to the fixture, including the fail variant shape.
  step "positive/cast-dispatch-valid" dispatchValidOk

  -- Positive: exnref and heap codecs round-trip exactly.
  step "positive/exnref-codec" exnRefCodecOk

  -- Positive: the external-validation probe module assembles with
  -- the right magic, version, and section framing.
  step "positive/probe-module-assembles" probeAssemblesOk

  -- Positive: a 70-tag probe (two-byte section length) still
  -- assembles and its tag section decodes back to the full tag list.
  step "positive/probe70-roundtrip" probe70RoundtripOk

  -- Negative: truncated payloads fail closed.
  denyBatch "negative/truncated-payload"
    (truncRefusals goldenTag goldenTry goldenDispatch)

  -- Negative: invalid catch-clause tags fail closed.
  denyBatch "negative/bad-catch-tag" badCatchTags

  -- Negative: unindexed label targets fail closed.
  denyBatch "negative/unindexed-label" badLabels

  -- Negative: type-index mismatches fail closed.
  denyBatch "negative/type-index-mismatch" badTypeIdxs

  -- Negative: bad mask bytes fail closed.
  denyBatch "negative/bad-mask-byte" badMaskBytes

  -- Negative: bad tag attributes fail closed.
  denyBatch "negative/bad-tag-attr" badTagAttrs

  -- Negative: bad cast flags and arm shapes fail closed.
  denyBatch "negative/bad-cast-flags" badCastFlags

  probeExternal

  passed <- readIORef passRef
  failed <- readIORef failRef
  putStrLn ("exn-dispatch: " ++ show passed ++ "/" ++ show (passed + failed) ++ " passed")
  if failed == 0 then exitSuccess else exitFailure

-- | The six mask/class delivery decisions from the slice contract:
-- sync always delivers; async delivers only when unmasked.
deliveryTableOk :: Bool
deliveryTableOk =
  deliveryDecision Unmasked ExnSync == DeliverNow
    && deliveryDecision MaskedInterruptible ExnSync == DeliverNow
    && deliveryDecision MaskedUninterruptible ExnSync == DeliverNow
    && deliveryDecision Unmasked ExnAsync == DeliverNow
    && deliveryDecision MaskedInterruptible ExnAsync == DeferUntilUnmask
    && deliveryDecision MaskedUninterruptible ExnAsync == DeferUntilUnmask
    && encodeMaskState Unmasked == [0x00]
    && encodeMaskState MaskedInterruptible == [0x01]
    && encodeMaskState MaskedUninterruptible == [0x02]
    && decodeMaskStateAt (BS.pack [0x00]) 0 == Right (Unmasked, 1)
    && decodeMaskStateAt (BS.pack [0x01]) 0 == Right (MaskedInterruptible, 1)
    && decodeMaskStateAt (BS.pack [0x02]) 0 == Right (MaskedUninterruptible, 1)

-- | Throw immediates round-trip; the try header re-checks clean.
throwTryOk :: Bool
throwTryOk =
  BS.pack (encodeThrow 0) == BS.pack [0x08, 0x00]
    && BS.pack (encodeThrow 1) == BS.pack [0x08, 0x01]
    && encodeThrowRef == [0x0A]
    && decodeThrowAt fixtureTagCount (BS.pack [0x08, 0x01]) 0 == Right (1, 2)
    && decodeThrowRefAt (BS.pack [0x0A]) 0 == Right 1
    && decodeTryTableAt fixtureTypeCount fixtureTagCount fixtureLabelBound (BS.pack (encodeTryTable fixtureTry)) 0
      == Right (fixtureTry, 8)
    && checkTryTable fixtureTypeCount fixtureTagCount fixtureLabelBound fixtureTry == Right ()
    && encodeTryTable (TryTable (TrySig 1) [CatchAllRef 2])
      == [0x1F, 0x01, 0x01, 0x03, 0x02]

-- | The canonical dispatch validates, decodes arm by arm back to
-- the fixture arms, and the fail-variant encoder disagrees on the
-- sub-opcode exactly.
dispatchValidOk :: Bool
dispatchValidOk =
  checkCastDispatch fixtureTypeCount fixtureLabelBound fixtureDispatch == Right ()
    && decodeDispatch fixtureTypeCount fixtureLabelBound dispatchBytes 0 2
      == Right (fixtureDispatch, BS.length dispatchBytes)
    && encodeRefTest (ExnRef True EH_Exn) == [0xFB, 0x15, 0x69]
    && encodeRefTest (ExnRef False (EH_Var 3)) == [0xFB, 0x14, 0x03]
    && decodeRefTestAt fixtureTypeCount (BS.pack [0xFB, 0x15, 0x69]) 0
      == Right (ExnRef True EH_Exn, 3)
    && encodeRefCast (ExnRef True (EH_Abs HT_Struct))
      == [0xFB, 0x17, 0x6B]
    && decodeRefCastAt fixtureTypeCount (BS.pack [0xFB, 0x17, 0x6B]) 0
      == Right (ExnRef True (EH_Abs HT_Struct), 3)
    && encodeBrOnCast 0 (ExnRef False (EH_Var 3)) (ExnRef False (EH_Var 5))
      == [0xFB, 0x18, 0x00, 0x00, 0x03, 0x05]
    && encodeBrOnCastFail 2 (ExnRef True EH_Exn) (ExnRef False (EH_Var 4))
      == [0xFB, 0x19, 0x01, 0x02, 0x69, 0x04]
  where
    dispatchBytes = BS.pack (encodeCastDispatch fixtureDispatch)

-- | Decode @n@ dispatch arms plus the trailing @br fallthrough@.
-- The fallthrough index decodes through the shared 'WasmGcLeb128'
-- unsigned codec; any truncation or overlong form fails closed.
decodeDispatch
  :: Word32 -> Word32 -> ByteString -> Int -> Int
  -> Either String (CastDispatch, Int)
decodeDispatch typeCount labelBound bs off n = do
  (scruts, arms, afterArms) <- decodeArms off n
  if afterArms >= BS.length bs
    then Left "exn-dispatch: truncated dispatch fallthrough"
    else if BS.index bs afterArms /= 0x0C
      then Left "exn-dispatch: want br fallthrough opcode 0x0C"
      else case L.decodeU32 bs (afterArms + 1) of
        Left _ -> Left "exn-dispatch: bad dispatch fallthrough"
        Right (fall, next) -> case scruts of
          [] -> Left "exn-dispatch: empty dispatch decode"
          scrut : rest
            | all (== scrut) rest && fall < labelBound ->
                Right (CastDispatch scrut arms fall, next)
            | otherwise -> Left "exn-dispatch: dispatch bounds mismatch"
  where
    decodeArms pos 0 = Right ([], [], pos)
    decodeArms pos k = do
      (scrut, arm, mid) <- decodeCastArmAt typeCount labelBound bs pos
      (scruts, arms, final) <- decodeArms mid (k - 1)
      Right (scrut : scruts, arm : arms, final)

-- | @exnref@ and heap codecs round-trip, including the nullable and
-- non-null concrete shapes and the 'heapToExn' lift.
exnRefCodecOk :: Bool
exnRefCodecOk =
  encodeExnRef (ExnRef True EH_Exn) == [0x69]
    && encodeExnRef (ExnRef False EH_Exn) == [0x64, 0x69]
    && encodeExnRef (ExnRef True EH_NoExn) == [0x74]
    && encodeExnRef (ExnRef True (EH_Var 3)) == [0x63, 0x03]
    && encodeExnRef (ExnRef False (EH_Var 3)) == [0x64, 0x03]
    && decodeExnRefAt fixtureTypeCount (BS.pack [0x69]) 0 == Right (ExnRef True EH_Exn, 1)
    && decodeExnRefAt fixtureTypeCount (BS.pack [0x64, 0x69]) 0
      == Right (ExnRef False EH_Exn, 2)
    && decodeExnRefAt fixtureTypeCount (BS.pack [0x63, 0x03]) 0
      == Right (ExnRef True (EH_Var 3), 2)
    && heapToExn (HT_Var 4) == EH_Var 4
    && heapToExn HT_Struct == EH_Abs HT_Struct
    && encodeExnVal EV_I32 == [0x7F]
    && encodeExnVal (EV_Ref (ExnRef True EH_Exn)) == [0x69]
    && decodeExnValAt fixtureTypeCount (BS.pack [0x7F]) 0 == Right (EV_I32, 1)
    && decodeExnValAt fixtureTypeCount (BS.pack [0x69]) 0
      == Right (EV_Ref (ExnRef True EH_Exn), 1)

-- | The probe module assembles: magic, version, a type section, then
-- the tag section carrying both fixture tags.
probeAssemblesOk :: Bool
probeAssemblesOk = case assembleExnProbe fixtureSigs fixtureTags of
  Right bytes ->
    BS.take 8 bytes == BS.pack [0x00, 0x61, 0x73, 0x6D, 0x01, 0x00, 0x00, 0x00]
      && BS.index bytes 8 == 0x01
      && tagSectionPresent bytes
      && case assembleExnProbe fixtureSigs [ExnTag 40] of
        Left err -> "exn-dispatch:" `isPrefixOf` err
        Right _ -> False
  Left _ -> False
  where
    tagSectionPresent bytes =
      tagSectionId `elem` BS.unpack (BS.drop 8 bytes)

-- | Seventy tags push the tag payload to @1 + 70 * 2 = 141@
-- bytes, so the section length takes its two-byte LEB form: the probe
-- module must still assemble and its tag section must decode back to
-- the full tag list (See Note [Multi-byte section lengths in exn
-- probes] in 'WasmGcExnDispatch').
probe70RoundtripOk :: Bool
probe70RoundtripOk = case assembleExnProbe manySigs manyTags of
  Left _ -> False
  Right bytes -> case splitSections bytes of
    Nothing -> False
    Just tagSec -> decodeTagSection 70 tagSec == Right manyTags
  where
    manyTags = [ExnTag (fromIntegral i) | i <- [0 .. 69 :: Int]]
    manySigs = replicate 70 (FuncType [] [])
    -- Split @magic ++ type section ++ tag section@ off an assembled
    -- probe; 'Nothing' on any framing surprise.  Total: every byte
    -- read is guarded by an explicit length check first.
    splitSections :: ByteString -> Maybe ByteString
    splitSections bytes
      | BS.length bytes < 10 = Nothing
      | BS.take 8 bytes
          /= BS.pack [0x00, 0x61, 0x73, 0x6D, 0x01, 0x00, 0x00, 0x00] =
          Nothing
      | BS.index bytes 8 /= 0x01 = Nothing
      | otherwise = case L.decodeU32 bytes 9 of
          Left _ -> Nothing
          Right (len, next) ->
            let tagSec = BS.drop (next + fromIntegral len) bytes
             in case BS.uncons tagSec of
                  Just (sid, _) | sid == tagSectionId -> Just tagSec
                  _ -> Nothing

-- | Cut points for the truncation probe: empty, 1-byte, mid-header,
-- mid-body, and all-but-last inputs.
truncCuts :: ByteString -> [Int]
truncCuts golden =
  [0, 1, 2, 3, BS.length golden `div` 2, BS.length golden - 1]

-- | Every truncation cut of the golden section, header, and dispatch
-- bytes, plus empty inputs, the wrong section id, and one trailing
-- garbage byte, is refused.
truncRefusals :: ByteString -> ByteString -> ByteString -> [Either String ()]
truncRefusals goldenTag goldenTry goldenDispatch =
  [asUnit (decodeTagSection fixtureTypeCount (BS.take cut goldenTag)) | cut <- truncCuts goldenTag]
    ++ [asUnit (decodeTagSection fixtureTypeCount BS.empty)]
    ++ [asUnit (decodeTagSection fixtureTypeCount (BS.pack [0x02, 0x01, 0x00]))]
    ++ [ asUnit (decodeTryTableAt fixtureTypeCount fixtureTagCount fixtureLabelBound (BS.take cut goldenTry) 0)
       | cut <- truncCuts goldenTry
       ]
    ++ [ asUnit (decodeCastArmAt fixtureTypeCount fixtureLabelBound (BS.take cut goldenDispatch) 0)
       -- Offset decoders accept a complete first arm, so cuts must
       -- fall inside it (bytes 0-5); anything longer decodes the arm
       -- and is covered by the exact-length dispatch round-trip.
       | cut <- [0, 1, 2, 3, 4, 5]
       ]
    ++ [ asUnit (decodeTagSection fixtureTypeCount (goldenTag `BS.append` BS.pack [0x00]))
       , asUnit (decodeBrOnCastAt fixtureTypeCount fixtureLabelBound (BS.pack [0xFB]) 0)
       , asUnit (decodeThrowAt fixtureTagCount (BS.pack [0x08]) 0)
       ]

-- | Catch clauses naming tags past the tag table, or carrying an
-- unknown kind byte, are refused.
badCatchTags :: [Either String ()]
badCatchTags =
  [ asUnit (decodeCatchClauseAt fixtureTagCount fixtureLabelBound (BS.pack [0x00, 0x02, 0x00]) 0)
  , asUnit (decodeCatchClauseAt fixtureTagCount fixtureLabelBound (BS.pack [0x01, 0x09, 0x00]) 0)
  , asUnit (decodeCatchClauseAt fixtureTagCount fixtureLabelBound (BS.pack [0x04, 0x00]) 0)
  , asUnit (decodeCatchClauseAt fixtureTagCount fixtureLabelBound (BS.pack [0xFF, 0x00]) 0)
  , asUnit (checkTryTable fixtureTypeCount fixtureTagCount fixtureLabelBound (TryTable TryNoResult [CatchTag 7 0]))
  , asUnit (checkTryTable fixtureTypeCount fixtureTagCount fixtureLabelBound (TryTable TryNoResult [CatchRef 2 0]))
  ]

-- | Labels past the label bound are refused in catches, headers,
-- and cast branches.
badLabels :: [Either String ()]
badLabels =
  [ asUnit (decodeCatchClauseAt fixtureTagCount fixtureLabelBound (BS.pack [0x00, 0x00, 0x03]) 0)
  , asUnit (decodeCatchClauseAt fixtureTagCount fixtureLabelBound (BS.pack [0x02, 0x09]) 0)
  , asUnit (decodeTryTableAt fixtureTypeCount fixtureTagCount fixtureLabelBound (BS.pack [0x1F, 0x40, 0x01, 0x02, 0x07]) 0)
  , asUnit (decodeBrOnCastAt fixtureTypeCount fixtureLabelBound (BS.pack [0xFB, 0x18, 0x00, 0x09, 0x03, 0x05]) 0)
  , asUnit (checkCastDispatch fixtureTypeCount fixtureLabelBound (CastDispatch 3 [CastArm 5 9] 2))
  , asUnit (checkCastDispatch fixtureTypeCount fixtureLabelBound (CastDispatch 3 [CastArm 5 0] 7))
  ]

-- | Type indices past the type table are refused in tags, tests,
-- casts, branches, and signature annotations.
badTypeIdxs :: [Either String ()]
badTypeIdxs =
  [ asUnit (decodeTagSection fixtureTypeCount (BS.pack [0x0D, 0x03, 0x01, 0x00, 0x2A]))
  , asUnit (decodeRefTestAt fixtureTypeCount (BS.pack [0xFB, 0x14, 0x2A]) 0)
  , asUnit (decodeRefCastAt fixtureTypeCount (BS.pack [0xFB, 0x17, 0x2A]) 0)
  , asUnit (decodeBrOnCastAt fixtureTypeCount fixtureLabelBound (BS.pack [0xFB, 0x18, 0x00, 0x00, 0x03, 0x2A]) 0)
  , asUnit (decodeTryResultAt fixtureTypeCount (BS.pack [0x2A]) 0)
  , asUnit (checkTryTable fixtureTypeCount fixtureTagCount fixtureLabelBound (TryTable (TrySig 40) []))
  , asUnit (checkCastDispatch fixtureTypeCount fixtureLabelBound (CastDispatch 40 [] 0))
  , asUnit (checkCastDispatch fixtureTypeCount fixtureLabelBound (CastDispatch 3 [CastArm 40 0] 0))
  ]

-- | Mask bytes outside @0x00@-@0x02@ and truncated mask input fail
-- closed.
badMaskBytes :: [Either String ()]
badMaskBytes =
  [ asUnit (decodeMaskStateAt (BS.pack [0x03]) 0)
  , asUnit (decodeMaskStateAt (BS.pack [0xFF]) 0)
  , asUnit (decodeMaskStateAt BS.empty 0)
  ]

-- | Non-exception tag attributes and wrong section ids fail closed.
badTagAttrs :: [Either String ()]
badTagAttrs =
  [ asUnit (decodeTagSection fixtureTypeCount (BS.pack [0x0D, 0x02, 0x01, 0x01, 0x00]))
  , asUnit (decodeTagSection fixtureTypeCount (BS.pack [0x02, 0x05, 0x02, 0x00, 0x00, 0x00, 0x01]))
  ]

-- | Flags past @0x03@, the fail variant in arm position, nullable
-- or abstract arm ends, and a wrong-prefix branch all fail closed.
badCastFlags :: [Either String ()]
badCastFlags =
  [ asUnit (decodeBrOnCastAt fixtureTypeCount fixtureLabelBound (BS.pack [0xFB, 0x18, 0x04, 0x00, 0x03, 0x05]) 0)
  , asUnit (decodeCastArmAt fixtureTypeCount fixtureLabelBound (BS.pack [0xFB, 0x19, 0x00, 0x00, 0x03, 0x05]) 0)
  , asUnit (decodeCastArmAt fixtureTypeCount fixtureLabelBound (BS.pack (encodeBrOnCast 0 (ExnRef True EH_Exn) (ExnRef False (EH_Var 5)))) 0)
  , asUnit (decodeCastArmAt fixtureTypeCount fixtureLabelBound (BS.pack (encodeBrOnCast 0 (ExnRef False (EH_Abs HT_Struct)) (ExnRef False (EH_Var 5)))) 0)
  , asUnit (decodeBrOnCastAt fixtureTypeCount fixtureLabelBound (BS.pack [0xFC, 0x18, 0x00, 0x00, 0x03, 0x05]) 0)
  ]

-- ---------------------------------------------------------------------------
-- External validators (informational only)
-- ---------------------------------------------------------------------------

-- | Run @wasm-tools validate@ and @wasmtime compile@ against the
-- probe module when present on @PATH@; report @SKIP@ otherwise.
probeExternal :: IO ()
probeExternal = case assembleExnProbe fixtureSigs fixtureTags of
  Left err -> putStrLn ("INFO external/probe-assemble: FAIL (" ++ err ++ ")")
  Right bytes -> do
    tmp <- getTemporaryDirectory
    let modPath = tmp </> "exn-dispatch-probe.wasm"
        outPath = tmp </> "exn-dispatch-probe.cwasm"
    BS.writeFile modPath bytes
    probeTool "wasm-tools" ["validate", modPath]
    probeTool "wasmtime" ["compile", modPath, "-o", outPath]
    removeFile modPath
    hasWasmtime <- findExecutable "wasmtime"
    case hasWasmtime of
      Nothing -> return ()
      Just _ -> removeFile outPath

-- | Run one external validator, reporting @PASS@\/@FAIL@\/@SKIP@ as
-- an informational @INFO@ line that never affects the triad tally.
probeTool :: String -> [String] -> IO ()
probeTool name args = do
  found <- findExecutable name
  case found of
    Nothing -> putStrLn ("INFO external/" ++ name ++ ": SKIP (not on PATH)")
    Just bin -> do
      (code, _out, _err) <- readProcessWithExitCode bin args ""
      putStrLn ("INFO external/" ++ name ++ ": " ++ show code ++ " (informational)")
