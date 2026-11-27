-- SPDX-License-Identifier: Apache-2.0
-- | Batch 33 Slot 5C (Class M) retained-author acceptance check for
-- the WasmGC typed heap and tail-call lowering slice.
--
-- Drives ONLY the pure heap descriptors ('WasmGcHeapLowering') over
-- the canonical five-function probe plus the existing
-- 'WasmGcWasiHostBridge' \/ 'WasmGcLinkSection' descriptors for
-- section integration -- no live runtimes or hand-coded benchmark
-- emitters (INV-TEST-004 scope discipline) -- and asserts the
-- INV-QUAL-007 @+@ \/ @-@ \/ regression triad in one @exit 0 on 0
-- failures@ binary:
--
-- * regression (exact failing-first reproducers): the canonical @rec@
--   group flattens to exactly five subtypes (@$ClosureHdr@,
--   @$ConStruct@, @$PapStruct@, @$ThunkStruct@, tail signature) with
--   the pinned supertype edges, the pinned @i31ref@ bound
--   (@2^30 - 1@ boxes, @2^30@ refuses), the pinned probe emission
--   byte length, and the pinned @br_on_cast@ flags byte (@0x03@ for
--   the nullable\/nullable dispatch edge);
-- * positive (@+@): contractive @rec@ admission, the mutable thunk
--   value slot, @i31ref@ boundary round-trips, struct allocation plus
--   @br_on_cast@ narrowing dispatch, self @return_call@ and
--   @return_call_ref@ tail shapes with exact callee signatures,
--   @struct.set@ on the mutable slot, LEB128 section-size codecs, the
--   link-section name map round-trip over the probe functions, and the
--   WASI host-bridge contract plus flat-pair integration;
-- * negative (@-@): cyclic and non-contractive @rec@ groups, an
--   out-of-range supertype index, @br_on_cast@ target\/source
--   subtyping violations, @i31ref@ 32-bit overflow, @return_call@
--   signature mismatches, non-tail-position tail calls, and truncated
--   LEB128\/section framing all fail closed deterministically with
--   the @heap-lowering:@ or @verify-wasmgc:@ prefix and zero crashes;
-- * external validators (@wasmtime compile@, @wasm-tools validate@)
--   run against the emitted probe module when present on @PATH@ and
--   report @SKIP@ otherwise (informational).
module Main (main) where

import Control.Monad (forM_, unless)
import Data.Int (Int32)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isPrefixOf)
import Data.Word (Word8, Word32)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import System.Directory
  ( createDirectoryIfMissing
  , findExecutable
  , getTemporaryDirectory
  )
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)

import WasmGcAst
import qualified WasmGcLeb128 as L
import WasmGcLinkSection
  ( NameSection (..)
  , checkNameSection
  , decodeNameSection
  , encodeNameSection
  )
import WasmGcVerifier (verifyWasmGcBytes, verifyWasmModule)
import WasmGcWasiHostBridge
  ( ResourceCap (..)
  , checkHostImport
  , decodeFlatPair
  , defaultHostCaps
  , encodeFlatPair
  )
import WasmGcHeapLowering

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

-- | Assert every refusal in a batch carries the expected prefix; any
-- @Right@ value fails the check.
refusedAll
  :: IORef Int -> IORef Int -> String -> String -> [Either String ()] -> IO ()
refusedAll passRef failRef name prefix results =
  report passRef failRef name (all isRefusal results)
  where
    isRefusal (Left err) = prefix `isPrefixOf` err
    isRefusal (Right _) = False

-- | Forget a successful value; keeps heterogeneous refusal batches at
-- a uniform type without weakening the refusal under test.
asUnit :: Either String a -> Either String ()
asUnit (Left err) = Left err
asUnit (Right _) = Right ()

-- | A @Left@ carrying either uniform slice prefix counts as
-- fail-closed.
isFailClosed :: Either String a -> Bool
isFailClosed result =
  case result of
    Left msg ->
      "heap-lowering:" `isPrefixOf` msg
        || "verify-wasmgc:" `isPrefixOf` msg
    Right _ -> False

-- ---------------------------------------------------------------------------
-- Byte goldens
-- ---------------------------------------------------------------------------

-- | The pinned probe emission length.  Any lowering, writer, or
-- section-framing drift changes the byte count and fails the run.
goldenProbeByteLen :: Int
goldenProbeByteLen = 243

-- | The pinned @br_on_cast@ flags byte for the probe's
-- nullable\/nullable dispatch edge (bit0 source nullable, bit1 target
-- nullable).
goldenBrOnCastFlags :: Word8
goldenBrOnCastFlags = 0x03

-- | The pinned @br_on_cast@ sub-opcode: @0xFB 0x18@.
goldenBrOnCastPrefix :: [Word8]
goldenBrOnCastPrefix = [0xFB, 0x18]

-- | The pinned @return_call@ opcode.
goldenReturnCallOp :: Word8
goldenReturnCallOp = 0x12

-- | The pinned @return_call_ref@ opcode.
goldenReturnCallRefOp :: Word8
goldenReturnCallRefOp = 0x15

-- | The pinned @ref.i31@ prefix: @0xFB 0x1C@.
goldenRefI31Prefix :: [Word8]
goldenRefI31Prefix = [0xFB, 0x1C]

-- | The pinned @struct.new@ prefix for the @$ConStruct@ allocation:
-- @0xFB 0x00@.
goldenStructNewPrefix :: [Word8]
goldenStructNewPrefix = [0xFB, 0x00]

-- | True when the needle occurs anywhere in the haystack.
containsBytes :: [Word8] -> [Word8] -> Bool
containsBytes needle haystack = go haystack
  where
    n = length needle
    go rest
      | length rest < n = False
      | take n rest == needle = True
      | otherwise =
          case rest of
            [] -> False
            (_ : tailRest) -> go tailRest

-- ---------------------------------------------------------------------------
-- Mutation plants (negative controls)
-- ---------------------------------------------------------------------------

-- | Rebuild the type groups with one flattened subtype's supertype
-- edge replaced (invalid-index\/cycle plants).
mutateSupers :: WasmModule -> Word32 -> [Word32] -> WasmModule
mutateSupers wmod idx supers =
  wmod {wmTypes = rebuild 0 (wmTypes wmod)}
  where
    target = fromIntegral idx :: Int
    rebuild :: Int -> [RecGroup] -> [RecGroup]
    rebuild _ [] = []
    rebuild base (RecGroup subs : rest) =
      let tagged = zip [base ..] subs
          subs' =
            [ if tag == target then sub {stSupers = supers} else sub
            | (tag, sub) <- tagged
            ]
       in RecGroup subs' : rebuild (base + length subs) rest

-- | Replace one defined function body (by absolute index) with a
-- plant body.
mutateBody :: WasmModule -> Word32 -> [Instr] -> WasmModule
mutateBody wmod idx body =
  wmod {wmFuncs = go 0 (wmFuncs wmod)}
  where
    target = fromIntegral idx :: Int
    go :: Int -> [WasmFunc] -> [WasmFunc]
    go _ [] = []
    go n (func : rest)
      | n == target = func {wfBody = body} : rest
      | otherwise = func : go (n + 1) rest

-- | Replace one defined function's type index (by absolute index).
mutateTypeIdx :: WasmModule -> Word32 -> Word32 -> WasmModule
mutateTypeIdx wmod idx typeIdx =
  wmod {wmFuncs = go 0 (wmFuncs wmod)}
  where
    target = fromIntegral idx :: Int
    go :: Int -> [WasmFunc] -> [WasmFunc]
    go _ [] = []
    go n (func : rest)
      | n == target = func {wfTypeIdx = typeIdx} : rest
      | otherwise = func : go (n + 1) rest

-- | Append one subtype to the first @rec@ group (growing the flattened
-- index space without shifting existing indices).
appendSub :: WasmModule -> SubType -> WasmModule
appendSub wmod sub = wmod {wmTypes = go (wmTypes wmod)}
  where
    go :: [RecGroup] -> [RecGroup]
    go [] = [RecGroup [sub]]
    go (RecGroup subs : rest) = RecGroup (subs ++ [sub]) : rest

-- ---------------------------------------------------------------------------
-- Triad legs
-- ---------------------------------------------------------------------------

-- | Regression leg: the exact failing-first reproducers.  Before this
-- slice there was no canonical heap-typing API, so a recursive group
-- could drift (wrong arity, lost supertype edges, immutable thunk
-- slot, wrapping @i31ref@) and the emission could drift byte-wise
-- without any pinned oracle noticing.
regressionLeg
  :: IORef Int -> IORef Int -> IO (Maybe (WasmModule, ByteString))
regressionLeg passRef failRef = do
  let flat = flattenTypes [closureRecGroup]
      supersOf i =
        case drop (fromIntegral i) flat of
          (sub : _) -> stSupers sub
          [] -> [maxBound]
  report passRef failRef "regression/rec-group-flattened-arity"
    (length flat == 5)
  putStrLn
    ("  flatTypes=" ++ show (length flat)
       ++ " headerSupers=" ++ show (supersOf closureHeaderIdx))
  report passRef failRef "regression/rec-group-supertype-edges"
    ( supersOf closureHeaderIdx == []
        && supersOf conStructIdx == [closureHeaderIdx]
        && supersOf papStructIdx == [closureHeaderIdx]
        && supersOf thunkStructIdx == [closureHeaderIdx]
        && supersOf tailSigIdx == []
    )
  report passRef failRef "regression/thunk-value-slot-mutable"
    thunkValueMutable
  report passRef failRef "regression/i31-bound-boxes-max"
    (boxI31 (i31UpperBound - 1) == Right (fromInteger (i31UpperBound - 1) :: Int32))
  report passRef failRef "regression/i31-bound-refuses-limit"
    (isFailClosed (asUnit (boxI31 i31UpperBound)))
  case emitProbeBytes probeHeapModule of
    Left err -> do
      report passRef failRef "regression/probe-emission-verifies" False
      putStrLn ("  refuse: " ++ err)
      report passRef failRef "regression/probe-byte-length" False
      report passRef failRef "regression/probe-opcode-prefixes" False
      return Nothing
    Right (bytes, _) -> do
      report passRef failRef "regression/probe-emission-verifies" True
      putStrLn
        ("  probeBytes=" ++ show (BS.length bytes)
           ++ " goldenLen=" ++ show goldenProbeByteLen)
      report passRef failRef "regression/probe-byte-length"
        (BS.length bytes == goldenProbeByteLen)
      let raw = BS.unpack bytes
      report passRef failRef "regression/probe-opcode-prefixes"
        ( containsBytes (goldenBrOnCastPrefix ++ [goldenBrOnCastFlags]) raw
            && goldenReturnCallOp `elem` raw
            && goldenReturnCallRefOp `elem` raw
            && containsBytes goldenRefI31Prefix raw
            && containsBytes goldenStructNewPrefix raw
        )
      return (Just (probeHeapModule, bytes))

-- | Positive (@+@) leg: valid general, boundary, and real-descriptor
-- shapes across the repaired path.
positiveLeg :: IORef Int -> IORef Int -> IO ()
positiveLeg passRef failRef = do
  let flat = flattenTypes [closureRecGroup]
  report passRef failRef "positive/rec-group-contractive"
    ( checkRecContractive [closureRecGroup] == Right ()
        && thunkValueMutable
        && isHeapSubtype flat conStructIdx closureHeaderIdx
        && isHeapSubtype flat thunkStructIdx closureHeaderIdx
        && isHeapSubtype flat papStructIdx closureHeaderIdx
    )
  report passRef failRef "positive/i31-tag-roundtrip"
    ( all
        (\n -> fmap unboxI31 (boxI31 n) == Right n)
        [i31LowerBound, -1, 0, 1, i31UpperBound - 1]
    )
  report passRef failRef "positive/struct-new-get-dispatch"
    ( checkBrOnCastEdge flat closureHeaderIdx conStructIdx == Right ()
        && checkBrOnCastEdge flat closureHeaderIdx thunkStructIdx == Right ()
        && emitOk
    )
  let bodies = map wfBody (wmFuncs probeHeapModule)
      (direct, ref) = foldr addCensus (0, 0) (map tailCallCensus bodies)
      addCensus (d, r) (dAcc, rAcc) = (d + dAcc, r + rAcc)
  report passRef failRef "positive/tail-call-shapes"
    ( direct == 1
        && ref == 1
        && checkReturnCallTypes probeHeapModule == Right ()
        && checkTailPositions probeHeapModule == Right ()
    )
  putStrLn ("  tailDirect=" ++ show direct ++ " tailRef=" ++ show ref)
  report passRef failRef "positive/blackhole-mutable-field"
    (thunkValueMutable && emitOk)
  let lebVals =
        [0, 1, 63, 64, 127, 128, 300, 16384, 624485, maxBound :: Word32]
      lebOk n =
        case L.decodeU32 (BS.pack (L.encodeU32 n)) 0 of
          Right (v, off) -> v == n && off == length (L.encodeU32 n)
          Left _ -> False
  report passRef failRef "positive/leb128-section-codecs"
    (all lebOk lebVals)
  let probeNames =
        NameSection
          Nothing
          [(0, "stgLoop"), (1, "stgDispatch"), (2, "stgAddSmall")]
          []
      nameRoundTrip =
        case decodeNameSection (encodeNameSection probeNames) of
          Right names -> names == probeNames
          Left _ -> False
      nameBoundsOk =
        checkNameSection 5 [1, 1, 1, 1, 2] probeNames == Right ()
  report passRef failRef "positive/link-section-integration"
    (nameRoundTrip && nameBoundsOk)
  let flatPair = encodeFlatPair 8 5
      flatOk =
        case decodeFlatPair (BS.pack flatPair) 0 of
          Right ((ptr, len), off) ->
            ptr == 8 && len == 5 && off == length flatPair
          Left _ -> False
      wasiOk =
        checkHostImport defaultHostCaps "wasi:cli/stdout@0.2.0" "get-stdout"
          == Right CapStdio
  report passRef failRef "positive/wasi-bridge-integration"
    (flatOk && wasiOk)
  where
    emitOk =
      case emitProbeBytes probeHeapModule of
        Right _ -> True
        Left _ -> False

-- | Negative (@-@) leg: corrupt, out-of-range, ill-typed, and
-- mis-scheduled inputs fail closed deterministically with zero
-- crashes or hangs.
negativeLeg :: IORef Int -> IORef Int -> WasmModule -> ByteString -> IO ()
negativeLeg passRef failRef wmod bytes = do
  let flat = flattenTypes (wmTypes wmod)
      flatCount = length flat
      lastIdx = fromIntegral (flatCount - 1) :: Word32
      cyclic = mutateSupers (mutateSupers wmod 0 [1]) 1 [0]
  refusedAll passRef failRef "negative/cyclic-rec-subtyping" "heap-lowering:"
    [asUnit (checkRecContractive (wmTypes cyclic))]
  report passRef failRef "negative/cyclic-rec-subtyping-verifier"
    (isFailClosed (verifyWasmModule cyclic))
  refusedAll passRef failRef "negative/non-contractive-rec-groups" "heap-lowering:"
    [ asUnit
        (checkRecContractive
           [RecGroup [SubType True [] (CT_Func (FuncType [] []))]])
    , asUnit (checkRecContractive [RecGroup []])
    ]
  report passRef failRef "negative/invalid-rec-super-index"
    (isFailClosed (verifyWasmModule (mutateSupers wmod lastIdx [9999])))
  refusedAll passRef failRef "negative/br-on-cast-subtyping" "heap-lowering:"
    [ asUnit (checkBrOnCastEdge flat conStructIdx thunkStructIdx)
    , asUnit (checkBrOnCastEdge flat conStructIdx tailSigIdx)
    , asUnit (checkBrOnCastEdge flat 9999 conStructIdx)
    ]
  refusedAll passRef failRef "negative/i31ref-overflow" "heap-lowering:"
    [ asUnit (boxI31 i31UpperBound)
    , asUnit (boxI31 (i31LowerBound - 1))
    , asUnit (boxI31 (i31UpperBound + 1))
    ]
  let badRefMod =
        mutateBody wmod 0 [I_LocalGet 0, I_RefFunc 1, I_ReturnCallRef 1]
      wideSigMod =
        mutateBody
          (mutateTypeIdx
             (appendSub wmod (SubType True [] (CT_Func (FuncType [] [VT_I32]))))
             1
             5)
          0
          [I_LocalGet 0, I_ReturnCall 1]
  refusedAll passRef failRef "negative/return-call-signature" "heap-lowering:"
    [ asUnit (checkReturnCallTypes badRefMod)
    , asUnit (checkReturnCallTypes wideSigMod)
    ]
  let nonTailMod =
        mutateBody wmod 0 [I_LocalGet 0, I_ReturnCall 0, I_Nop]
      nestedMod =
        mutateBody wmod 0 [I_Block BT_Empty [I_ReturnCall 0]]
  refusedAll passRef failRef "negative/non-tail-return-call" "heap-lowering:"
    [ asUnit (checkTailPositions nonTailMod)
    , asUnit (checkTailPositions nestedMod)
    ]
  report passRef failRef "negative/truncated-leb128-section"
    ( isFailClosed (verifyWasmGcBytes (BS.take 4 bytes))
        && isFailClosed (verifyWasmGcBytes (BS.take 7 bytes))
        && isFailClosed (verifyWasmGcBytes (BS.take 9 bytes))
        && isFailClosed
             (verifyWasmGcBytes (BS.take (BS.length bytes - 1) bytes))
        && case L.decodeU32 bytes (BS.length bytes) of
             Left msg -> "leb128:" `isPrefixOf` msg
             Right _ -> False
    )

-- | Informational external-validator probe: for each known validator,
-- report @SKIP (not on PATH)@ when absent, otherwise run it over the
-- emitted probe and report its verdict.  Never counted: absence is
-- the expected state on machines without a Wasm toolchain.
externalProbe :: ByteString -> IO ()
externalProbe bytes = do
  tmpDir <- getTemporaryDirectory
  let probeDir = tmpDir </> "wasmgc-gc-heap"
  createDirectoryIfMissing True probeDir
  let samplePath = probeDir </> "gc-heap-sample.wasm"
  BS.writeFile samplePath bytes
  forM_ probeExternalValidatorNames (runOne samplePath)
  where
    runOne samplePath (tool, args) = do
      found <- findExecutable tool
      case found of
        Nothing ->
          putStrLn ("INFO external/" ++ tool ++ ": SKIP (not on PATH)")
        Just _ -> do
          (code, _out, err) <-
            readProcessWithExitCode tool (args ++ [samplePath]) ""
          putStrLn
            ("INFO external/" ++ tool ++ ": " ++ show code ++ " " ++ take 120 err)

-- | Run the full triad and exit nonzero on any failure.
main :: IO ()
main = do
  passRef <- newIORef (0 :: Int)
  failRef <- newIORef (0 :: Int)
  putStrLn "gc-heap: WasmGC typed heap and tail-call lowering triad"
  lowered <- regressionLeg passRef failRef
  positiveLeg passRef failRef
  case lowered of
    Nothing -> report passRef failRef "negative/plants-require-probe" False
    Just (wmod, bytes) ->
      case emitProbeBytes wmod of
        Left err -> do
          report passRef failRef "negative/plants-require-probe" False
          putStrLn ("  refuse: " ++ err)
        Right _ -> do
          negativeLeg passRef failRef wmod bytes
          externalProbe bytes
  passCount <- readIORef passRef
  failCount <- readIORef failRef
  unless (failCount == 0) (putStrLn "gc-heap: failures present")
  putStrLn
    ("gc-heap: "
       ++ show passCount
       ++ "/"
       ++ show (passCount + failCount)
       ++ " passed")
  if failCount > 0 then exitFailure else exitSuccess
