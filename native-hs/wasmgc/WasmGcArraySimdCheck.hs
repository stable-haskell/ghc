-- SPDX-License-Identifier: Apache-2.0
-- | Batch 41 Slot 5A (Class M) retained-author acceptance check for
-- the WasmGC unboxed array\/SIMD vector slice.
--
-- Drives ONLY the pure slice encoding ('WasmGcArraySimd') over
-- hand-built array\/vector fixtures -- no live runtimes or hand-coded
-- benchmark emitters (INV-TEST-004 scope discipline) -- and asserts
-- the INV-QUAL-007 @+@ \/ @-@ \/ regression triad in one @exit 0 on
-- 0 failures@ binary:
--
-- * regression (exact failing-first goldens): the canonical seven-op
--   array stream, the canonical fifteen-op vector stream, the two
--   null-dispatch branch bytes, and the probe module length;
-- * positive (@+@): stream round-trips, the element-storage codec,
--   the memmove copy model (forward, overlapping backward and
--   forward), the copy-order census, the store-value and guard
--   tables, the primop lowering table, multi-byte LEB128 sub-opcode
--   forms, and probe-module assembly;
-- * negative (@-@): out-of-range shuffle lanes, short\/long masks,
--   negative or overrunning copy bounds, @i8@\/@i64@ element width
--   mismatches, raw references into scalar linear stores, unguarded
--   dereferences, bad branch bytes, malformed @0xFD@ streams,
--   out-of-range type indices, and truncated probe sections, all
--   failing closed with an @array-simd:@ refusal and zero crashes.
--
-- External validators (@wasm-tools validate@, @wasmtime compile@) run
-- against the assembled probe module when present on @PATH@ and report
-- @SKIP@ otherwise; they are informational and never counted.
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

import WasmGcArraySimd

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

-- | Assert every refusal in a batch carries the @array-simd:@
-- prefix; any @Right@ value fails the check.
refusedAll
  :: IORef Int -> IORef Int -> String -> [Either String ()] -> IO ()
refusedAll passRef failRef name results =
  report passRef failRef name (all isRefusal results)
  where
    isRefusal (Left err) = "array-simd:" `isPrefixOf` err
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
-- Fixtures
-- ---------------------------------------------------------------------------

-- | The canonical array stream: one of each Slice 16 array
-- instruction against the two fixture array types.
fixtureArrays :: [ArrayOp]
fixtureArrays =
  [ ArrNewDefault 1
  , ArrGet 1
  , ArrGetS 1
  , ArrGetU 1
  , ArrSet 1
  , ArrLen
  , ArrCopy 1 1
  ]

-- | The canonical vector stream: @add@\/@sub@\/@mul@ and @splat@ on
-- all three lane widths, one even\/odd shuffle, and one
-- aligned @v128@ memory round-trip pair.
fixtureVecs :: [SimdVec]
fixtureVecs =
  [ VecOp VAdd W32x4
  , VecOp VSub W32x4
  , VecOp VMul W32x4
  , VecOp VAdd W64x2
  , VecOp VSub W64x2
  , VecOp VMul W64x2
  , VecOp VAdd WF64x2
  , VecOp VSub WF64x2
  , VecOp VMul WF64x2
  , VecSplat W32x4
  , VecSplat W64x2
  , VecSplat WF64x2
  , VecShuffle [0, 16, 1, 17, 2, 18, 3, 19, 4, 20, 5, 21, 6, 22, 7, 23]
  , VecLoad 2 0
  , VecStore 2 0
  ]

-- | The canonical null-dispatch branches.
fixtureBranches :: [BranchOp]
fixtureBranches = [BrOnNull 0, BrOnNonNull 3]

-- | Byte-pinned golden array stream for 'fixtureArrays'.
goldenArrayHex :: String
goldenArrayHex = "fb0701fb0b01fb0c01fb0d01fb0e01fb0ffb110101"

-- | Byte-pinned golden vector stream for 'fixtureVecs'.
goldenVecHex :: String
goldenVecHex =
  "fdae01fdb101fdb501fdce01fdd101fdd501fdf001fdf101fdf201"
    ++ "fd11fd12fd14fd0d00100111021203130414051506160717fd000200fd0b0200"

-- | Byte-pinned golden branches for 'fixtureBranches'.
goldenBranchHex :: String
goldenBranchHex = "d500d603"

-- | Byte-pinned probe module length for 'assembleArraySimdProbe'.
goldenProbeLen :: Int
goldenProbeLen = 214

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
-- Probe section splitter (Check-local framing audit)
-- ---------------------------------------------------------------------------

-- | Attach the slice prefix to a local framing refusal.
frameErr :: String -> Either String a
frameErr msg = Left ("array-simd: " ++ msg)

-- | Split the probe into its section ids, failing closed on a bad
-- magic\/version, a truncated length, a section overrun, or trailing
-- bytes.
splitProbeSections :: ByteString -> Either String [Word8]
splitProbeSections bs = do
  if BS.length bs < 8
    then frameErr "truncated probe header"
    else if BS.unpack (BS.take 4 bs) /= [0x00, 0x61, 0x73, 0x6D]
      then frameErr "bad probe magic"
      else if BS.unpack (BS.take 4 (BS.drop 4 bs)) /= [0x01, 0x00, 0x00, 0x00]
        then frameErr "bad probe version"
        else go 8
  where
    go pos
      | pos == BS.length bs = Right []
      | otherwise = do
          sid <- atProbe bs pos
          (len, afterLen) <- readProbeU32 bs (pos + 1)
          let end = afterLen + fromIntegral len
          if end > BS.length bs
            then frameErr "probe section overrun"
            else do
              rest <- go end
              Right (sid : rest)
    atProbe whole off
      | off < BS.length whole = Right (BS.index whole off)
      | otherwise = frameErr "truncated probe section"
    readProbeU32 whole off = case decodeProbeU32 whole off 0 0 of
      Nothing -> frameErr "truncated probe length"
      Just pair -> Right pair
    decodeProbeU32 :: ByteString -> Int -> Integer -> Int
      -> Maybe (Word32, Int)
    decodeProbeU32 whole off acc shift
      | off >= BS.length whole = Nothing
      | otherwise =
          let byte = BS.index whole off
              accNext = acc + fromIntegral (byte `mod` 128) * 2 ^ shift
           in if byte < 128
                then Just (fromIntegral accNext :: Word32, off + 1)
                else decodeProbeU32 whole (off + 1) accNext (shift + 7)

-- | True when the needle occurs anywhere in the haystack.
containsBytes :: [Word8] -> [Word8] -> Bool
containsBytes needle haystack = go haystack
  where
    n = length needle
    go rest
      | length rest < n = False
      | take n rest == needle = True
      | otherwise = case rest of
          [] -> False
          _ : tailRest -> go tailRest

-- ---------------------------------------------------------------------------
-- Main triad
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  passRef <- newIORef 0
  failRef <- newIORef 0
  let step name ok = report passRef failRef name ok
      denyBatch name results = refusedAll passRef failRef name results
      goldenArray = BS.pack (fromHex goldenArrayHex)
      goldenVec = BS.pack (fromHex goldenVecHex)
      goldenBranch = BS.pack (fromHex goldenBranchHex)
      probe = assembleArraySimdProbe

  -- Regression: byte-pinned goldens.
  step "regression/golden-array-bytes"
    (BS.pack (concatMap encodeArrayOp fixtureArrays) == goldenArray)
  step "regression/golden-vec-bytes"
    (BS.pack (concatMap encodeVec fixtureVecs) == goldenVec)
  step "regression/golden-branch-bytes"
    (BS.pack (concatMap encodeBranch fixtureBranches) == goldenBranch)
  let probeLen = BS.length probe
  putStrLn
    ("  probeLen=" ++ show probeLen
      ++ " goldenLen=" ++ show goldenProbeLen)
  step "regression/probe-length" (probeLen == goldenProbeLen)

  -- Positive: streams decode back and re-check clean.
  step "positive/array-roundtrip"
    ( decodeArrayOpAll goldenArray == Right fixtureArrays
        && all (isRight . checkArrayOp 2) fixtureArrays
    )
  step "positive/vec-roundtrip"
    ( decodeVecAll goldenVec == Right fixtureVecs
        && all (isRight . checkVec) fixtureVecs
    )
  step "positive/branch-roundtrip"
    ( decodeBranchAt goldenBranch 0 == Right (BrOnNull 0, 2)
        && decodeBranchAt goldenBranch 2 == Right (BrOnNonNull 3, 4)
    )
  step "positive/elem-storage-roundtrip"
    ( arrayElemBytes ArrW8 == [0x78]
        && arrayElemBytes ArrW64 == [0x7E]
        && arrayElemBytes (ArrRef 5) == [0x63, 0x05]
        && arrayElemOfBytes (BS.pack [0x78]) 0 == Right (ArrW8, 1)
        && arrayElemOfBytes (BS.pack [0x7E]) 0 == Right (ArrW64, 1)
        && arrayElemOfBytes (BS.pack [0x63, 0x05]) 0
          == Right (ArrRef 5, 2)
    )

  -- Positive: the memmove copy model.
  step "positive/copy-model-forward"
    ( simArrayCopy [0, 1, 2, 3, 4, 5, 6, 7]
        (CopySpec True 8 8 0 4 4)
        == Right [0, 1, 2, 3, 0, 1, 2, 3]
    )
  step "positive/copy-model-backward-overlap"
    ( simArrayCopy [10, 20, 30, 40, 0, 0]
        (CopySpec True 6 6 0 2 4)
        == Right [10, 20, 10, 20, 30, 40]
    )
  step "positive/copy-model-forward-overlap"
    ( simArrayCopy [10, 20, 30, 40, 50, 60]
        (CopySpec True 6 6 2 0 4)
        == Right [30, 40, 50, 60, 50, 60]
    )
  step "positive/copy-order-census"
    ( checkArrayCopyBounds (CopySpec True 8 8 0 2 4) == Right CopyDesc
        && checkArrayCopyBounds (CopySpec True 8 8 2 0 4) == Right CopyAsc
        && checkArrayCopyBounds (CopySpec False 8 8 0 0 4) == Right CopyAsc
        && checkArrayCopyBounds (CopySpec True 8 8 0 0 0) == Right CopyAsc
    )

  -- Positive: the store-value and guard tables.
  step "positive/store-val-table"
    ( isRight (checkStoreVal ArrW8 ValI32)
        && isRight (checkStoreVal ArrW64 ValI32)
        && isRight (checkStoreVal (ArrRef 0) ValRef)
    )
  step "positive/guard-table"
    ( all (isRight . checkArrayAccess Guarded) fixtureArrays
        && isRight (checkArrayAccess Unguarded (ArrNewDefault 1))
    )

  -- Positive: the primop lowering table (mutable size queries lower
  -- against the same guarded length as the frozen size query, See
  -- Note [Mutable byte reads and sizes in WasmGC] in
  -- 'MstgToWasmGc').
  step "positive/primop-table"
    ( isRight checkPrimopTable
        && length arrayPrimopTable == 14
        && fmap plArity (lookupPrimopLowering "copyByteArray#") == Right 5
        && fmap plArity (lookupPrimopLowering "newArray#") == Right 2
        && fmap plArity (lookupPrimopLowering "sizeofByteArray#") == Right 1
        && fmap plArity (lookupPrimopLowering "sizeofMutableByteArray#") == Right 1
        && fmap plArity (lookupPrimopLowering "getSizeofMutableByteArray#") == Right 1
        && fmap plArity (lookupPrimopLowering "readArray#") == Right 2
        && fmap plArity (lookupPrimopLowering "writeWord8Array#") == Right 3
        && isLeft (lookupPrimopLowering "nope#")
    )

  -- Positive: sub-opcode forms, including multi-byte LEB128.
  step "positive/subop-forms"
    ( encodeVec (VecOp VMul W64x2) == [0xFD, 0xD5, 0x01]
        && encodeVec (VecOp VAdd WF64x2) == [0xFD, 0xF0, 0x01]
        && encodeVec (VecOp VAdd W32x4) == [0xFD, 0xAE, 0x01]
        && encodeArrayOp (ArrCopy 1 1) == [0xFB, 0x11, 0x01, 0x01]
        && encodeBranch (BrOnNull 0) == [0xD5, 0x00]
        && encodeBranch (BrOnNonNull 3) == [0xD6, 0x03]
    )

  -- Positive: the probe module assembles with the right magic,
  -- version, ascending sections, and slice key sequences.  A bare
  -- header splits to the (valid) empty section list; anything
  -- shorter is a truncated header.
  step "positive/probe-assembles"
    ( splitProbeSections probe == Right [1, 3, 5, 7, 10]
        && splitProbeSections (BS.take 8 probe) == Right []
        && containsBytes [0xFB, 0x07] (BS.unpack probe)
        && containsBytes [0xFD, 0x0D] (BS.unpack probe)
        && containsBytes [0xD5, 0x00] (BS.unpack probe)
        && containsBytes [0xFB, 0x11, 0x01, 0x01] (BS.unpack probe)
    )

  -- Negative: out-of-range shuffle lanes and short\/long masks fail
  -- closed.
  denyBatch "negative/bad-shuffle"
    [ asUnit (checkVec (VecShuffle (replicate 15 0)))
    , asUnit (checkVec (VecShuffle (replicate 17 0)))
    , asUnit (checkVec (VecShuffle []))
    , asUnit (checkVec (VecShuffle (32 : replicate 15 0)))
    , asUnit (checkVec (VecShuffle (100 : replicate 15 0)))
    , asUnit (checkVec (VecShuffle (255 : replicate 15 0)))
    ]

  -- Negative: negative or overrunning copy bounds fail closed.
  denyBatch "negative/bad-copy-bounds"
    [ asUnit (checkArrayCopyBounds (CopySpec True 8 8 (-1) 0 4))
    , asUnit (checkArrayCopyBounds (CopySpec True 8 8 0 (-2) 4))
    , asUnit (checkArrayCopyBounds (CopySpec True 8 8 0 0 (-3)))
    , asUnit (checkArrayCopyBounds (CopySpec True 8 8 6 0 4))
    , asUnit (checkArrayCopyBounds (CopySpec True 8 8 0 7 4))
    , asUnit (simArrayCopy [0, 1, 2, 3] (CopySpec True 8 8 0 0 4))
    ]

  -- Negative: element width mismatches and cross-boundary stores
  -- fail closed.
  denyBatch "negative/bad-width"
    [ asUnit (checkCopyWidths ArrW8 ArrW64)
    , asUnit (checkCopyWidths ArrW64 ArrW8)
    , asUnit (checkCopyWidths ArrW8 (ArrRef 0))
    , asUnit (checkCopyWidths (ArrRef 0) ArrW8)
    , asUnit (checkStoreVal ArrW8 ValRef)
    , asUnit (checkStoreVal ArrW64 ValRef)
    , asUnit (checkStoreVal (ArrRef 0) ValI32)
    ]

  -- Negative: unguarded dereferences fail closed.
  denyBatch "negative/bad-guard"
    [ asUnit (checkArrayAccess Unguarded (ArrGet 1))
    , asUnit (checkArrayAccess Unguarded (ArrGetU 1))
    , asUnit (checkArrayAccess Unguarded (ArrSet 1))
    , asUnit (checkArrayAccess Unguarded ArrLen)
    , asUnit (checkArrayAccess Unguarded (ArrCopy 1 1))
    ]

  -- Negative: bad null-dispatch branch bytes fail closed.
  denyBatch "negative/bad-branch"
    [ asUnit (decodeBranchAt (BS.pack [0xD4]) 0)
    , asUnit (decodeBranchAt (BS.pack [0xD5]) 0)
    , asUnit (decodeBranchAt (BS.pack [0xD5, 0x80]) 0)
    , asUnit (decodeBranchAt (BS.pack [0xD7]) 0)
    , asUnit (decodeBranchAt BS.empty 0)
    ]

  -- Negative: malformed @0xFD@ streams fail closed.
  denyBatch "negative/bad-fd"
    [ asUnit (decodeVecAt (BS.pack [0xFD]) 0)
    , asUnit (decodeVecAt (BS.pack [0xFD, 0xCE]) 0)
    , asUnit (decodeVecAt (BS.pack [0xFD, 0xE7, 0x07]) 0)
    , asUnit (decodeVecAt (BS.pack ([0xFD, 0x0D] ++ replicate 15 0)) 0)
    , asUnit (decodeVecAt (BS.pack [0xFD, 0x00, 0x02]) 0)
    , asUnit (decodeVecAt (BS.pack [0xFC, 0x00]) 0)
    ]

  -- Negative: out-of-range type indices fail closed.
  denyBatch "negative/bad-typeidx"
    [ asUnit (checkArrayOp 2 (ArrGet 9))
    , asUnit (checkArrayOp 2 (ArrCopy 1 9))
    , asUnit (checkArrayOp 2 (ArrNewDefault 7))
    , asUnit (decodeArrayOpAt (BS.pack [0xFB, 0x0B]) 0)
    ]

  -- Negative: truncated or corrupted probe sections fail closed.
  denyBatch "negative/bad-probe-section"
    ( [ asUnit (splitProbeSections (BS.take cut probe))
      | cut <- [0, 1, 9, BS.length probe `div` 2, BS.length probe - 1]
      ]
        ++ [ asUnit (splitProbeSections
              (BS.cons 0x01 (BS.drop 1 probe)))
           , asUnit (splitProbeSections (probe `BS.append` BS.pack [0x00]))
           ]
    )

  probeExternal

  passed <- readIORef passRef
  failed <- readIORef failRef
  putStrLn ("array-simd: " ++ show passed ++ "/" ++ show (passed + failed) ++ " passed")
  if failed == 0 then exitSuccess else exitFailure

-- | True on @Left@; the uniform refusal predicate for gates whose
-- error text is asserted by the batch prefix.
isLeft :: Either String a -> Bool
isLeft (Left _) = True
isLeft (Right _) = False

-- ---------------------------------------------------------------------------
-- External validators (informational only)
-- ---------------------------------------------------------------------------

-- | Run @wasm-tools validate@ and @wasmtime compile@ against the
-- probe module when present on @PATH@; report @SKIP@ otherwise.
probeExternal :: IO ()
probeExternal = do
  tmp <- getTemporaryDirectory
  let modPath = tmp </> "array-simd-probe.wasm"
      outPath = tmp </> "array-simd-probe.cwasm"
  BS.writeFile modPath assembleArraySimdProbe
  probeTool "wasm-tools" ["validate", modPath]
  probeTool "wasmtime" ["compile", modPath, "-o", outPath]
  removeFile modPath
  hasWasmtime <- findExecutable "wasmtime"
  case hasWasmtime of
    Nothing -> return ()
    Just _bin -> removeFile outPath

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
