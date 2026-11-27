-- SPDX-License-Identifier: Apache-2.0
-- | Batch 33 Slot 5A (Class M) retained-author acceptance check for
-- the WASI Preview 2 Component Model canonical ABI host bridge slice.
--
-- Drives ONLY the pure bridge encodings ('WasmGcWasiHostBridge') over
-- a hand-built 64-byte memory image plus capability/handle fixtures
-- -- no live runtimes or hand-coded benchmark emitters (INV-TEST-004
-- scope discipline) -- and asserts the INV-QUAL-007 @+@ \/ @-@ \/
-- regression triad in one @exit 0 on 0 failures@ binary:
--
-- * regression (exact failing-first goldens): the canonical @(8, 5)@
--   flat string pair for @"hello"@, the canonical @(16, 3)@ flat list
--   pair, the canonical @ok 7@ \/ @error 2@ result frames, and the
--   canonical @cabi_realloc@ bump (@64@-byte memory, old @(8, 4)@,
--   align @4@, new @8@ -> base @12@) all encode to byte-pinned
--   goldens; any encoder drift fails the run;
-- * positive (@+@): UTF-8 and @list<u8>@ lifting round-trips
--   (including non-ASCII text), result round-trips (32- and 64-bit
--   payloads), the exact-fit realloc boundary, borrow\/drop with an
--   empty live set, the default capability allowlist, and strictly
--   monotone handle ids with no reuse after release;
-- * negative (@-@): unaligned flat records and slice pointers,
--   surrogate\/overlong\/truncated UTF-8, unknown\/double\/mismatched
--   handle releases, live-count divergence, disallowed
--   filesystem\/network host modules, ungranted capabilities, bad
--   result discriminants, truncated frames, and realloc
--   misalignment\/overflow\/out-of-bounds all fail closed with a
--   @wasi-host:@ refusal and zero crashes.
module Main (main) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isPrefixOf)
import Data.Word (Word8, Word32)
import System.Exit (exitFailure, exitSuccess)

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)

import WasmGcWasiHostBridge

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

-- | Assert every refusal in a batch carries the @wasi-host:@ prefix;
-- any @Right@ value fails the check.
refusedAll
  :: IORef Int -> IORef Int -> String -> [Either String ()] -> IO ()
refusedAll passRef failRef name results =
  report passRef failRef name (all isRefusal results)
  where
    isRefusal (Left err) = "wasi-host:" `isPrefixOf` err
    isRefusal (Right _) = False

-- | Forget a successful value; keeps heterogeneous refusal batches at
-- a uniform type without weakening the refusal under test.
asUnit :: Either String a -> Either String ()
asUnit (Left err) = Left err
asUnit (Right _) = Right ()

-- ---------------------------------------------------------------------------
-- Fixtures
-- ---------------------------------------------------------------------------

-- | A hand-built 64-byte memory image: @"hello"@ at offset 8 and
-- @[1, 2, 3]@ at offset 16, zeros elsewhere.
fixtureMem :: ByteString
fixtureMem = BS.pack bytes
  where
    bytes :: [Word8]
    bytes =
      replicate 8 0
        ++ [0x68, 0x65, 0x6C, 0x6C, 0x6F]
        ++ replicate 3 0
        ++ [0x01, 0x02, 0x03]
        ++ replicate 45 0

-- | Byte-pinned golden flat @(ptr, len)@ pair for @"hello"@: @(8, 5)@.
goldenFlatStringHex :: String
goldenFlatStringHex = "0800000005000000"

-- | Byte-pinned golden flat @(ptr, len)@ pair for @[1, 2, 3]@:
-- @(16, 3)@.
goldenFlatListHex :: String
goldenFlatListHex = "1000000003000000"

-- | Byte-pinned golden @ok 7@ result frame.
goldenResultOkHex :: String
goldenResultOkHex = "0007"

-- | Byte-pinned golden @error 2@ result frame.
goldenResultErrHex :: String
goldenResultErrHex = "0102"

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
      goldenFlatString = BS.pack (fromHex goldenFlatStringHex)
      goldenFlatList = BS.pack (fromHex goldenFlatListHex)
      goldenOk = BS.pack (fromHex goldenResultOkHex)
      goldenErr = BS.pack (fromHex goldenResultErrHex)

  -- Regression: byte-pinned goldens.
  step "regression/golden-flat-string"
    (BS.pack (encodeFlatPair 8 5) == goldenFlatString)
  step "regression/golden-flat-list"
    (BS.pack (encodeFlatPair 16 3) == goldenFlatList)
  step "regression/golden-result-ok"
    (BS.pack (encodeCabiResult (CabiOk (Scalar32 7))) == goldenOk)
  step "regression/golden-result-err"
    (BS.pack (encodeCabiResult (CabiErr (Scalar32 2))) == goldenErr)
  step "regression/golden-realloc"
    (checkCabiRealloc 64 8 4 4 8 == Right 12)

  -- Positive: flat pairs decode back to the fixture coordinates.
  step "positive/flat-roundtrip"
    ( decodeFlatPair goldenFlatString 0 == Right ((8, 5), 8)
        && decodeFlatPair goldenFlatList 0 == Right ((16, 3), 8)
        && checkFlatPairAt goldenFlatString 0 == Right ((8, 5), 8)
    )

  -- Positive: lifting out of the fixture image.
  step "positive/lift-string-list"
    ( liftUtf8 fixtureMem 8 5 == Right "hello"
        && liftListU8 fixtureMem 16 3 == Right [0x01, 0x02, 0x03]
    )

  -- Positive: non-ASCII UTF-8 lowers and validates round-trip.
  step "positive/utf8-roundtrip" utf8RoundtripOk

  -- Positive: result frames round-trip at both widths.
  step "positive/result-roundtrip" resultRoundtripOk

  -- Positive: realloc at the exact-fit boundary and zero-size bump.
  step "positive/realloc-exact-fit"
    ( checkCabiRealloc 20 8 4 4 8 == Right 12
        && checkCabiRealloc 64 0 0 1 0 == Right 0
    )

  -- Positive: borrow and release drain back to an empty live set.
  step "positive/resource-borrow-drop" borrowDropOk

  -- Positive: the default capability set grants exactly the four
  -- allowlisted host imports and their capability classes.
  step "positive/host-caps-allow" hostCapsOk

  -- Positive: handle ids are strictly monotone and never reused.
  step "positive/handle-monotone" handleMonotoneOk

  -- Negative: unaligned flat records and slice pointers fail closed.
  denyBatch "negative/unaligned-pointer" badAlign

  -- Negative: surrogate, overlong, and truncated UTF-8 fail closed.
  denyBatch "negative/bad-utf8" badUtf8

  -- Negative: unknown, double, and mismatched releases plus
  -- live-count divergence fail closed.
  denyBatch "negative/handle-leak" badHandles

  -- Negative: filesystem\/network families, ungranted capabilities,
  -- and unknown imports fail closed.
  denyBatch "negative/disallowed-caps" badCaps

  -- Negative: bad discriminants and truncated frames fail closed.
  denyBatch "negative/bad-result-frame" badResults

  -- Negative: realloc misalignment, bad bounds, and overflow fail
  -- closed.
  denyBatch "negative/realloc-bounds" badRealloc

  passed <- readIORef passRef
  failed <- readIORef failRef
  putStrLn ("wasi-host: " ++ show passed ++ "/" ++ show (passed + failed) ++ " passed")
  if failed == 0 then exitSuccess else exitFailure

-- | Non-ASCII text (@"\955"@ and @"caf\233"@) lowers to strict UTF-8
-- and validates back, while lowering a lone surrogate half is
-- refused.
utf8RoundtripOk :: Bool
utf8RoundtripOk = case lowerUtf8 "app-\955 caf\233" of
  Left _ -> False
  Right bytes -> validateUtf8 bytes == Right "app-\955 caf\233"

-- | Result frames round-trip at both payload widths, including the
-- 64-bit maximum.
resultRoundtripOk :: Bool
resultRoundtripOk =
  decodeCabiResultAt PrimU32 PrimU32 goldenOkBytes 0
    == Right (CabiOk (Scalar32 7), 2)
    && decodeCabiResultAt PrimU32 PrimU32 goldenErrBytes 0
      == Right (CabiErr (Scalar32 2), 2)
    && roundTrip (CabiOk (Scalar64 maxBound)) PrimU64 PrimU32
    && roundTrip (CabiErr (Scalar64 0)) PrimU32 PrimU64
  where
    goldenOkBytes = BS.pack (fromHex goldenResultOkHex)
    goldenErrBytes = BS.pack (fromHex goldenResultErrHex)
    roundTrip :: CabiResult -> CabiPrim -> CabiPrim -> Bool
    roundTrip value okPrim errPrim =
      case decodeCabiResultAt okPrim errPrim
             (BS.pack (encodeCabiResult value)) 0 of
        Right (got, _) -> got == value
        Left _ -> False

-- | Borrow stdio and clock, release both, and finish with an empty
-- live set and a zero leak count.
borrowDropOk :: Bool
borrowDropOk = case borrowResource defaultHostCaps emptyHostState CapStdio of
  Left _ -> False
  Right (state1, handle1) ->
    case borrowResource defaultHostCaps state1 CapClock of
      Left _ -> False
      Right (state2, handle2) ->
        case dropResource state2 handle1 of
          Left _ -> False
          Right state3 -> case dropResource state3 handle2 of
            Left _ -> False
            Right state4 -> checkNoLeak state4 0 == Right ()

-- | Every allowlisted host import resolves under the default caps to
-- its documented capability class.
hostCapsOk :: Bool
hostCapsOk =
  checkHostImport defaultHostCaps "wasi:cli/stdout@0.2.0" "get-stdout"
    == Right CapStdio
    && checkHostImport defaultHostCaps "wasi:cli/stdin@0.2.0" "get-stdin"
      == Right CapStdio
    && checkHostImport defaultHostCaps "wasi:clocks/wall-clock@0.2.0" "now"
      == Right CapClock
    && checkHostImport defaultHostCaps "wasi:clocks/monotonic-clock@0.2.0" "now"
      == Right CapMonotonic
    && checkHostImport defaultHostCaps "wasi:random/random@0.2.0" "get-random-bytes"
      == Right CapRandom

-- | Three borrows issue ids @0@, @1@, @2@; releasing the middle id and
-- borrowing again issues @3@, never reissuing @1@.
handleMonotoneOk :: Bool
handleMonotoneOk = case borrow3 of
  Left _ -> False
  Right (state3, ids) ->
    ids == [0, 1, 2] && case dropResource state3 (ResourceHandle CapStdio 1) of
      Left _ -> False
      Right state4 ->
        case borrowResource defaultHostCaps state4 CapStdio of
          Left _ -> False
          Right (_, handleNext) -> rhId handleNext == 3
  where
    borrow3 :: Either String (HostState, [Word32])
    borrow3 = do
      (state1, handle1) <- borrowResource defaultHostCaps emptyHostState CapStdio
      (state2, handle2) <- borrowResource defaultHostCaps state1 CapStdio
      (state3, handle3) <- borrowResource defaultHostCaps state2 CapClock
      Right (state3, [rhId handle1, rhId handle2, rhId handle3])

-- | Unaligned flat records (offset @1@, @2@) and unaligned slices
-- (pointer @9@ at align @4@, bad alignments @0@\/@3@\/@24@) refuse.
badAlign :: [Either String ()]
badAlign =
  [ asUnit (checkFlatPairAt (BS.pack (fromHex goldenFlatStringHex)) 1)
  , asUnit (checkFlatPairAt (BS.pack (fromHex goldenFlatStringHex)) 2)
  , asUnit (checkMemSlice 9 4 4 64)
  , asUnit (checkMemSlice 8 4 0 64)
  , asUnit (checkMemSlice 8 4 3 64)
  , asUnit (checkMemSlice 8 4 24 64)
  , asUnit (liftUtf8 fixtureMem 62 4)
  ]

-- | A surrogate half (@ED A0 80@), an overlong slash (@C0 AF@), a
-- truncated tail (@E2 82@), a lone continuation lead (@80@), and a
-- lowering-side surrogate half all refuse.
badUtf8 :: [Either String ()]
badUtf8 =
  [ asUnit (validateUtf8 [0xED, 0xA0, 0x80])
  , asUnit (validateUtf8 [0xC0, 0xAF])
  , asUnit (validateUtf8 [0xE2, 0x82])
  , asUnit (validateUtf8 [0x80])
  , asUnit (liftUtf8 surrogateMem 0 3)
  , asUnit (lowerUtf8 ['\55296'])
  ]
  where
    surrogateMem :: ByteString
    surrogateMem = BS.pack [0xED, 0xA0, 0x80]

-- | Releasing an unknown handle, double-releasing, releasing under
-- the wrong capability, borrowing an ungranted capability, and
-- asserting a diverged live count all refuse.
badHandles :: [Either String ()]
badHandles =
  [ asUnit (dropResource emptyHostState (ResourceHandle CapStdio 0))
  , asUnit doubleRelease
  , asUnit capMismatch
  , asUnit (borrowResource noRandomCaps emptyHostState CapRandom)
  , asUnit (checkNoLeak borrowedOne 0)
  , asUnit (checkNoLeak emptyHostState 1)
  ]
  where
    doubleRelease :: Either String HostState
    doubleRelease = do
      (state1, handle) <- borrowResource defaultHostCaps emptyHostState CapStdio
      state2 <- dropResource state1 handle
      dropResource state2 handle
    capMismatch :: Either String HostState
    capMismatch = do
      (state1, handle) <- borrowResource defaultHostCaps emptyHostState CapStdio
      dropResource state1 (handle { rhCap = CapClock })
    noRandomCaps :: HostCaps
    noRandomCaps = HostCaps [CapStdio, CapClock, CapMonotonic]
    borrowedOne :: HostState
    borrowedOne = case borrowResource defaultHostCaps emptyHostState CapStdio of
      Right (state, _) -> state
      Left _ -> emptyHostState

-- | Filesystem and network host modules refuse outright, an ungranted
-- capability refuses, and unknown imports refuse.
badCaps :: [Either String ()]
badCaps =
  [ asUnit (checkHostImport defaultHostCaps "wasi:filesystem/types@0.2.0" "open-at")
  , asUnit (checkHostImport defaultHostCaps "wasi:sockets/tcp@0.2.0" "create-tcp-socket")
  , asUnit (checkHostImport defaultHostCaps "wasi:http/outgoing-handler@0.2.0" "handle")
  , asUnit (checkHostImport defaultHostCaps "wasi:ip-name-lookup@0.2.0" "resolve-addresses")
  , asUnit (checkHostImport noRandom randomModule "get-random-bytes")
  , asUnit (checkHostImport defaultHostCaps "wasi:cli/stdout@0.2.0" "write")
  ]
  where
    noRandom :: HostCaps
    noRandom = HostCaps [CapStdio, CapClock, CapMonotonic]
    randomModule :: String
    randomModule = "wasi:random/random@0.2.0"

-- | A bad discriminant (@0x02@), a truncated payload, a truncated
-- frame, and a width-swapped decode all refuse.
badResults :: [Either String ()]
badResults =
  [ asUnit (decodeCabiResultAt PrimU32 PrimU32 (BS.pack [0x02, 0x07]) 0)
  , asUnit (decodeCabiResultAt PrimU32 PrimU32 (BS.pack [0x00]) 0)
  , asUnit (decodeCabiResultAt PrimU32 PrimU32 BS.empty 0)
  , asUnit (decodeCabiResultAt PrimU32 PrimU32
      (BS.pack [0x00, 0x80, 0x80, 0x80, 0x80, 0x80, 0x00]) 0)
  ]

-- | Zero, non-power-of-two, and over-bound alignments refuse; old
-- regions past memory, new regions past memory, and u32-wrapping
-- bases refuse.
badRealloc :: [Either String ()]
badRealloc =
  [ asUnit (checkCabiRealloc 64 8 4 0 8)
  , asUnit (checkCabiRealloc 64 8 4 3 8)
  , asUnit (checkCabiRealloc 64 8 4 32 8)
  , asUnit (checkCabiRealloc 64 60 8 4 8)
  , asUnit (checkCabiRealloc 20 8 4 4 9)
  , asUnit (checkCabiRealloc 64 (maxBound :: Word32) 0 1 1)
  , asUnit (checkCabiRealloc maxBound (maxBound - 8) 0 16 0)
  ]
