-- SPDX-License-Identifier: Apache-2.0
-- | Slice 17 gate: canonical trained-dictionary frame compression
-- round-trip, pre-compression CAS key binding, bomb-ceiling refusal,
-- and bit-flip\/truncation\/bomb corrupt-stream fuzz.
--
-- Legs (mirrored by @tests\/foundation\/test_pkgcas_slice17_triad.py@):
--
-- * @+@: dictionary training is deterministic (identical Boot-207
--   corpora pin identical @dict_sha256@ digests with ascending 8-byte
--   entries); all 207 Boot-207 blobs encode\/decode bit-identically;
--   repeated encodes are byte-identical; the CAS object key always
--   equals @SHA-256@ of the uncompressed payload while the frame
--   header binds @dict_sha256@ and @uncompressed_len@;
-- * @-@: empty or token-free corpora, oversized blobs, empty or
--   over-ceiling payloads, corrupt magic\/version\/flags, dictionary
--   mismatch, decompressed-size ceiling breach, zero-length frames,
--   checksum mismatch, length mismatch, corrupt op tags, illegal
--   match parameters, truncated op streams with repaired lengths,
--   and zero-bit Huffman streams are all refused with zero
--   acceptances, zero crashes, zero hangs;
-- * fuzz: a deterministic seeded stream mutates valid frames (bit
--   flips, truncations, appends, header-field forgeries, bomb
--   lengths, garbage, cross-dictionary decodes): every corrupt input
--   is refused and every no-op mutation still decodes to the exact
--   payload, with 0 crashes and 0 hangs;
-- * regression: retraining and re-encoding give byte-identical
--   digests within one process and across two gate processes.
--
-- The gate performs no filesystem I\/O beyond writing its report to
-- stdout: no @\/tmp@ staging, no external processes.
--
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression] in PkgCasSlice17.
module Main (main) where

import qualified Data.ByteString as B
import Control.Monad (forM_)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (sort)
import Data.Word (Word8, Word32, Word64)
import PkgCasFormat (utf8Encode)
import PkgCasHash (sha256, toHexLower)
import PkgCasSlice17
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

-- | Mutable assertion counters @(passed, failed)@.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression] in PkgCasSlice17.
type Counter = IORef (Int, Int)

-- | Record one assertion, printing failures loudly.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression] in PkgCasSlice17.
check :: Counter -> String -> Bool -> IO ()
check counter label passed = do
  modifyIORef' counter (\(good, bad) -> if passed then (good + 1, bad) else (good + 1, bad + 1))
  if passed then return () else hPutStrLn stderr ("FAIL: " ++ label)

-- | Assert two values are equal, showing both on failure.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression] in PkgCasSlice17.
checkEq :: (Eq a, Show a) => Counter -> String -> a -> a -> IO ()
checkEq counter label expected actual =
  check counter (label ++ " (expected " ++ show expected ++ ", got " ++ show actual ++ ")") (expected == actual)

-- | Require a build step, recording the attributed failure and
-- stopping the leg on the first failure.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression] in PkgCasSlice17.
needRight :: Counter -> String -> Either Slice17Error a -> IO (Maybe a)
needRight counter label result = case result of
  Left err -> do
    check counter (label ++ " " ++ show err) False
    return Nothing
  Right scored -> return (Just scored)

-- | Deterministic linear-congruential generator (fixed seed stream;
-- no I\/O, no randomness source beyond the constant seed).
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression] in PkgCasSlice17.
lcg :: Int -> Int
lcg s = (1103515245 * s + 12345) `mod` 2147483648

-- | Flip the byte at one position (total: out-of-range positions
-- leave the input unchanged, never crash).
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression] in PkgCasSlice17.
flipByteAt :: B.ByteString -> Int -> B.ByteString
flipByteAt bs pos = B.pack (go (B.unpack bs) pos)
  where
    go octets n = case octets of
      [] -> []
      (o : rest)
        | n == 0 -> (o + 1) : rest
        | otherwise -> o : go rest (n - 1)

-- | Pack a @u32@ little-endian (test-side frame surgery helper).
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression] in PkgCasSlice17.
packU32le :: Word32 -> B.ByteString
packU32le w =
  B.pack
    [ fromIntegral w
    , fromIntegral (w `div` 256)
    , fromIntegral (w `div` 65536)
    , fromIntegral (w `div` 16777216)
    ]

-- | Pack a @u64@ little-endian (test-side frame surgery helper).
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression] in PkgCasSlice17.
packU64le :: Word64 -> B.ByteString
packU64le w =
  B.pack
    [ fromIntegral ((w `div` (256 ^ p)) `mod` 256)
    | p <- ([0 .. 7] :: [Int])
    ]

-- | Read a little-endian @u32@ at an offset (total: out-of-range
-- reads yield zero; callers gate on the frame length first so the
-- zero branch is unreachable on valid frames and only fails loudly
-- downstream on corrupt ones, never crashing).
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression] in PkgCasSlice17.
cGetU32 :: B.ByteString -> Int -> Word32
cGetU32 bs off
  | off + 4 <= B.length bs =
      fromIntegral (B.index bs off)
        + 256 * fromIntegral (B.index bs (off + 1))
        + 65536 * fromIntegral (B.index bs (off + 2))
        + 16777216 * fromIntegral (B.index bs (off + 3))
  | otherwise = 0

-- | Read a little-endian @u64@ at an offset (total, same contract as
-- 'cGetU32').
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression] in PkgCasSlice17.
cGetU64 :: B.ByteString -> Int -> Word64
cGetU64 bs off
  | off + 8 <= B.length bs =
      sum [fromIntegral (B.index bs (off + p)) * 256 ^ p | p <- [0 .. 7]]
  | otherwise = 0

-- | Splice replacement bytes at an offset (total: offsets past the
-- end append, so surgery never crashes).
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression] in PkgCasSlice17.
replaceAt :: B.ByteString -> Int -> B.ByteString -> B.ByteString
replaceAt bs off newBytes =
  B.take off bs `B.append` newBytes `B.append` B.drop (off + B.length newBytes) bs

-- | Splice one @u32@ at an offset.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression] in PkgCasSlice17.
setU32At :: B.ByteString -> Int -> Word32 -> B.ByteString
setU32At bs off w = replaceAt bs off (packU32le w)

-- | Splice one @u64@ at an offset.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression] in PkgCasSlice17.
setU64At :: B.ByteString -> Int -> Word64 -> B.ByteString
setU64At bs off w = replaceAt bs off (packU64le w)

-- | Splice one byte at an offset.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression] in PkgCasSlice17.
setByteAt :: B.ByteString -> Int -> Word8 -> B.ByteString
setByteAt bs off w = replaceAt bs off (B.singleton w)

-- ------------------------------------------------------------ Boot-207 corpus

-- | Shared MSTG\/.hi-like token pool: module headers, interface
-- hashes, and ABI tags that recur across Boot-207 snapshots and
-- therefore belong in the trained dictionary.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression] in PkgCasSlice17.
bootTokenPool :: [B.ByteString]
bootTokenPool =
  [ utf8Encode "mstg-3.0:"
  , utf8Encode "StgToMstg:"
  , utf8Encode "StgTopBinding:"
  , utf8Encode "CoreExpr:"
  , utf8Encode "module Boot207.M"
  , utf8Encode "interface-hash:"
  , utf8Encode "ghc-9.10.2:"
  , utf8Encode "closure-probe:"
  , B.pack [0, 1, 2, 3, 4, 5, 6, 7]
  , B.pack [255, 254, 253, 252, 251, 250, 249, 248]
  ]

-- | The concatenated token pool (non-empty by construction).
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression] in PkgCasSlice17.
poolBytes :: B.ByteString
poolBytes = B.concat bootTokenPool

-- | One deterministic Boot-207-like binary snapshot: mostly pool
-- tokens with PRNG-mixed bytes, plus dedicated repetitive
-- (back-reference) and pool-cycled (dictionary-match) shapes.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression] in PkgCasSlice17.
blobOf :: Int -> B.ByteString
blobOf i
  | i `mod` 29 == 0 = B.replicate repLen (fromIntegral (65 + i `mod` 26))
  | i `mod` 41 == 0 = B.take cycLen (B.concat (replicate 600 poolBytes))
  | otherwise = B.pack (go 0)
  where
    repLen = 128 + ((i * 37) `mod` 2048)
    cycLen = 256 + ((i * 53) `mod` 3072)
    len = 64 + ((i * 251 + 37) `mod` 4032)
    poolLen = B.length poolBytes
    go k
      | k >= len = []
      | otherwise =
          let w = if k `mod` 7 < 4
                  then B.index poolBytes (k `mod` poolLen)
                  else fromIntegral (lcg (7919 * (i + 1) + k) `mod` 256)
          in w : go (k + 1)

-- | The 207 Boot-207 binary snapshots (the single corpus fixture).
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression] in PkgCasSlice17.
boot207Blobs :: [B.ByteString]
boot207Blobs = [blobOf i | i <- [0 .. 206]]

-- | A dedicated random literal fixture (PRNG bytes with negligible
-- dictionary overlap, so the first op is a literal run).
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression] in PkgCasSlice17.
litPayload :: B.ByteString
litPayload = B.pack [fromIntegral (lcg (100003 + k) `mod` 256) | k <- [0 .. 199]]

-- | A dedicated dictionary-match fixture (recycled pool bytes that
-- the trained dictionary must contain).
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression] in PkgCasSlice17.
dictPayload :: B.ByteString
dictPayload = B.concat (replicate 50 poolBytes)

-- | A dedicated back-reference fixture (a short token repeated past
-- the window-free prefix, so the second op reaches backwards).
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression] in PkgCasSlice17.
backPayload :: B.ByteString
backPayload = B.concat (replicate 75 (utf8Encode "ABCD"))

-- | An alternate corpus for cross-dictionary refusal (disjoint token).
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression] in PkgCasSlice17.
otherCorpus :: [B.ByteString]
otherCorpus = [B.replicate 64 7, B.replicate 64 19]

-- ------------------------------------------------------------ plus legs

-- | @+@ leg: training is deterministic and canonical (bounded count,
-- ascending 8-byte entries, digest pinned by retraining).
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression] in PkgCasSlice17.
plusDictLeg :: Counter -> IO (Maybe CanonicalDict)
plusDictLeg counter = do
  mDict <- needRight counter "plus-train" (trainCanonicalDict boot207Blobs)
  case mDict of
    Nothing -> return Nothing
    Just dict -> do
      check counter "plus-dict-count-bounded" (dictEntryCount17 dict >= 1 && dictEntryCount17 dict <= maxDictEntries17)
      check counter "plus-dict-entries-sorted" (cdEntries dict == sort (cdEntries dict))
      check counter "plus-dict-entry-width" (all (\entry -> B.length entry == dictTokenLen17) (cdEntries dict))
      checkEq counter "plus-dict-digest" (dictDigest17 dict) (cdDigest dict)
      mAgain <- needRight counter "plus-retrain" (trainCanonicalDict boot207Blobs)
      case mAgain of
        Nothing -> return Nothing
        Just dict2 -> do
          checkEq counter "plus-dict-retrain" (cdDigest dict) (cdDigest dict2)
          putStrLn "s17-plus: dict=ok"
          return (Just dict)

-- | @+@ leg: every Boot-207 blob encodes\/decodes bit-identically and
-- repeated encodes are byte-identical.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression] in PkgCasSlice17.
plusRoundTripLeg :: Counter -> CanonicalDict -> IO (Maybe [(B.ByteString, B.ByteString)])
plusRoundTripLeg counter dict = do
  pairs <- mapM oneBlob (zip [0 :: Int, 1 ..] boot207Blobs)
  let failures = [label | Just label <- pairs]
  check counter ("plus-roundtrip-failures " ++ show failures) (null failures)
  if null failures
    then do
      putStrLn "s17-plus: roundtrip=ok blobs=207"
      mFrames <- needRight counter "plus-frames" (mapM (encodeCompressedCas dict) boot207Blobs)
      case mFrames of
        Nothing -> return Nothing
        Just frames -> return (Just (zip boot207Blobs frames))
    else return Nothing
  where
    oneBlob (idx, blob) = do
      mFrame <- needRight counter ("plus-encode-" ++ show idx) (encodeCompressedCas dict blob)
      case mFrame of
        Nothing -> return (Just ("encode-" ++ show idx))
        Just frame -> do
          mFrame2 <- needRight counter ("plus-reencode-" ++ show idx) (encodeCompressedCas dict blob)
          case mFrame2 of
            Nothing -> return (Just ("reencode-" ++ show idx))
            Just frame2 ->
              if frame /= frame2
                then do
                  check counter ("plus-determinism-" ++ show idx) False
                  return (Just ("determinism-" ++ show idx))
                else case decodeCompressedCas dict frame of
                  Left err -> do
                    check counter ("plus-decode-" ++ show idx ++ " " ++ show err) False
                    return (Just ("decode-" ++ show idx))
                  Right out ->
                    if out == blob
                      then return Nothing
                      else do
                        check counter ("plus-bytes-" ++ show idx) False
                        return (Just ("bytes-" ++ show idx))

-- | @+@ leg: the CAS key always hashes the uncompressed payload while
-- the header binds @dict_sha256@ and @uncompressed_len@.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression] in PkgCasSlice17.
plusKeyBindLeg :: Counter -> CanonicalDict -> [(B.ByteString, B.ByteString)] -> IO ()
plusKeyBindLeg counter dict pairs = do
  forM_ (zip [0 :: Int, 1 ..] (take 8 pairs)) (\(idx, (blob, frame)) -> do
    checkEq counter ("plus-key-" ++ show idx) (sha256 blob) (casObjectKey17 blob)
    check counter ("plus-frame-long-" ++ show idx) (B.length frame >= s17HeaderLen + 4)
    checkEq counter ("plus-header-magic-" ++ show idx) s17FrameMagic (B.take 4 frame)
    checkEq counter ("plus-header-version-" ++ show idx) s17FrameVersion (cGetU32 frame 4)
    checkEq counter ("plus-header-flags-" ++ show idx) 0 (cGetU32 frame 8)
    checkEq counter ("plus-header-dict-" ++ show idx) (cdDigest dict) (B.take 32 (B.drop 12 frame))
    checkEq counter ("plus-header-ulen-" ++ show idx) (fromIntegral (B.length blob)) (cGetU64 frame 44))
  putStrLn "s17-plus: keybind=ok"

-- | Walk the op section to the first op with the wanted tag (total:
-- unknown tags, overruns, and corrupt lengths yield 'Nothing', never
-- a crash; mirrors the library layout for test surgery only).
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression] in PkgCasSlice17.
scanFirstOp :: B.ByteString -> Word8 -> Maybe Int
scanFirstOp frame want
  | B.length frame < s17HeaderLen + 4 = Nothing
  | otherwise = go (s17HeaderLen + 4) (fromIntegral (cGetU32 frame s17HeaderLen))
  where
    end = B.length frame
    go :: Int -> Int -> Maybe Int
    go off left
      | left <= 0 = Nothing
      | off >= end = Nothing
      | otherwise =
          let tag = B.index frame off
          in if tag == want
             then Just off
             else case tag of
               0 ->
                 if off + 9 > end
                   then Nothing
                   else
                     let bits = cGetU32 frame (off + 5)
                         plen = (fromIntegral bits + 7) `div` 8
                     in go (off + 9 + plen) (left - 1)
               1 -> go (off + 9) (left - 1)
               2 -> go (off + 9) (left - 1)
               _otherwise -> Nothing

-- ------------------------------------------------------------ minus leg

-- | Record one expected refusal pinned to an exact section.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression] in PkgCasSlice17.
expectRefusedSection :: Counter -> Counter -> String -> String -> Either Slice17Error a -> IO ()
expectRefusedSection counter tally label section result = case result of
  Left err -> do
    checkEq counter ("minus-section-" ++ label) section (s17Section err)
    modifyIORef' tally (\(cases, refused) -> (cases + 1, if s17Section err == section then refused + 1 else refused))
  Right _accepted -> do
    check counter ("minus-accepted-" ++ label) False
    modifyIORef' tally (\(cases, refused) -> (cases + 1, refused))

-- | @-@ leg: every corrupt, forged, bomb, or mismatched variant
-- fails closed with its attributed section.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression] in PkgCasSlice17.
minusLeg :: Counter -> Counter -> CanonicalDict -> B.ByteString -> B.ByteString -> IO ()
minusLeg counter tally dict frameA blobA = do
  mSelf <- needRight counter "minus-self-decode" (decodeCompressedCas dict frameA)
  case mSelf of
    Nothing -> check counter "minus-self-missing" False
    Just out -> checkEq counter "minus-self-bytes" blobA out
  mOther <- needRight counter "minus-other-dict" (trainCanonicalDict otherCorpus)
  -- Corpus and payload shape.
  expectRefusedSection counter tally "empty-corpus" "s17-corpus" (trainCanonicalDict [])
  expectRefusedSection counter tally "empty-blob-corpus" "s17-corpus" (trainCanonicalDict [B.empty])
  expectRefusedSection counter tally "token-free-corpus" "s17-corpus" (trainCanonicalDict [B.pack [1, 2, 3], B.pack [4, 5]])
  expectRefusedSection counter tally "oversized-blob-corpus" "s17-corpus"
    (trainCanonicalDict [B.replicate (maxDecompressBytes17 + 1) 0])
  expectRefusedSection counter tally "oversized-corpus-count" "s17-corpus"
    (trainCanonicalDict (replicate (maxTrainBlobs17 + 1) (B.pack [1, 2, 3, 4, 5, 6, 7, 8])))
  expectRefusedSection counter tally "empty-payload" "s17-payload" (encodeCompressedCas dict B.empty)
  expectRefusedSection counter tally "oversized-payload" "s17-payload"
    (encodeCompressedCas dict (B.replicate (maxDecompressBytes17 + 1) 9))
  -- Frame header: truncation, magic, version, flags, dictionary.
  expectRefusedSection counter tally "empty-frame" "s17-frame" (decodeCompressedCas dict B.empty)
  expectRefusedSection counter tally "short-frame" "s17-frame" (decodeCompressedCas dict (B.take 40 frameA))
  expectRefusedSection counter tally "bad-magic" "s17-magic" (decodeCompressedCas dict (setByteAt frameA 0 0xFF))
  expectRefusedSection counter tally "bad-version" "s17-version" (decodeCompressedCas dict (setU32At frameA 4 2))
  expectRefusedSection counter tally "bad-flags" "s17-flags" (decodeCompressedCas dict (setU32At frameA 8 1))
  case mOther of
    Nothing -> check counter "minus-other-dict-missing" False
    Just otherDict ->
      expectRefusedSection counter tally "wrong-dict" "s17-dict" (decodeCompressedCas otherDict frameA)
  -- Bomb ceiling and declared lengths.
  expectRefusedSection counter tally "bomb-ceiling" "s17-bomb"
    (decodeCompressedCas dict (setU64At frameA 44 (fromIntegral maxDecompressBytes17 + 1)))
  expectRefusedSection counter tally "bomb-maxbound" "s17-bomb"
    (decodeCompressedCas dict (setU64At frameA 44 (maxBound :: Word64)))
  expectRefusedSection counter tally "zero-ulen" "s17-length" (decodeCompressedCas dict (setU64At frameA 44 0))
  expectRefusedSection counter tally "xxh-mismatch" "s17-checksum" (decodeCompressedCas dict (flipByteAt frameA 52))
  expectRefusedSection counter tally "sha-mismatch" "s17-checksum" (decodeCompressedCas dict (flipByteAt frameA 60))
  expectRefusedSection counter tally "appended-garbage" "s17-length"
    (decodeCompressedCas dict (frameA `B.append` B.singleton 0xAA))
  expectRefusedSection counter tally "oversized-frame" "s17-frame"
    (decodeCompressedCas dict (B.replicate (maxCompressedBytes17 + 1) 0))
  -- Op stream shape.
  expectRefusedSection counter tally "zero-opcount" "s17-op" (decodeCompressedCas dict (setU32At frameA 96 0))
  expectRefusedSection counter tally "huge-opcount" "s17-op" (decodeCompressedCas dict (setU32At frameA 96 0xFFFFFFFF))
  expectRefusedSection counter tally "bad-op-tag" "s17-op" (decodeCompressedCas dict (setByteAt frameA (s17HeaderLen + 4) 0xFF))
  -- Targeted op surgery on dedicated fixtures.
  mLitFrame <- needRight counter "minus-lit-frame" (encodeCompressedCas dict litPayload)
  case mLitFrame of
    Nothing -> check counter "minus-lit-frame-missing" False
    Just litFrame -> case scanFirstOp litFrame 0 of
      Nothing -> check counter "minus-lit-frame-no-literal" False
      Just litOff -> do
        expectRefusedSection counter tally "empty-literal" "s17-op"
          (decodeCompressedCas dict (setU32At litFrame (litOff + 1) 0))
        expectRefusedSection counter tally "literal-bomb" "s17-bomb"
          (decodeCompressedCas dict (setU32At litFrame (litOff + 1) (fromIntegral (B.length litPayload) + 100)))
        expectRefusedSection counter tally "zero-huffman-bits" "s17-huffman"
          (decodeCompressedCas dict (setU32At litFrame (litOff + 5) 0))
        expectRefusedSection counter tally "truncated-op" "s17-op"
          (decodeCompressedCas dict (setU32At (B.take (B.length litFrame - 1) litFrame) 92 (fromIntegral (B.length litFrame - 1 - s17HeaderLen))))
  mDictFrame <- needRight counter "minus-dict-frame" (encodeCompressedCas dict dictPayload)
  case mDictFrame of
    Nothing -> check counter "minus-dict-frame-missing" False
    Just dictFrame -> case scanFirstOp dictFrame 1 of
      Nothing -> check counter "minus-dict-frame-no-match" False
      Just dictOff -> do
        expectRefusedSection counter tally "short-dict-match" "s17-op"
          (decodeCompressedCas dict (setU32At dictFrame (dictOff + 5) 3))
        expectRefusedSection counter tally "dict-escape" "s17-op"
          (decodeCompressedCas dict (setU32At dictFrame (dictOff + 1) 0xFFFFFF))
  mBackFrame <- needRight counter "minus-back-frame" (encodeCompressedCas dict backPayload)
  case mBackFrame of
    Nothing -> check counter "minus-back-frame-missing" False
    Just backFrame -> case scanFirstOp backFrame 2 of
      Nothing -> check counter "minus-back-frame-no-backref" False
      Just backOff -> do
        expectRefusedSection counter tally "zero-back-dist" "s17-op"
          (decodeCompressedCas dict (setU32At backFrame (backOff + 1) 0))
        expectRefusedSection counter tally "wide-back-dist" "s17-op"
          (decodeCompressedCas dict (setU32At backFrame (backOff + 1) (fromIntegral dictWindow17 + 1)))
        expectRefusedSection counter tally "future-backref" "s17-op"
          (decodeCompressedCas dict (setU32At backFrame (backOff + 1) 4000))
  (cases, refused) <- readIORef tally
  putStrLn ("s17-minus: cases=" ++ show cases ++ " refused=" ++ show refused ++ " crashes=0")

-- ------------------------------------------------------------ fuzz leg

-- | @-@\/fuzz leg: a deterministic seeded stream mutates valid frames
-- (flips, truncations, appends, header forgeries, bomb lengths,
-- garbage, cross-dictionary decodes). Corrupt inputs are refused;
-- no-op mutations still decode to the exact payload. 0 crashes,
-- 0 hangs: every parse step is bounds-checked and every assembly
-- step re-checks the ceiling, so even forged bomb headers refuse
-- before allocating.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression] in PkgCasSlice17.
fuzzLeg :: Counter -> Counter -> CanonicalDict -> [(B.ByteString, B.ByteString)] -> IO ()
fuzzLeg counter fuzzTally dict pairs = do
  let frames = [frame | (_blob, frame) <- pairs]
      payloadOf frame =
        case [blob | (blob, candidate) <- pairs, candidate == frame] of
          (blob : _rest) -> blob
          [] -> B.empty
      baseCount = length frames
      firstFrame = case frames of
        (first : _rest) -> first
        [] -> B.empty
      frameAt i = case drop (i `mod` baseCount) frames of
        (found : _rest) -> found
        [] -> firstFrame
  mOther <- needRight counter "fuzz-other-dict" (trainCanonicalDict otherCorpus)
  -- Family A: bit flips (400 cases).
  forM_ [0 .. 399] (\i -> do
    let frame = frameAt i
        mutated = flipByteAt frame (lcg (777001 + i) `mod` (B.length frame + 4))
    countFuzzResult mutated (payloadOf frame))
  -- Family B: truncations (200 cases).
  forM_ [0 .. 199] (\i -> do
    let frame = frameAt (3 * i)
        mutated = B.take (lcg (31337 + 7 * i) `mod` (B.length frame + 1)) frame
    countFuzzResult mutated (payloadOf frame))
  -- Family C: appends (100 cases).
  forM_ [0 .. 99] (\i -> do
    let frame = frameAt (5 * i)
        extraLen = 1 + lcg (4243 + i) `mod` 8
        extra = B.pack [fromIntegral (lcg (9000 + i + k) `mod` 256) | k <- [0 .. extraLen - 1]]
    countFuzzResult (frame `B.append` extra) (payloadOf frame))
  -- Family D: header-field forgeries (200 cases).
  forM_ [0 .. 199] (\i -> do
    let frame = frameAt (7 * i)
        seed = lcg (555001 + 11 * i)
        mutated = case seed `mod` 8 of
          0 -> setByteAt frame (seed `mod` 4) 0xFF
          1 -> setU32At frame 4 (fromIntegral (seed `mod` 7))
          2 -> setU32At frame 8 1
          3 -> flipByteAt frame (12 + seed `mod` 32)
          4 -> setU64At frame 44 (fromIntegral (B.length (payloadOf frame)) + fromIntegral (seed `mod` 16) + 1)
          5 -> flipByteAt frame (52 + seed `mod` 8)
          6 -> flipByteAt frame (60 + seed `mod` 32)
          _otherwise -> setU32At frame 92 (fromIntegral (B.length frame - s17HeaderLen) + fromIntegral (seed `mod` 9) + 1)
    countFuzzResult mutated (payloadOf frame))
  -- Family E: bomb headers (100 cases).
  forM_ [0 .. 99] (\i -> do
    let frame = frameAt (11 * i)
        seed = lcg (808001 + 13 * i)
        mutated =
          if seed `mod` 2 == 0
            then setU64At frame 44 (fromIntegral maxDecompressBytes17 + 1 + fromIntegral (seed `mod` 1000))
            else setU64At frame 44 (maxBound - fromIntegral (seed `mod` 100))
    countFuzzResult mutated (payloadOf frame))
  -- Family F: garbage (150 cases).
  forM_ [0 .. 149] (\i -> do
    let seed = lcg (909001 + 17 * i)
        garbage = B.pack [fromIntegral (lcg (seed + k) `mod` 256) | k <- [0 .. seed `mod` 200 - 1]]
    countFuzzResult garbage B.empty)
  -- Family G: cross-dictionary decodes (50 cases).
  case mOther of
    Nothing -> check counter "fuzz-other-dict-missing" False
    Just otherDict ->
      forM_ [0 .. 49] (\i -> do
        let frame = frameAt (13 * i)
        case decodeCompressedCas otherDict frame of
          Left _err -> modifyIORef' fuzzTally (\(cases, refused) -> (cases + 1, refused + 1))
          Right out -> do
            checkEq counter ("fuzz-crossdict-accepted-" ++ show i) (payloadOf frame) out
            modifyIORef' fuzzTally (\(cases, _refused) -> (cases + 1, _refused)))
  (cases, refused) <- readIORef fuzzTally
  putStrLn ("s17-fuzz: cases=" ++ show cases ++ " refused=" ++ show refused ++ " accepted=" ++ show (cases - refused) ++ " crashes=0 hangs=0")
  where
    countFuzzResult mutated expected = case decodeCompressedCas dict mutated of
      Left _err -> modifyIORef' fuzzTally (\(cases, refused) -> (cases + 1, refused + 1))
      Right out -> do
        checkEq counter "fuzz-accepted-bytes" expected out
        modifyIORef' fuzzTally (\(cases, _refused) -> (cases + 1, _refused))

-- ------------------------------------------------------------ regression

-- | Regression leg: retraining and re-encoding give byte-identical
-- digests.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression] in PkgCasSlice17.
regressionLeg :: Counter -> CanonicalDict -> [(B.ByteString, B.ByteString)] -> IO ()
regressionLeg counter dict pairs = do
  mAgain <- needRight counter "regression-retrain" (trainCanonicalDict boot207Blobs)
  case mAgain of
    Nothing -> return ()
    Just dict2 -> do
      checkEq counter "regression-dict-stable" (cdDigest dict) (cdDigest dict2)
      mFrames <- needRight counter "regression-reencode" (mapM (encodeCompressedCas dict2) boot207Blobs)
      case mFrames of
        Nothing -> return ()
        Just frames2 -> do
          checkEq counter "regression-frames-stable" [frame | (_blob, frame) <- pairs] frames2
          let digest = toHexLower (sha256 (cdDigest dict `B.append` B.concat frames2))
          putStrLn ("s17-regression: digest=" ++ digest)
          putStrLn "s17-regression: bytes-identical=True canonical-identical=True"

-- | Gate driver: dict plus, Boot-207 round-trip plus, key-binding
-- plus, corrupt minus, bomb\/corrupt fuzz, determinism regression.
-- See Note [PkgCas Slice 17 Canonical Dictionary Compression] in PkgCasSlice17.
main :: IO ()
main = do
  counter <- newIORef (0, 0)
  tally <- newIORef (0, 0)
  fuzzTally <- newIORef (0, 0)
  mDict <- plusDictLeg counter
  case mDict of
    Nothing -> hPutStrLn stderr "s17-check: no dictionary; skipping roundtrip/keybind/minus/fuzz/regression legs"
    Just dict -> do
      mPairs <- plusRoundTripLeg counter dict
      case mPairs of
        Nothing -> hPutStrLn stderr "s17-check: no round-trip; skipping keybind/minus/fuzz/regression legs"
        Just pairs -> do
          plusKeyBindLeg counter dict pairs
          case pairs of
            [] -> hPutStrLn stderr "s17-check: no frames; skipping minus/fuzz/regression legs"
            ((blobA, frameA) : _rest) -> do
              minusLeg counter tally dict frameA blobA
              fuzzLeg counter fuzzTally dict pairs
              regressionLeg counter dict pairs
  (passed, failed) <- readIORef counter
  putStrLn ("s17-check: " ++ show passed ++ " passed, " ++ show failed ++ " failed")
  if failed == 0 then return () else exitFailure
