{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 5 family 3: binary-protocol-codec (Layer 1).
-- Continuation-passing Data.Binary.Get / Data.Binary.Put round-trip
-- workload over nested typed wire-protocol records: Word64/Int32 varints,
-- 32-byte hashes, Map headers, and Seq frames. Decoding runs through
-- runGetIncremental fed in fixed-size chunks to exercise Get continuations.
module Main (main) where

import BenchmarkHarness (Params (..), maskResult, mix, runBenchmark)
import qualified Data.Binary.Get as G
import qualified Data.Binary.Put as P
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Int (Int32)
import qualified Data.Map.Strict as Map
import Data.Sequence (Seq)
import qualified Data.Sequence as Seq
import Data.Word (Word64)
import Tier5Util (readInt)

data Msg = Msg
  { mId :: !Word64
  , mTs :: !Int32
  , mHash :: !BS.ByteString -- 32 bytes
  , mHeaders :: !(Map.Map Word64 Word64)
  , mFrames :: !(Seq BS.ByteString)
  } deriving (Eq, Show)

nextRnd :: Word64 -> Word64
nextRnd s = 6364136223846793005 * s + 1442695040888963407

genBytes :: Int -> Word64 -> (BS.ByteString, Word64)
genBytes n s = (BS.pack (go n s), step n s)
  where
    go 0 _ = []
    go k s1 = fromIntegral (s1 `mod` 251) : go (k - 1) (nextRnd s1)
    step 0 s1 = s1
    step k s1 = step (k - 1) (nextRnd s1)

genMsg :: Word64 -> (Msg, Word64)
genMsg s0 =
  let i = s0
      (t, s1) = (fromIntegral (s0 `mod` 1000000) - 500000, nextRnd s0)
      (h, s2) = genBytes 32 s1
      (nH, s3) = (fromIntegral (s2 `mod` 4) :: Int, nextRnd s2)
      (hdrs, s4) = goH nH s3 Map.empty
      goH :: Int -> Word64 -> Map.Map Word64 Word64 -> (Map.Map Word64 Word64, Word64)
      goH 0 s m = (m, s)
      goH k s m =
        let kk = s `mod` 100
            vv = nextRnd s `mod` 1000000
         in goH (k - 1) (nextRnd (nextRnd s)) (Map.insert kk vv m)
      (nF, s5) = (fromIntegral (s4 `mod` 3) + 1 :: Int, nextRnd s4)
      (frs, s6) = goF nF s5 Seq.empty
      goF :: Int -> Word64 -> Seq BS.ByteString -> (Seq BS.ByteString, Word64)
      goF 0 s q = (q, s)
      goF k s q =
        let (b, s1a) = genBytes (fromIntegral (s `mod` 16) + 1) s
         in goF (k - 1) (nextRnd s1a) (q Seq.|> b)
   in (Msg i (t :: Int32) h hdrs frs, nextRnd s6)

genMsgs :: Int -> Word64 -> [Msg]
genMsgs n seed = go n (seed * 2654435761 + 1) []
  where
    go 0 _ acc = reverse acc
    go k s acc = let (m, s1) = genMsg s in go (k - 1) s1 (m : acc)

-- Unsigned LEB128 varints.
putVar64 :: Word64 -> P.Put
putVar64 w
  | w < 128 = P.putWord8 (fromIntegral w)
  | otherwise = P.putWord8 (fromIntegral (w `mod` 128) + 128) >> putVar64 (w `div` 128)

getVar64 :: G.Get Word64
getVar64 = go (0 :: Int) 0
  where
    go :: Int -> Word64 -> G.Get Word64
    go shift acc = do
      b <- G.getWord8
      let acc1 = acc + (fromIntegral (b `mod` 128) * (2 ^ shift))
      if b < 128 then pure acc1 else go (shift + 7) acc1

putMsg :: Msg -> P.Put
putMsg (Msg i t h hdrs frs) = do
  putVar64 i
  P.putInt32be t
  P.putByteString h
  putVar64 (fromIntegral (Map.size hdrs))
  mapM_ (\(k, v) -> putVar64 k >> putVar64 v) (Map.toList hdrs)
  putVar64 (fromIntegral (Seq.length frs))
  mapM_ (\f -> putVar64 (fromIntegral (BS.length f)) >> P.putByteString f) frs

getMsg :: G.Get Msg
getMsg = do
  i <- getVar64
  t <- G.getInt32be
  h <- G.getByteString 32
  nH <- getVar64
  hdrs <- goH (fromIntegral nH) Map.empty
  nF <- getVar64
  frs <- goF (fromIntegral nF) Seq.empty
  pure (Msg i t h hdrs frs)
  where
    goH :: Int -> Map.Map Word64 Word64 -> G.Get (Map.Map Word64 Word64)
    goH 0 m = pure m
    goH k m = do
      kk <- getVar64
      vv <- getVar64
      goH (k - 1) (Map.insert kk vv m)
    goF :: Int -> Seq BS.ByteString -> G.Get (Seq BS.ByteString)
    goF 0 q = pure q
    goF k q = do
      n <- getVar64
      b <- G.getByteString (fromIntegral n)
      goF (k - 1) (q Seq.|> b)

getMsgs :: Int -> G.Get [Msg]
getMsgs n = go n []
  where
    go 0 acc = pure (reverse acc)
    go k acc = do
      m <- getMsg
      go (k - 1) (m : acc)

-- Drive the Get continuation with fixed-size strict chunks.
runIncremental :: G.Get [Msg] -> BS.ByteString -> [Msg]
runIncremental getter bs = feed (G.runGetIncremental getter) (chunks bs)
  where
    chunkSize = 4096
    chunks b
      | BS.null b = []
      | otherwise = let (c, r) = BS.splitAt chunkSize b in c : chunks r
    feed (G.Done _ _ x) _ = x
    feed (G.Fail _ _ e) _ = error ("binary-protocol-codec: decode failed: " ++ e)
    feed (G.Partial k) [] = feed (k Nothing) []
    feed (G.Partial k) (c : cs) = feed (k (Just c)) cs

kernel :: Int -> Int -> Int
kernel n seed =
  let msgs = genMsgs n (fromIntegral seed)
      bytes = BL.toStrict (P.runPut (mapM_ putMsg msgs))
      back = runIncremental (getMsgs n) bytes
   in if back /= msgs
        then error "binary-protocol-codec: round-trip structural mismatch"
        else
          let digest = foldl' (\a m -> mix (mix a (fromIntegral (mId m))) (BS.length (mHash m))) 0 msgs
           in fromIntegral (maskResult (mix digest (fromIntegral (BS.length bytes))))

getParam :: Params -> String -> Int -> Int -> Int
getParam p name full smoke =
  case lookup name (pExtra p) of
    Just v -> readInt v
    Nothing ->
      if lookup "smoke" (pExtra p) == Just "true" then smoke else full

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let n = getParam params "records" 100000 1000
      !_ = n
  pure (\seed -> pure $! kernel n seed)

main :: IO ()
main = runBenchmark "binary-protocol-codec" prepare
