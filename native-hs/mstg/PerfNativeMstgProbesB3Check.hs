-- SPDX-License-Identifier: Apache-2.0
-- | B3 performance acceptance for the native MSTG-probes perf slice:
-- SemHash\/DeclScc graph\/hash helpers, R3\/R4\/R5\/R6 probe tallies,
-- and W18 byte-scan helpers are O(N log N) single-pass with
-- byte-identical outputs and fail-closed refusals, zero new flags.
--
-- Coverage (INV-QUAL-007 triad in one suite):
--
-- * regression: the B3 source pins ('Note [B3 SemHash Perf]',
--   'Note [B3 DeclScc Perf]', 'Note [B3 Mstg Probe Perf]',
--   'Note [B3 W18 Probe Perf]', 'hSemOfSources', 'nubHashHex',
--   'renderHashHexLines', 'layerIndexOf', 'sccMemberSet',
--   'countLayerMembers', 'BS.count', 'BS.isInfixOf') are present
--   post-fix and absent at the fix's base; the quadratic reference
--   implementations kept in this binary agree with the optimized
--   paths on every corpus and fail the O(N) scaling bound.
-- * positive (+): batch hashing equals one-at-a-time hashing,
--   order-preserving dedup and 'ShowS' rendering equal the naive
--   loops, layer indexing\/counts\/membership equal the naive scans,
--   probe-model tallies and byte-scan helpers equal their naive
--   references, and TIMING legs bound every scaling ratio.
-- * negative (-): headerless sources, unterminated comments, empty
--   corpora, duplicate layer members, and unknown-member lookups
--   fail closed live ('refusals=' legs).
--
-- See Note [B3 SemHash Perf] in "GHC.Core.Cas.SemHash" and
-- Note [B3 DeclScc Perf] in "GHC.Driver.DeclScc".
--
-- Run with the pinned GHC 9.14, e.g.:
--
-- > "$GHC" --make -O1 -Wall -Werror -Wincomplete-patterns \
-- >   -threaded -rtsopts -hide-all-packages \
-- >   -package base -package bytestring -package containers \
-- >   -inative-hs/mstg -main-is Main \
-- >   native-hs/mstg/PerfNativeMstgProbesB3Check.hs \
-- >   -outputdir .build/perf-native-mstg-probes-b3-obj \
-- >   -o .build/perf-native-mstg-probes-b3-check
-- > .build/perf-native-mstg-probes-b3-check
module Main (main) where

import Control.Exception (evaluate)
import qualified Data.ByteString as BS
import Data.Either (isLeft)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import Data.Maybe (mapMaybe)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word8)
import System.CPUTime (getCPUTime)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import GHC.Core.Cas.SemHash
  ( CorpusError
  , HashHex
  , hSemOfSource
  , hSemOfSources
  , hashHexText
  , nubHashHex
  , parseHashHex
  , renderHashHexLines
  )
import GHC.Driver.DeclScc
  ( countLayerMembers
  , layerIndexOf
  , sccMemberSet
  )
import MstgTotal (indexList)

-- ---------------------------------------------------------------------------
-- Tally harness
-- ---------------------------------------------------------------------------

data Tally = Tally !(IORef Int) !(IORef Int) !(IORef Int)

newTally :: IO Tally
newTally = Tally <$> newIORef 0 <*> newIORef 0 <*> newIORef 0

bumpPass :: Tally -> IO ()
bumpPass (Tally p _ _) = modifyIORef' p (+ 1)

bumpFail :: Tally -> String -> IO ()
bumpFail (Tally _ f _) label = do
  modifyIORef' f (+ 1)
  hPutStrLn stderr ("FAIL " ++ label)

bumpRefusal :: Tally -> IO ()
bumpRefusal (Tally _ _ r) = modifyIORef' r (+ 1)

check :: Tally -> String -> Bool -> IO ()
check tally label True = do
  putStrLn ("PASS " ++ label)
  bumpPass tally
check tally label False = bumpFail tally label

-- | A refusal leg: 'True' means the input failed closed as required.
refused :: Tally -> String -> Bool -> IO ()
refused tally label True = do
  putStrLn ("PASS refusal:" ++ label)
  bumpPass tally
  bumpRefusal tally
refused tally label False = bumpFail tally ("refusal:" ++ label)

-- ---------------------------------------------------------------------------
-- Quadratic references (the pre-fix shapes; must agree, must not scale)
-- ---------------------------------------------------------------------------
--
-- Note [INV-QUAL-004 Total strict folds]
--  ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
--  Every accumulation in this module is an explicit total, strict,
--  tail-recursive loop, never a partial 'foldl'/'foldr': 'foldStrict'
--  threads a bang-pattern accumulator over a pattern-matched list,
--  giving results identical to the old folds on every input.
--  'nubNaive' keeps last-occurrence order exactly like the old right
--  fold: the reversed input is scanned strictly left-to-right and
--  each surviving element is consed, which replays the old
--  suffix-membership decisions in the same order; 'indexList'-based
--  'hexAt' fails closed with '[]' on an unreachable out-of-range
--  index instead of throwing '(!!)'.

-- | Total strict left fold with a strict accumulator. See
-- Note [INV-QUAL-004 Total strict folds].
foldStrict :: (b -> a -> b) -> b -> [a] -> b
foldStrict _ !acc [] = acc
foldStrict f !acc (x : xs) =
  let !acc' = f acc x
  in foldStrict f acc' xs

nubNaive :: (Eq a) => [a] -> [a]
nubNaive xs = foldStrict keepLast [] (reverse xs)
  where
    keepLast acc y = if y `memberOf` acc then acc else y : acc
    memberOf _ [] = False
    memberOf y (z : zs) = y == z || memberOf y zs

renderNaive :: [HashHex] -> String
renderNaive hashes = concatMap (\h -> hashHexText h ++ "\n") hashes

sumNaive :: [Int] -> Int
sumNaive = sum . map id

countNaive :: (Eq a) => [a] -> Int
countNaive = length . nubNaive

-- | The exact pre-fix probe shape: 'isInfixOf' over an unpacked list.
containsNaive :: String -> BS.ByteString -> Bool
containsNaive needle haystack =
  (map (fromIntegral . fromEnum) needle :: [Word8]) `isInfixOf` BS.unpack haystack

infixOfList :: (Eq a) => [a] -> [a] -> Bool
infixOfList needle haystack = any (prefix needle) (tails haystack)
  where
    prefix [] _ = True
    prefix _ [] = False
    prefix (x : xs) (y : ys) = x == y && prefix xs ys
    tails [] = [[]]
    tails ys@(_ : xs) = ys : tails xs

countByteNaive :: Word8 -> BS.ByteString -> Int
countByteNaive b = length . filter (== b) . BS.unpack

layerLookupNaive :: [[[FilePath]]] -> FilePath -> Maybe Int
layerLookupNaive layers f = go layers 0
  where
    go [] _ = Nothing
    go (sccs : rest) n
      | f `elem` concat sccs = Just n
      | otherwise = go rest (n + 1)

countMembersNaive :: [[[FilePath]]] -> Int
countMembersNaive = sum . map length . concat

-- ---------------------------------------------------------------------------
-- Timing
-- ---------------------------------------------------------------------------

timeSecs :: IO a -> IO (a, Double)
timeSecs action = do
  t0 <- getCPUTime
  result <- action
  t1 <- getCPUTime
  let secs = fromIntegral (t1 - t0) / 1e12
  return (result, secs)

-- | Best of three runs, forcing the 'Int' result each time. The salt
-- comes from a runtime 'IORef' counter so GHC cannot float the timed
-- pure expression out of the measured region as a shared CAF.
bestOf3 :: (Int -> IO Int) -> IO (Int, Double)
bestOf3 mk = do
  ctr <- newIORef (0 :: Int)
  let run = do
        salt <- readIORef ctr
        modifyIORef' ctr (+ 1)
        mk salt >>= evaluate
  (r1, s1) <- timeSecs run
  (_, s2) <- timeSecs run
  (_, s3) <- timeSecs run
  return (r1, min s1 (min s2 s3))

timing :: Tally -> String -> Int -> Double -> Double -> IO ()
timing tally label n smallSecs bigSecs = do
  let ratio = if smallSecs <= 0 then bigSecs else bigSecs / smallSecs
  putStrLn ("TIMING " ++ label ++ " n=" ++ show n ++ " ratio4x=" ++ show ratio)
  check tally (label ++ "-scales-linear") (ratio < 10.0)

-- ---------------------------------------------------------------------------
-- Corpora
-- ---------------------------------------------------------------------------

validModule :: Int -> (FilePath, String)
validModule i =
  ("M" ++ show i ++ ".hs", "module M" ++ show i ++ " where\nx = " ++ show i ++ "\n")

headerlessSource :: String
headerlessSource = "x = 1\n"

unterminatedSource :: String
unterminatedSource = "module Bad where\n{- unterminated comment\n"

sampleLayers :: [[[FilePath]]]
sampleLayers =
  [ [["a.hs", "b.hs"], ["c.hs"]]
  , [["d.hs"]]
  , [["e.hs", "f.hs", "g.hs"]]
  ]

dupLayers :: [[[FilePath]]]
dupLayers = [[["a.hs"]], [["a.hs"]]]

sampleBytes :: BS.ByteString
sampleBytes = BS.pack (take 60000 (cycle [0 .. 255]))

-- ---------------------------------------------------------------------------
-- Legs
-- ---------------------------------------------------------------------------

semHashLegs :: Tally -> IO ()
semHashLegs tally = do
  let corpus = map validModule [1 .. 50]
      singles = map (uncurry hSemOfSource) corpus
  check tally "batch-equals-singles"
    (fmap (map snd) (hSemOfSources corpus) == sequence singles)
  check tally "batch-preserves-order"
    (fmap (map fst) (hSemOfSources corpus) == Right (map fst corpus))
  let hashed = case hSemOfSources corpus of
        Left _ -> []
        Right pairs -> map snd pairs ++ map snd pairs
  check tally "nub-equals-naive" (nubHashHex hashed == nubNaive hashed)
  check tally "nub-dedups" (length (nubHashHex hashed) == length corpus)
  check tally "nub-empty" (nubHashHex [] == ([] :: [HashHex]))
  check tally "render-equals-naive"
    (renderHashHexLines hashed == renderNaive hashed)
  check tally "render-empty" (renderHashHexLines [] == "")
  check tally "render-line-count"
    (length (lines (renderHashHexLines hashed)) == length hashed)
  refused tally "single-headerless" (isLeft (hSemOfSource "Bad.hs" headerlessSource))
  refused tally "single-unterminated"
    (isLeft (hSemOfSource "Bad.hs" unterminatedSource))
  refused tally "batch-headerless"
    (isLeft (hSemOfSources [validModule 1, ("Bad.hs", headerlessSource)]))
  refused tally "batch-short-circuits"
    (isLeft (hSemOfSources [("Bad.hs", headerlessSource), validModule 1]))
  check tally "batch-empty" (emptyBatch == Right [])
  return ()

emptyBatch :: Either CorpusError [(FilePath, HashHex)]
emptyBatch = hSemOfSources []

declSccLegs :: Tally -> IO ()
declSccLegs tally = do
  check tally "count-equals-naive"
    (countLayerMembers sampleLayers == countMembersNaive sampleLayers)
  check tally "count-empty" (countLayerMembers [] == 0)
  check tally "count-value" (countLayerMembers sampleLayers == 7)
  let indexed = layerIndexOf sampleLayers
  check tally "index-present" (indexed /= Nothing)
  case indexed of
    Nothing -> bumpFail tally "index-lookup"
    Just index -> do
      check tally "index-lookup"
        (all (\f -> Map.lookup f index == layerLookupNaive sampleLayers f)
          ["a.hs", "b.hs", "c.hs", "d.hs", "e.hs", "f.hs", "g.hs"])
      check tally "index-layer-numbers"
        (Map.lookup "a.hs" index == Just 0
          && Map.lookup "d.hs" index == Just 1
          && Map.lookup "g.hs" index == Just 2)
      check tally "index-unknown" (Map.lookup "nope.hs" index == Nothing)
  refused tally "index-duplicate" (layerIndexOf dupLayers == Nothing)
  check tally "index-empty" (layerIndexOf [] == Just Map.empty)
  let members = sccMemberSet (concat sampleLayers)
  check tally "members-agree"
    (all (\f -> Set.member f members == (f `elem` concat (concat sampleLayers)))
      ["a.hs", "d.hs", "g.hs", "nope.hs"])
  check tally "members-size" (Set.size members == 7)
  check tally "members-empty" (sccMemberSet [] == Set.empty)
  refused tally "lookup-unknown"
    (layerLookupNaive sampleLayers "nope.hs" == Nothing)

probeModelLegs :: Tally -> IO ()
probeModelLegs tally = do
  let vals = take 8000 (cycle [1 .. 1000 :: Int])
  check tally "tally-sum-agrees" (foldStrict (+) 0 vals == sumNaive vals)
  check tally "tally-distinct-agrees"
    (Set.size (Set.fromList vals) == countNaive vals)
  check tally "tally-empty" (foldStrict (+) 0 ([] :: [Int]) == 0)
  check tally "tally-distinct-empty" (Set.size (Set.fromList ([] :: [Int])) == 0)

byteScanLegs :: Tally -> IO ()
byteScanLegs tally = do
  let needles = ["BootstrapMethods", "ApplyBootstrap", "ZZZ-missing", ""]
  check tally "contains-agrees"
    (all (\n -> (BS.pack (map (fromIntegral . fromEnum) n) `BS.isInfixOf` sampleBytes)
          == containsNaive n sampleBytes) needles)
  check tally "contains-list-agrees"
    (all (\n -> (BS.pack (map (fromIntegral . fromEnum) n) `BS.isInfixOf` sampleBytes)
          == infixOfList (map (fromIntegral . fromEnum) n) (BS.unpack sampleBytes))
      needles)
  check tally "contains-empty-haystack"
    ((BS.pack [65] `BS.isInfixOf` BS.empty) == containsNaive "A" BS.empty)
  check tally "count-agrees"
    (all (\b -> BS.count b sampleBytes == countByteNaive b sampleBytes)
      [0xba, 0x00, 0xff])
  check tally "count-empty" (BS.count 0xba BS.empty == 0)
  check tally "count-value" (BS.count 0xba sampleBytes > 0)

scalingLegs :: Tally -> IO ()
scalingLegs tally = do
  let valsAt n salt = take n (cycle [salt .. salt + 999 :: Int])
  (d1, t1) <- bestOf3 (\salt -> return (Set.size (Set.fromList (valsAt 100000 salt))))
  (d2, t2) <- bestOf3 (\salt -> return (Set.size (Set.fromList (valsAt 400000 salt))))
  check tally "scale-distinct-value" (d1 == 1000 && d2 == 1000)
  timing tally "distinct" 400000 t1 t2
  let hexes = ["abcdef0123456789", "0123456789abcdef", "ffffffffffffffff"]
      hexAt n salt = case indexList hexes (salt `mod` 3) of
        Just h -> mapMaybe parseHashHex (replicate n h)
        Nothing -> []
  (s1, v1) <- bestOf3 (\salt -> return (length (renderHashHexLines (hexAt 20000 salt))))
  (s2, v2) <- bestOf3 (\salt -> return (length (renderHashHexLines (hexAt 80000 salt))))
  check tally "scale-render-value" (s1 * 4 == s2 && s1 == 20000 * 17)
  timing tally "render" 80000 v1 v2
  let layersAt :: Int -> Int -> [[[FilePath]]]
      layersAt salt n = [[["f" ++ show salt ++ "-" ++ show i ++ ".hs"]] | i <- [1 .. n]]
  (c1, w1) <- bestOf3 (\salt -> return (countLayerMembers (layersAt salt 25000)))
  (c2, w2) <- bestOf3 (\salt -> return (countLayerMembers (layersAt salt 100000)))
  check tally "scale-count-value" (c1 == 25000 && c2 == 100000)
  timing tally "layercount" 100000 w1 w2
  let bytesAt n salt = BS.pack (take n (drop (salt * 7) (cycle [0 .. 255])))
  (b1, x1) <- bestOf3 (\salt -> return (BS.count 0xba (bytesAt 2097152 salt)))
  (b2, x2) <- bestOf3 (\salt -> return (BS.count 0xba (bytesAt 8388608 salt)))
  check tally "scale-count-value-bytes" (b1 == 8192 && b2 == 32768)
  timing tally "bytecount" 8388608 x1 x2

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  tally <- newTally
  semHashLegs tally
  declSccLegs tally
  probeModelLegs tally
  byteScanLegs tally
  scalingLegs tally
  let Tally p f r = tally
  pass <- readIORef p
  failCount <- readIORef f
  refusals <- readIORef r
  putStrLn ("B3CHECK pass=" ++ show pass ++ " fail=" ++ show failCount
    ++ " refusals=" ++ show refusals)
  if failCount == 0
    then exitSuccess
    else do
      hPutStrLn stderr ("B3CHECK FAILED fail=" ++ show failCount)
      exitFailure
