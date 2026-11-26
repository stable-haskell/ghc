-- SPDX-License-Identifier: Apache-2.0
-- | Corpus round-trip + edit-script commutation fuzz for 'GreenCst'.
--
-- Walks @native-hs/@ and @benchmarks/suite/@ from the process CWD,
-- collecting @*.hs@ files with 'System.Directory' and 'System.FilePath'
-- only, reads each file as UTF-8, and checks two properties with @0@
-- divergences allowed:
--
-- * Round-trip: @renderGreenCst (chunkModule [] content) == content@
--   for 200+ files. Files where @unlines (lines content) /= content@
--   are skipped and counted (see Note [Round-Trip Scope]).
-- * Metamorphic commutation: @>= 500@ deterministic LCG-seeded
--   small-span edits (replace \/ delete \/ insert from the file's own
--   lines) must satisfy @fst (applyEdit doc sl el newLines)@ equals a
--   fresh @chunkModule [] (unlines newFull)@ on the chunk projection
--   @(chunkKey, tokText spine, chunkEntry, chunkExit)@, with equal
--   renders (see Note [Commutation Projection]).
--
-- Reports files-checked \/ edits-run \/ skips; 'exitFailure' on any
-- divergence, 'exitSuccess' otherwise.
module Main (main) where

import Control.Exception (SomeException, evaluate, try)
import Data.List (sort)
import Data.Word (Word32)
import System.Directory (doesDirectoryExist, listDirectory)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>), takeExtension)
import System.IO (IOMode (ReadMode), hClose, hGetContents, hSetEncoding,
                  openFile, utf8)

import GreenCst (Checkpoint, ModuleDoc, applyEdit, chunkEntry, chunkExit,
                 chunkKey, chunkModule, chunkToks, docChunks, renderGreenCst,
                 tokText)

-- Note [Deterministic Corpus Fuzz]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Every edit derives from one fixed LCG seed ('fuzzSeed0'): the seed
-- threading is pure, the file order is sorted, and the per-file edit
-- count depends only on the corpus size, so a rerun from the same CWD
-- replays the identical edit script. The initial seed is printed at
-- startup and the per-edit seed with every divergence, so a failure is
-- reproducible from the log alone.

-- Note [Round-Trip Scope]
-- ~~~~~~~~~~~~~~~~~~~~~~~
-- 'renderGreenCst' is @unlines . docLines@ and 'chunkModule' stores
-- @lines content@, so the round-trip holds exactly when
-- @unlines (lines content) == content@. Files violating that identity
-- (e.g. a missing trailing newline) cannot round-trip through a line
-- vector by construction; they are skipped and counted, never failed.

-- Note [Commutation Projection]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- An incremental repair is observationally a fresh chunk when the chunk
-- projection @(chunkKey, tokText spine, chunkEntry, chunkExit)@ agrees
-- with @chunkModule [] (unlines newFull)@ and the renders agree. Key
-- equality alone is too weak (stale token spines would pass); hash
-- equality alone is too strong (it would tie the check to one hash
-- function rather than to observable repair behaviour).

-- | Fixed LCG seed: reruns replay the identical edit script.
-- See Note [Deterministic Corpus Fuzz].
fuzzSeed0 :: Word32
fuzzSeed0 = 0xC5018F3B

-- | One LCG step (32-bit wrapping arithmetic).
-- See Note [Deterministic Corpus Fuzz].
lcgNext :: Word32 -> Word32
lcgNext s = s * 1664525 + 1013904223

-- | Draw a value in @[0, n)@ from the threaded seed.
-- See Note [Deterministic Corpus Fuzz].
drawBelow :: Word32 -> Int -> (Word32, Int)
drawBelow s n
  | n <= 0 = (lcgNext s, 0)
  | otherwise =
      let s' = lcgNext s
      in (s', fromIntegral (s' `mod` fromIntegral n))

-- | Collect @*.hs@ files under a root, sorted for determinism.
collectHs :: FilePath -> IO [FilePath]
collectHs root = do
  exists <- doesDirectoryExist root
  if not exists
    then return []
    else go root
  where
    go dir = do
      entries <- listDirectory dir
      let paths = sort [dir </> e | e <- entries]
      fmap concat (mapM visit paths)
    visit p = do
      isDir <- doesDirectoryExist p
      if isDir
        then go p
        else return [p | takeExtension p == ".hs"]

-- | Read a file strictly as UTF-8. 'Left' carries the IO\/decoding error.
readUtf8 :: FilePath -> IO (Either String String)
readUtf8 p = do
  r <- try readIt :: IO (Either SomeException String)
  case r of
    Left e -> return (Left (show e))
    Right s -> return (Right s)
  where
    readIt :: IO String
    readIt = do
      h <- openFile p ReadMode
      hSetEncoding h utf8
      s <- hGetContents h
      _ <- evaluate (length s)
      hClose h
      return s

-- | Round-trip one file: 'Right (Just content)' passed (content kept
-- for the edit phase), 'Right Nothing' skipped (see Note
-- [Round-Trip Scope]), 'Left' diverged or unreadable.
checkRoundTrip :: FilePath -> IO (Either String (Maybe String))
checkRoundTrip p = do
  er <- readUtf8 p
  case er of
    Left e -> do
      putStrLn ("[DIVERGE read] " ++ p ++ ": " ++ e)
      return (Left ("unreadable " ++ p))
    Right content ->
      if unlines (lines content) /= content
        then return (Right Nothing)
        else do
          let doc = chunkModule [] content
          if renderGreenCst doc == content
            then return (Right (Just content))
            else do
              putStrLn ("[DIVERGE roundtrip] " ++ p)
              return (Left ("round-trip mismatch " ++ p))

-- | Contents of files that passed the round-trip, in corpus order.
passedContents :: [(FilePath, Either String (Maybe String))]
               -> [(FilePath, String)]
passedContents [] = []
passedContents ((p, Right (Just c)) : rest) = (p, c) : passedContents rest
passedContents (_ : rest) = passedContents rest

-- | Synthesize one small-span edit from the threaded seed, using only
-- the file's own lines as payload. kinds 0\/1\/2 are replace \/ delete
-- \/ insert. 'Nothing' for an empty file.
-- See Note [Deterministic Corpus Fuzz].
synthEdit :: Word32 -> [String] -> (Word32, Maybe (Int, Int, [String]))
synthEdit s ls = case ls of
  [] -> (s, Nothing)
  _ : _ ->
    let n = length ls
        (s1, sl0) = drawBelow s n
        (s2, kind) = drawBelow s1 3
        (s3, spanL) = drawBelow s2 3
        (s4, srcOff) = drawBelow s3 n
        (s5, payL) = drawBelow s4 2
        sl = sl0 + 1
        payload k = take k (drop srcOff ls ++ ls)
    in case kind of
         0 -> let el = min (n + 1) (sl + 1 + spanL)
              in (s5, Just (sl, el, payload (payL + 1)))
         1 -> let el = min (n + 1) (sl + 1 + spanL)
              in (s5, Just (sl, el, []))
         _ -> (s5, Just (sl, sl, payload (payL + 1)))

-- | Chunk projection compared for commutation.
-- See Note [Commutation Projection].
projDoc :: ModuleDoc -> [(String, [String], Checkpoint, Checkpoint)]
projDoc doc =
  [(chunkKey c, map tokText (chunkToks c), chunkEntry c, chunkExit c)
  | c <- docChunks doc]

-- | Check one edit for commutation; returns 1 on divergence, 0 on
-- agreement. Prints the per-edit seed on divergence.
-- See Note [Deterministic Corpus Fuzz].
checkEdit :: FilePath -> String -> Word32 -> (Int, Int, [String]) -> IO Int
checkEdit p content editSeed (sl, el, newLs) =
  let ls = lines content
      doc = chunkModule [] content
      (doc2, _) = applyEdit doc sl el newLs
      newFull = take (sl - 1) ls ++ newLs ++ drop (el - 1) ls
      fresh = chunkModule [] (unlines newFull)
  in if projDoc doc2 == projDoc fresh
        && renderGreenCst doc2 == renderGreenCst fresh
       then return 0
       else do
         putStrLn ("[DIVERGE commute] " ++ p
                   ++ " seed=" ++ show editSeed
                   ++ " span=(" ++ show sl ++ "," ++ show el ++ ")"
                   ++ " payload=" ++ show newLs)
         putStrLn (firstDiff (projDoc doc2) (projDoc fresh)
                   ++ " renderEq="
                   ++ show (renderGreenCst doc2 == renderGreenCst fresh))
         return 1

-- | First position where two chunk projections disagree, with a
-- field-level breakdown (truncated token spines).
firstDiff :: [(String, [String], Checkpoint, Checkpoint)]
          -> [(String, [String], Checkpoint, Checkpoint)] -> String
firstDiff xs ys = case firstDiffAt 0 xs ys of
  Nothing -> "  len " ++ show (length xs) ++ " vs " ++ show (length ys)
  Just s -> s
  where
    firstDiffAt :: Int -> [(String, [String], Checkpoint, Checkpoint)]
                -> [(String, [String], Checkpoint, Checkpoint)] -> Maybe String
    firstDiffAt _ [] [] = Nothing
    firstDiffAt i _ [] = Just ("  extra-incr@" ++ show i)
    firstDiffAt i [] _ = Just ("  extra-fresh@" ++ show i)
    firstDiffAt i ((k1, t1, e1, x1) : r1) ((k2, t2, e2, x2) : r2)
      | (k1, t1, e1, x1) == (k2, t2, e2, x2) = firstDiffAt (i + 1) r1 r2
      | otherwise = Just ("  chunk@" ++ show i
          ++ " key " ++ show k1 ++ " vs " ++ show k2
          ++ " toksEq=" ++ show (t1 == t2)
          ++ " entryEq=" ++ show (e1 == e2)
          ++ " exitEq=" ++ show (x1 == x2)
          ++ " incrToks=" ++ show (take 12 t1)
          ++ " freshToks=" ++ show (take 12 t2)
          ++ " incrEntry=" ++ show e1 ++ " freshEntry=" ++ show e2
          ++ " incrExit=" ++ show x1 ++ " freshExit=" ++ show x2)

-- | Run @k@ seeded edits for one file's content; returns
-- @(seed', divergences, ran)@.
runFileEdits :: Word32 -> FilePath -> String -> Int -> IO (Word32, Int, Int)
runFileEdits s _ _ k
  | k <= 0 = return (s, 0, 0)
runFileEdits s p content k =
  case synthEdit s (lines content) of
    (s', Nothing) -> return (s', 0, 0)
    (s', Just e) -> do
      d <- checkEdit p content s' e
      (s'', dRest, rRest) <- runFileEdits s' p content (k - 1)
      return (s'', d + dRest, 1 + rRest)

-- | Run the edit phase over the whole corpus; returns @(ran, failed)@.
runAllEdits :: Word32 -> [(FilePath, String)] -> Int -> IO (Int, Int)
runAllEdits _ [] _ = return (0, 0)
runAllEdits s ((p, c) : rest) k = do
  (s', d, r) <- runFileEdits s p c k
  (rRest, dRest) <- runAllEdits s' rest k
  return (r + rRest, d + dRest)

main :: IO ()
main = do
  putStrLn ("fuzz seed: " ++ show fuzzSeed0)
  native <- collectHs "native-hs"
  suite <- collectHs "benchmarks/suite"
  let files = sort (native ++ suite)
  putStrLn ("corpus files found: " ++ show (length files))
  rtResults <- mapM checkRoundTrip files
  let (passed, skipped, rtFailed) = foldl' tally (0 :: Int, 0 :: Int, 0 :: Int) rtResults
      tally (a, b, c) r = case r of
        Right (Just _) -> (a + 1, b, c)
        Right Nothing -> (a, b + 1, c)
        Left _ -> (a, b, c + 1)
      good = passedContents (zip files rtResults)
      nGood = length good
      perFile = if nGood <= 0 then 0 else (500 + nGood - 1) `div` nGood
  (ran, editFailed) <- runAllEdits fuzzSeed0 good perFile
  putStrLn ("files-checked: " ++ show passed)
  putStrLn ("edits-run: " ++ show ran)
  putStrLn ("skips: " ++ show skipped)
  putStrLn ("divergences: " ++ show (rtFailed + editFailed))
  if rtFailed == 0 && editFailed == 0 && passed >= 200 && ran >= 500
    then do
      putStrLn "GreenCstCorpusFuzzCheck: PASS"
      exitSuccess
    else do
      putStrLn "GreenCstCorpusFuzzCheck: FAIL"
      exitFailure
