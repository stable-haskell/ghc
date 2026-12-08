{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Corpus round-trip + edit-script commutation fuzz + corrupt-input
-- refusal for 'GreenCst'.
--
-- Walks @frontend/src/@, @native-hs/@ and @benchmarks/suite/@ from the
-- process CWD, collecting @*.hs@ files, reads each file as UTF-8, and
-- checks three properties with @0@ divergences allowed:
--
-- * Round-trip: @renderGreenCst (chunkModule [] content) == content@
--   for 200+ files. Files where @unlines (lines content) /= content@
--   are skipped and counted (See Note [Round-Trip Scope]).
-- * Metamorphic commutation: deterministic LCG-seeded edits across
--   eight classes (See Note [Edit Classes]) must satisfy
--   @fst (applyEdit doc sl el newLines)@ equals a fresh
--   @chunkModule [] (unlines newFull)@ on the chunk projection
--   @(chunkKey, tokText spine, chunkEntry, chunkExit)@, with equal
--   renders (See Note [Commutation Projection]).
-- * Corrupt refusal (See Note [Corrupt Refusal]): truncated, malformed
--   and out-of-range inputs terminate deterministically (same input
--   twice gives the same projection and render) and still commute with
--   a fresh parse; panics and hangs count as divergences.
--
-- Every potentially diverging evaluation runs under a 'System.Timeout'
-- bound with caught exceptions, so a panic or hang is reported as a
-- divergence line, never as an escaped exception or a stuck run.
-- Reports files-checked \/ edits-run \/ per-class counts \/
-- corrupt-checks \/ skips; 'exitFailure' on any divergence,
-- 'exitSuccess' otherwise.
module Main (main) where

import Control.Exception (SomeException, evaluate, try)
import Data.List (sort)
import Data.Word (Word32)
import System.Directory (doesDirectoryExist, listDirectory)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>), takeExtension)
import System.IO (IOMode (ReadMode), hClose, hGetContents, hSetEncoding,
                  openFile, utf8)
import System.Timeout (timeout)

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

-- Note [Edit Classes]
-- ~~~~~~~~~~~~~~~~~~~
-- 'synthEdit' draws one of eight classes from the threaded seed, so the
-- corpus exercises lexer modes that span-only edits miss: 'single-char'
-- mutates one character inside a line (substitute \/ delete \/ insert);
-- 'comment' inserts line and block comments; 'pragma' inserts @INLINE@
-- and @LINE@ pragmas (coordinate rewrites); 'unicode' inserts non-ASCII
-- comment and string payloads; 'eof' appends or truncates at end of
-- file. Every class funnels into the same @(sl, el, newLines)@ span
-- form checked by 'checkEdit' (See Note [Commutation Projection]).

-- Note [Corrupt Refusal]
-- ~~~~~~~~~~~~~~~~~~~~~~
-- 'corruptCases' (truncated strings, unterminated comments\/pragmas\/
-- islands, stray closers, NUL bytes, surrogate code points, empty and
-- newline-less inputs) plus out-of-range spans (@sl = 0@, @el < sl@,
-- gigaline numbers) must fail closed: each case runs twice and must
-- terminate with identical projections and renders both times, and the
-- incremental result must still commute with a fresh parse. Any panic,
-- hang (See Note [Deterministic Corpus Fuzz]), or nondeterminism is a
-- divergence, never a skip.

-- | Fixed LCG seed: reruns replay the identical edit script.
-- See Note [Deterministic Corpus Fuzz].
fuzzSeed0 :: Word32
fuzzSeed0 = 0xC5018F3B

-- | One LCG step (32-bit wrapping arithmetic).
-- See Note [Deterministic Corpus Fuzz].
lcgNext :: Word32 -> Word32
lcgNext s = s * 1664525 + 1013904223

-- Note [High-Bit Draws]
-- ~~~~~~~~~~~~~~~~~~~~~
-- 'drawBelow' samples bits 16..31 of the LCG state, never the low bits:
-- the low @k@ bits of a power-of-two-modulus LCG cycle with period at
-- most @2^k@, so @mod 8@ sampling would lock onto one class whenever a
-- class body consumes a multiple of 8 draws (the single-char body
-- consumes exactly 8). High-bit sampling keeps the eight edit classes
-- (See Note [Edit Classes]) uniformly covered.

-- | Draw a value in @[0, n)@ from the threaded seed, sampling the high
-- bits of the LCG state (See Note [High-Bit Draws]).
-- See Note [Deterministic Corpus Fuzz].
drawBelow :: Word32 -> Int -> (Word32, Int)
drawBelow s n
  | n <= 0 = (lcgNext s, 0)
  | otherwise =
      let s' = lcgNext s
      in (s', fromIntegral ((s' `div` 65536) `mod` fromIntegral n))

-- | Per-evaluation wall bound (microseconds): a panic or hang is a
-- divergence, never an escaped exception or a stuck run.
-- See Note [Corrupt Refusal].
evalBudget :: Int
evalBudget = 10000000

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

-- | Total list index: 'Nothing' outside the slice.
atIdx :: [a] -> Int -> Maybe a
atIdx [] _ = Nothing
atIdx (x : xs) n
  | n <= 0 = Just x
  | otherwise = atIdx xs (n - 1)

-- | Total single-element replacement.
replaceAt :: [a] -> Int -> a -> [a]
replaceAt [] _ _ = []
replaceAt (x : xs) n v
  | n <= 0 = v : xs
  | otherwise = x : replaceAt xs (n - 1) v

-- | Total single-element deletion.
removeAt :: [a] -> Int -> [a]
removeAt [] _ = []
removeAt (x : xs) n
  | n <= 0 = xs
  | otherwise = x : removeAt xs (n - 1)

-- | Total single-element insertion.
insertAt :: [a] -> Int -> a -> [a]
insertAt [] _ v = [v]
insertAt (x : xs) n v
  | n <= 0 = v : x : xs
  | otherwise = x : insertAt xs (n - 1) v

-- | Alphabet for single-character mutations (ASCII punctuation plus one
-- non-ASCII probe). See Note [Edit Classes].
charAlphabet :: [Char]
charAlphabet = ['e', 'X', '_', '0', '1', '9', '#', '"', '(', '-', ' ', '\x3BB']

-- | Round-trip one file under a timeout: 'Right (Just content)' passed
-- (content kept for the edit phase), 'Right Nothing' skipped (see Note
-- [Round-Trip Scope]), 'Left' diverged, panicked, hung or unreadable.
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
          r <- timeout evalBudget
                 (try (evaluate (renderGreenCst (chunkModule [] content)
                                  == content)) :: IO (Either SomeException Bool))
          case r of
            Nothing -> do
              putStrLn ("[DIVERGE roundtrip-timeout] " ++ p)
              return (Left ("round-trip timeout " ++ p))
            Just (Left e) -> do
              putStrLn ("[DIVERGE roundtrip-panic] " ++ p ++ ": " ++ show e)
              return (Left ("round-trip panic " ++ p))
            Just (Right True) -> return (Right (Just content))
            Just (Right False) -> do
              putStrLn ("[DIVERGE roundtrip] " ++ p)
              return (Left ("round-trip mismatch " ++ p))

-- | Contents of files that passed the round-trip, in corpus order.
passedContents :: [(FilePath, Either String (Maybe String))]
               -> [(FilePath, String)]
passedContents [] = []
passedContents ((p, Right (Just c)) : rest) = (p, c) : passedContents rest
passedContents (_ : rest) = passedContents rest

-- | Single-character mutation inside one line: substitute, delete or
-- insert a character. Falls back to a comment insert on empty lines.
-- See Note [Edit Classes].
charEdit :: Word32 -> [String] -> Int
         -> (Word32, Maybe (String, (Int, Int, [String])))
charEdit s ls sl = case atIdx ls (sl - 1) of
  Nothing -> (s, Nothing)
  Just l ->
    if length l <= 0
      then (s, Just ("single-char", (sl, sl, ["-- fuzz " ++ show s])))
      else
        let (s1, ci) = drawBelow s (length l)
            (s2, op) = drawBelow s1 3
            (s3, chIx) = drawBelow s2 (length charAlphabet)
        in case atIdx charAlphabet chIx of
             Nothing -> (s3, Just ("single-char", (sl, sl + 1, [l])))
             Just ch ->
               if op == 0
                 then (s3, Just ("single-char",
                                 (sl, sl + 1, [replaceAt l ci ch])))
                 else if op == 1
                   then (s3, Just ("single-char",
                                   (sl, sl + 1, [removeAt l ci])))
                   else (s3, Just ("single-char",
                                   (sl, sl + 1, [insertAt l ci ch])))

-- | End-of-file append or last-line truncation.
-- See Note [Edit Classes].
eofEdit :: Word32 -> [String] -> Int -> Int
        -> (Word32, Maybe (String, (Int, Int, [String])))
eofEdit s ls n payL =
  let payload = take (payL + 1) (drop (n `div` 2) ls ++ ls)
  in if payL == 0 && n > 0
       then (s, Just ("eof", (n, n + 1, [])))
       else (s, Just ("eof", (n + 1, n + 1, payload)))

-- | Synthesize one edit from the threaded seed, using only the file's
-- own lines as payload (plus fixed comment\/pragma\/unicode probes).
-- Returns the class name with the span. 'Nothing' for an empty file.
-- See Note [Deterministic Corpus Fuzz] and See Note [Edit Classes].
synthEdit :: Word32 -> [String]
          -> (Word32, Maybe (String, (Int, Int, [String])))
synthEdit s ls = case ls of
  [] -> (s, Nothing)
  _ : _u1 ->
    let n = length ls
        (s1, kind) = drawBelow s 8
        (s2, sl0) = drawBelow s1 n
        (s3, spanL) = drawBelow s2 3
        (s4, srcOff) = drawBelow s3 n
        (s5, payL) = drawBelow s4 3
        sl = sl0 + 1
        payload k = take (k + 1) (drop srcOff ls ++ ls)
    in if kind == 0
         then let el = min (n + 1) (sl + 1 + spanL)
              in (s5, Just ("replace", (sl, el, payload payL)))
         else if kind == 1
           then let el = min (n + 1) (sl + 1 + spanL)
                in (s5, Just ("delete", (sl, el, [])))
           else if kind == 2
             then (s5, Just ("insert", (sl, sl, payload payL)))
             else if kind == 3
               then charEdit s5 ls sl
               else if kind == 4
                 then (s5, Just ("comment",
                                 (sl, sl, [ "-- fuzz " ++ show s5
                                          , "{- fuzz " ++ show s5 ++ " -}"])))
                 else if kind == 5
                   then (s5, Just ("pragma", (sl, sl, [pragmaPayload s5 payL sl])))
                   else if kind == 6
                     then (s5, Just ("unicode", (sl, sl, unicodePayload s5)))
                     else eofEdit s5 ls n payL
  where
    pragmaPayload :: Word32 -> Int -> Int -> String
    pragmaPayload seed pick lineNo =
      if pick < 2
        then "{-# INLINE fuzz_" ++ show seed ++ " #-}"
        else "{-# LINE " ++ show (lineNo + 100) ++ " \"Fuzz.hs\" #-}"
    unicodePayload :: Word32 -> [String]
    unicodePayload seed =
      [ "-- fuzz \xE9 \x2014 \x3BB \x2192 " ++ show seed
      , "uniFuzz_" ++ show seed ++ " = \"\x3BB\x2192\""
      ]

-- | Chunk projection compared for commutation.
-- See Note [Commutation Projection].
projDoc :: ModuleDoc -> [(String, [String], Checkpoint, Checkpoint)]
projDoc doc =
  [(chunkKey c, map tokText (chunkToks c), chunkEntry c, chunkExit c)
  | c <- docChunks doc]

-- | Check one edit for commutation under a timeout; returns
-- @(divergences, className)@ and prints the per-edit seed on divergence.
-- See Note [Deterministic Corpus Fuzz].
checkEdit :: FilePath -> String -> Word32 -> String -> (Int, Int, [String])
          -> IO (Int, String)
checkEdit p content editSeed cls (sl, el, newLs) = do
  let ls = lines content
      doc = chunkModule [] content
      (doc2, _) = applyEdit doc sl el newLs
      newFull = take (sl - 1) ls ++ newLs ++ drop (el - 1) ls
      fresh = chunkModule [] (unlines newFull)
  r <- timeout evalBudget
         (try (evaluate (projDoc doc2 == projDoc fresh
                         && renderGreenCst doc2 == renderGreenCst fresh))
            :: IO (Either SomeException Bool))
  case r of
    Nothing -> do
      putStrLn ("[DIVERGE commute-timeout] " ++ p
                ++ " seed=" ++ show editSeed ++ " class=" ++ cls)
      return (1, cls)
    Just (Left e) -> do
      putStrLn ("[DIVERGE commute-panic] " ++ p
                ++ " seed=" ++ show editSeed ++ " class=" ++ cls
                ++ ": " ++ show e)
      return (1, cls)
    Just (Right True) -> return (0, cls)
    Just (Right False) -> do
      putStrLn ("[DIVERGE commute] " ++ p
                ++ " seed=" ++ show editSeed ++ " class=" ++ cls
                ++ " span=(" ++ show sl ++ "," ++ show el ++ ")"
                ++ " payload=" ++ show newLs)
      putStrLn (firstDiff (projDoc doc2) (projDoc fresh)
                ++ " renderEq="
                ++ show (renderGreenCst doc2 == renderGreenCst fresh))
      return (1, cls)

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
-- @(seed', divergences, ran, classes)@.
runFileEdits :: Word32 -> FilePath -> String -> Int
             -> IO (Word32, Int, Int, [String])
runFileEdits s _ _ k
  | k <= 0 = return (s, 0, 0, [])
runFileEdits s p content k =
  case synthEdit s (lines content) of
    (s', Nothing) -> return (s', 0, 0, [])
    (s', Just (cls, e)) -> do
      (d, c) <- checkEdit p content s' cls e
      (s'', dRest, rRest, cs) <- runFileEdits s' p content (k - 1)
      return (s'', d + dRest, 1 + rRest, c : cs)

-- | Run the edit phase over the whole corpus; returns
-- @(ran, failed, classes)@.
runAllEdits :: Word32 -> [(FilePath, String)] -> Int -> IO (Int, Int, [String])
runAllEdits _ [] _ = return (0, 0, [])
runAllEdits s ((p, c) : rest) k = do
  (s', d, r, cs) <- runFileEdits s p c k
  (rRest, dRest, csRest) <- runAllEdits s' rest k
  return (r + rRest, d + dRest, cs ++ csRest)

-- | Count runs of one class. Total: absent classes count zero.
countClass :: String -> [String] -> Int
countClass cls cs = length [c | c <- cs, c == cls]

-- | All eight edit classes (See Note [Edit Classes]).
editClasses :: [String]
editClasses =
  ["replace", "delete", "insert", "single-char"
  , "comment", "pragma", "unicode", "eof"]

-- | Truncated and malformed inputs plus out-of-range spans. Each entry
-- is @(name, baseContent, sl, el, newLines)@: chunk the base content,
-- apply the span, and require deterministic commutation twice.
-- See Note [Corrupt Refusal].
corruptCases :: [(String, String, Int, Int, [String])]
corruptCases =
  [ ("empty", "", 1, 1, ["x = 1"])
  , ("blank", "\n", 1, 1, ["x = 1"])
  , ("no-trailing-newline", "module M where\nx = 1", 2, 3, ["y = 2"])
  , ("unterminated-string", "module M where\ns = \"abc\nt = 2\n", 2, 3, ["s = 1"])
  , ("unterminated-char", "module M where\nc = 'a\nt = 2\n", 2, 3, ["c = 'b'"])
  , ("unterminated-block-comment", "module M where\n{- comment\nx = 1\n", 2, 3, ["x = 2"])
  , ("stray-closer", "module M where\n-}\nx = 1\n", 2, 3, ["x = 2"])
  , ("unterminated-pragma", "module M where\n{-# INLINE foo\nbar = 1\n", 2, 3, ["bar = 2"])
  , ("unclosed-qq", "module M where\ntmpl = [qq|hello\nbeta = 1\n", 2, 3, ["tmpl = 1"])
  , ("nul-byte", "module M where\ns = \"a\0b\"\nt = 2\n", 2, 3, ["s = 1"])
  , ("surrogate-point", "module M where\ns = '\xD800'\nt = 2\n", 2, 3, ["s = 1"])
  , ("line-pragma-rewrite", "module M where\n{-# LINE 100 \"F.hs\" #-}\nb = 2\n", 2, 3, ["b = 3"])
  , ("span-zero", "module M where\nx = 1\n", 0, 0, ["y = 2"])
  , ("span-inverted", "module M where\nx = 1\ny = 2\n", 3, 2, ["z = 3"])
  , ("span-gigaline", "module M where\nx = 1\n", 1000000000, 1000000001, ["z = 3"])
  , ("span-negative", "module M where\nx = 1\n", -5, -1, ["z = 3"])
  , ("delete-all", "module M where\nx = 1\n", 1, 3, [])
  , ("insert-empty-doc", "", 1, 1, [])
  , ("unicode-comment", "module M where\n-- caf\xE9 \x2014\nx = 1\n", 2, 3, ["x = 2"])
  , ("truncated-prefix-7", take 7 validMod, 1, 1, ["x = 1"])
  , ("truncated-prefix-40", take 40 validMod, 1, 2, ["x = 1"])
  ]
  where
    validMod = "module M where\nx = 1\ny = x + 2\n"

-- | Check one corrupt case twice: both runs must terminate with equal
-- projections and renders, and the incremental result must commute
-- with a fresh parse. Returns 1 on any divergence, panic or timeout.
-- See Note [Corrupt Refusal].
checkCorrupt :: (String, String, Int, Int, [String]) -> IO Int
checkCorrupt (name, base, sl, el, newLs) = do
  let runOnce =
        let doc = chunkModule [] base
            (doc2, _) = applyEdit doc sl el newLs
            ls = lines base
            newFull = take (sl - 1) ls ++ newLs ++ drop (el - 1) ls
            fresh = chunkModule [] (unlines newFull)
        in (projDoc doc2 == projDoc fresh
           , projDoc doc2
           , renderGreenCst doc2 == renderGreenCst fresh
           , renderGreenCst doc2)
  r <- timeout evalBudget
         (try (do
            a <- evaluate runOnce
            b <- evaluate runOnce
            _ <- evaluate (length (show a) + length (show b))
            return (a, b)) :: IO (Either SomeException
              ((Bool, [(String, [String], Checkpoint, Checkpoint)], Bool, String)
              , (Bool, [(String, [String], Checkpoint, Checkpoint)], Bool, String))))
  case r of
    Nothing -> do
      putStrLn ("[DIVERGE corrupt-timeout] " ++ name)
      return 1
    Just (Left e) -> do
      putStrLn ("[DIVERGE corrupt-panic] " ++ name ++ ": " ++ show e)
      return 1
    Just (Right (a, b)) ->
      if a == b && commuteOk a
        then return 0
        else do
          putStrLn ("[DIVERGE corrupt] " ++ name
                    ++ " deterministic=" ++ show (a == b)
                    ++ " commute=" ++ show (commuteOk a))
          return 1
  where
    commuteOk (commute, _, renderEq, _) = commute && renderEq

-- | Run every corrupt case; returns @(ran, failed)@.
runCorrupt :: IO (Int, Int)
runCorrupt = go corruptCases 0 0
  where
    go [] ran failed = return (ran, failed)
    go (c : cs) ran failed = do
      d <- checkCorrupt c
      go cs (ran + 1) (failed + d)

-- | Largest file (in lines) among the checked contents, for the report.
largestLines :: [(FilePath, String)] -> Int
largestLines [] = 0
largestLines ((_, c) : rest) = max (length (lines c)) (largestLines rest)

main :: IO ()
main = do
  putStrLn ("fuzz seed: " ++ show fuzzSeed0)
  frontend <- collectHs "frontend/src"
  native <- collectHs "native-hs"
  suite <- collectHs "benchmarks/suite"
  let files = sort (frontend ++ native ++ suite)
  putStrLn ("corpus files found: " ++ show (length files))
  rtResults <- mapM checkRoundTrip files
  -- Strict tail recursion over the round-trip outcomes (no 'foldl''):
  -- 'tally' classifies one outcome exactly as the old fold step did,
  -- and 'go' forces the counters at every element.
  let (passed, skipped, rtFailed) = go 0 0 0 rtResults
      go :: Int -> Int -> Int -> [Either String (Maybe String)] -> (Int, Int, Int)
      go !a !b !c [] = (a, b, c)
      go !a !b !c (r : rs) = case tally (a, b, c) r of
        (!a2, !b2, !c2) -> go a2 b2 c2 rs
      tally (a, b, c) r = case r of
        Right (Just _) -> (a + 1, b, c)
        Right Nothing -> (a, b + 1, c)
        Left _u2 -> (a, b, c + 1)
      good = passedContents (zip files rtResults)
      nGood = length good
      perFile = if nGood <= 0 then 0 else (500 + nGood - 1) `div` nGood
  (ran, editFailed, classes) <- runAllEdits fuzzSeed0 good perFile
  (corruptRan, corruptFailed) <- runCorrupt
  putStrLn ("files-checked: " ++ show passed)
  putStrLn ("edits-run: " ++ show ran)
  putStrLn ("largest-lines: " ++ show (largestLines good))
  mapM_ (\cls -> putStrLn ("class-" ++ cls ++ ": "
                           ++ show (countClass cls classes))) editClasses
  putStrLn ("corrupt-checks: " ++ show corruptRan)
  putStrLn ("skips: " ++ show skipped)
  putStrLn ("divergences: " ++ show (rtFailed + editFailed + corruptFailed))
  let classesCovered = all (\cls -> countClass cls classes >= 1) editClasses
  if rtFailed == 0 && editFailed == 0 && corruptFailed == 0
     && passed >= 200 && ran >= 500
     && corruptRan >= 20 && classesCovered
    then do
      putStrLn "GreenCstCorpusFuzzCheck: PASS"
      exitSuccess
    else do
      putStrLn "GreenCstCorpusFuzzCheck: FAIL"
      exitFailure
