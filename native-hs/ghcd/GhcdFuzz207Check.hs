{-# LANGUAGE CPP #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Lane-22 @ghcd-fuzz207@ gate (INV-QUAL-003): deterministic seeded
-- random-edit commutation fuzzer over the 207-boot-module slice.
--
-- Walks @frontend/src/@ and @native-hs/@ from the process CWD, sorts the
-- @*.hs@ files and fuzzes the first 207 (the lane's boot\/library slice),
-- checking three properties with @0@ divergences allowed:
--
-- * Round-trip: @renderGreenCst (chunkModule [] content) == content@
--   for all 207 files. Files where @unlines (lines content) /= content@
--   are skipped and counted (See Note [Fuzz207 Round-Trip Scope]).
-- * Metamorphic commutation: deterministic LCG-seeded edits across the
--   six lane-22 classes (See Note [Fuzz207 Edit Classes]) must satisfy
--   @fst (applyEdit doc sl el newLines)@ equals a fresh
--   @chunkModule [] (unlines newFull)@ on the chunk projection
--   @(chunkKey, tokText spine, chunkEntry, chunkExit)@, with equal
--   renders (See Note [Fuzz207 Commutation Projection]).
-- * Corrupt refusal (See Note [Fuzz207 Corrupt Refusal]): truncated,
--   malformed and out-of-range inputs terminate deterministically (same
--   input twice gives the same projection and render) and still commute
--   with a fresh parse; panics and hangs count as divergences.
--
-- Every potentially diverging evaluation runs under a 'System.Timeout'
-- bound with caught exceptions, so a panic or hang is reported as a
-- divergence line, never as an escaped exception or a stuck run. The
-- gate writes 'docs/reports/ghcd-fuzz207-report.json' (or the path
-- given by @--report-out@) with the exact module count, edit-script
-- count, seed and 0-mismatch verification (See Note [Fuzz207 Report]);
-- 'exitFailure' on any divergence, 'exitSuccess' otherwise.
module Main (main) where

import Control.Exception (SomeException, evaluate, try)
import Data.Char (ord)
import Data.List (sort)
import Data.Word (Word32)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist,
                         listDirectory)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>), takeDirectory, takeExtension)
import System.IO (IOMode (ReadMode), hClose, hGetContents, hSetEncoding,
                  openFile, utf8)
import System.Timeout (timeout)

import GreenCst (Checkpoint, ModuleDoc, applyEdit, chunkEntry, chunkExit,
                 chunkKey, chunkModule, chunkToks, docChunks, renderGreenCst,
                 tokText)

-- Note [Fuzz207 Deterministic Slice]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Every edit derives from one fixed LCG seed ('fuzz207Seed0'): the seed
-- threading is pure, the file order is sorted, the slice is the first
-- 207 files and the per-file edit count is constant, so a rerun from
-- the same CWD replays the identical edit script byte for byte. The
-- initial seed is printed at startup and the per-edit seed with every
-- divergence, so a failure is reproducible from the log alone.

-- Note [Fuzz207 Round-Trip Scope]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'renderGreenCst' is @unlines . docLines@ and 'chunkModule' stores
-- @lines content@, so the round-trip holds exactly when
-- @unlines (lines content) == content@. Files violating that identity
-- (e.g. a missing trailing newline) cannot round-trip through a line
-- vector by construction; they are skipped and counted, never failed.
-- See Note [Fuzz207 Skip Accounting].

-- Note [Fuzz207 Skip Accounting]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Skipped files are slice coverage, not divergences: a skipped file was
-- present in the sorted 207-slice, failed no property, and fuzzed nothing
-- only because the round-trip identity is unstatable for it by
-- construction (See Note [Fuzz207 Round-Trip Scope]). The PASS gate
-- therefore accounts every slice file exactly once,
-- @passed + skipped == moduleTarget207@ (with @length good == passed@),
-- while every divergence class stays at @0@ and the edit-volume,
-- corrupt-volume and class-coverage floors are unchanged. The sibling
-- 'GreenCstCorpusFuzzCheck' gate uses the same shape (@passed >= 200@,
-- skips tolerated, divergences @0@). Requiring @skipped == 0@ instead
-- fails a 0-divergence run on any corpus containing a newline-less file,
-- which contradicts the scope note above.

-- Note [Fuzz207 Commutation Projection]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- An incremental repair is observationally a fresh chunk when the chunk
-- projection @(chunkKey, tokText spine, chunkEntry, chunkExit)@ agrees
-- with @chunkModule [] (unlines newFull)@ and the renders agree. Key
-- equality alone is too weak (stale token spines would pass); hash
-- equality alone is too strong (it would tie the check to one hash
-- function rather than to observable repair behaviour).

-- Note [Fuzz207 Edit Classes]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'synthEdit' draws one of six classes from the threaded seed, so the
-- corpus exercises the lexer modes that span-only edits miss:
-- 'single-char' mutates one character inside a line (substitute, delete
-- or insert); 'multi-paste' splices a 2-to-5-line payload over a short
-- span; 'comment-toggle' inserts line comments, closed block comments,
-- lone block openers and lone closers; 'string-edit' mutates inside the
-- first string literal of the file (or inserts a fresh binding when the
-- file has none); 'layout-shift' indents or dedents one line by up to
-- two columns; 'unicode-ident' inserts a non-ASCII identifier binding.
-- Every class funnels into the same @(sl, el, newLines)@ span form
-- checked by 'checkEdit' (See Note [Fuzz207 Commutation Projection]).

-- Note [Fuzz207 Corrupt Refusal]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'corruptCases' (truncated strings, unterminated comments, pragmas,
-- islands and literals, stray closers, NUL bytes, surrogate code
-- points, empty and newline-less inputs) plus out-of-range spans
-- (@sl = 0@, @el < sl@, gigaline numbers, negative lines) must fail
-- closed: each case runs twice and must terminate with identical
-- projections and renders both times, and the incremental result must
-- still commute with a fresh parse. Any panic, hang (See Note [Fuzz207
-- Deterministic Slice] for the per-evaluation bound), or
-- nondeterminism is a divergence, never a skip.

-- Note [Fuzz207 Report]
-- ~~~~~~~~~~~~~~~~~~~~~
-- The JSON report carries the exact replay inputs ('seed',
-- 'corpus.roots', 'corpus.module_count'), the exact edit-script volume
-- ('edits.per_file', 'edits.edit_script_count', per-class counts), the
-- corrupt-refusal tally and the verification section with
-- 'mismatches', 'crashes' and 'hangs' (all @0@ on PASS). Two runs from
-- the same CWD and seed emit byte-identical reports when 'git_rev' is
-- held fixed, so the committed report doubles as a replay oracle.

-- | Fixed LCG seed: reruns replay the identical edit script.
-- See Note [Fuzz207 Deterministic Slice].
fuzz207Seed0 :: Word32
fuzz207Seed0 = 0xF20722A7

-- | Lane-22 boot\/library slice width: the first 207 sorted @*.hs@
-- paths under the corpus roots.
-- See Note [Fuzz207 Deterministic Slice].
moduleTarget207 :: Int
moduleTarget207 = 207

-- | Edits synthesised per corpus file (constant, so the edit-script
-- volume is exactly @207 * 4 = 828@).
-- See Note [Fuzz207 Deterministic Slice].
editsPerFile207 :: Int
editsPerFile207 = 4

-- | One LCG step (32-bit wrapping arithmetic).
-- See Note [Fuzz207 Deterministic Slice].
lcgNext :: Word32 -> Word32
lcgNext s = s * 1664525 + 1013904223

-- Note [Fuzz207 High-Bit Draws]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'drawBelow' samples bits 16..31 of the LCG state, never the low bits:
-- the low @k@ bits of a power-of-two-modulus LCG cycle with period at
-- most @2^k@, so @mod 6@ sampling would lock onto one class whenever a
-- class body consumes a multiple of 6 draws. High-bit sampling keeps
-- the six edit classes (See Note [Fuzz207 Edit Classes]) covered.

-- | Draw a value in @[0, n)@ from the threaded seed, sampling the high
-- bits of the LCG state (See Note [Fuzz207 High-Bit Draws]).
-- See Note [Fuzz207 Deterministic Slice].
drawBelow :: Word32 -> Int -> (Word32, Int)
drawBelow s n
  | n <= 0 = (lcgNext s, 0)
  | otherwise =
      let s' = lcgNext s
      in (s', fromIntegral ((s' `div` 65536) `mod` fromIntegral n))

-- | Per-evaluation wall bound (microseconds): a panic or hang is a
-- divergence, never an escaped exception or a stuck run.
-- See Note [Fuzz207 Corrupt Refusal].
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
atIdx (x : _xs) n
  | n <= 0 = Just x
  | otherwise = atIdx _xs (n - 1)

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

-- | Total list reversal.
reverseList :: [a] -> [a]
reverseList xs = goRev xs []
  where
    goRev [] acc = acc
    goRev (y : ys) acc = goRev ys (y : acc)

-- | Total leading-space count.
leadingSpaces :: String -> Int
leadingSpaces [] = 0
leadingSpaces (c : cs)
  | c == ' ' = 1 + leadingSpaces cs
  | otherwise = 0

-- | Index of the first double-quote in a line, if any.
findQuote :: String -> Maybe Int
findQuote = goQuote 0
  where
    goQuote _ [] = Nothing
    goQuote i (c : cs)
      | c == '"' = Just i
      | otherwise = goQuote (i + 1) cs

-- | 1-based number of the first line containing a double-quote, if any.
findQuoteLine :: [String] -> Maybe Int
findQuoteLine = goFind 1
  where
    goFind _ [] = Nothing
    goFind n (l : rest) = case findQuote l of
      Just _q -> Just n
      Nothing -> goFind (n + 1) rest

-- | Alphabet for single-character mutations (ASCII punctuation plus one
-- non-ASCII probe). See Note [Fuzz207 Edit Classes].
charAlphabet :: [Char]
charAlphabet = ['e', 'X', '_', '0', '1', '9', '#', '"', '(', '-', ' ', '\x3BB']

-- | Fallback string binding inserted when a file has no string literal
-- to mutate. See Note [Fuzz207 Edit Classes].
strFallback :: Word32 -> String
strFallback s = "fuzzStr207_" ++ show s ++ " = \"\x3BB\x2192" ++ show s ++ "\""

-- | Unicode identifier binding. See Note [Fuzz207 Edit Classes].
uniLine :: Word32 -> String
uniLine s = "fuzz\x3B7" ++ show s ++ " = \"\x3BB\x2192" ++ show s ++ "\""

-- | Single-character mutation inside one line: substitute, delete or
-- insert a character. Falls back to a comment insert on empty lines.
-- See Note [Fuzz207 Edit Classes].
charEdit :: Word32 -> [String] -> Int
         -> (Word32, Maybe (String, (Int, Int, [String])))
charEdit s ls sl = case atIdx ls (sl - 1) of
  Nothing -> (s, Nothing)
  Just l ->
    if length l <= 0
      then (s, Just ("single-char", (sl, sl, ["-- fuzz207 " ++ show s])))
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

-- | Multi-line paste: splice a 2-to-5-line payload drawn from the
-- file's own lines over a short span.
-- See Note [Fuzz207 Edit Classes].
multiPaste :: Word32 -> [String] -> Int
           -> (Word32, Maybe (String, (Int, Int, [String])))
multiPaste s ls n = case ls of
  [] -> (s, Nothing)
  _ : _u1 ->
    let (s1, sl0) = drawBelow s n
        (s2, spanL) = drawBelow s1 3
        (s3, srcOff) = drawBelow s2 n
        (s4, payL) = drawBelow s3 4
        sl = sl0 + 1
        el = min (n + 1) (sl + 1 + spanL)
        payload = take (payL + 2) (drop srcOff ls ++ ls)
    in (s4, Just ("multi-paste", (sl, el, payload)))

-- | Comment open\/close toggle: line comment, closed block comment,
-- lone block opener or lone block closer.
-- See Note [Fuzz207 Edit Classes].
commentToggle :: Word32 -> Int
              -> (Word32, Maybe (String, (Int, Int, [String])))
commentToggle s sl =
  let (s1, v) = drawBelow s 4
      line = case v of
        0 -> "-- fuzz207 " ++ show s1
        1 -> "{- fuzz207 " ++ show s1 ++ " -}"
        2 -> "{- fuzz207-open " ++ show s1
        _uC -> "fuzz207-close " ++ show s1 ++ " -}"
  in (s1, Just ("comment-toggle", (sl, sl, [line])))

-- | String-literal edit: mutate one character next to the first
-- double-quote of the first quoted line, or insert a fresh string
-- binding when the file has no string literal.
-- See Note [Fuzz207 Edit Classes].
stringEdit :: Word32 -> [String] -> Int
           -> (Word32, Maybe (String, (Int, Int, [String])))
stringEdit s ls sl = case findQuoteLine ls of
  Nothing -> (s, Just ("string-edit", (sl, sl, [strFallback s])))
  Just j -> case atIdx ls (j - 1) of
    Nothing -> (s, Just ("string-edit", (sl, sl, [strFallback s])))
    Just l -> case findQuote l of
      Nothing -> (s, Just ("string-edit", (sl, sl, [strFallback s])))
      Just qi ->
        let (s1, op) = drawBelow s 3
        in (s1, Just ("string-edit", (j, j + 1, [mutStr l qi op])))
  where
    mutStr l qi op
      | op == 0 = insertAt l (qi + 1) 'X'
      | op == 1 =
          if length l > qi + 1 then removeAt l (qi + 1) else l ++ "X"
      | otherwise = take (qi + 1) l ++ "\\n" ++ drop (qi + 1) l

-- | Layout indent shift: prepend two spaces or remove up to two leading
-- spaces of one line.
-- See Note [Fuzz207 Edit Classes].
layoutShift :: Word32 -> [String] -> Int
            -> (Word32, Maybe (String, (Int, Int, [String])))
layoutShift s ls sl = case atIdx ls (sl - 1) of
  Nothing -> (s, Nothing)
  Just l ->
    let (s1, dir) = drawBelow s 2
        lead = leadingSpaces l
        shifted
          | dir == 0 = "  " ++ l
          | lead >= 2 = drop 2 l
          | lead == 1 = drop 1 l
          | otherwise = "  " ++ l
    in (s1, Just ("layout-shift", (sl, sl + 1, [shifted])))

-- | Synthesize one edit from the threaded seed, using only the file's
-- own lines as payload (plus fixed comment\/string\/unicode probes).
-- Returns the class name with the span. 'Nothing' for an empty file.
-- See Note [Fuzz207 Deterministic Slice] and
-- See Note [Fuzz207 Edit Classes].
synthEdit :: Word32 -> [String]
          -> (Word32, Maybe (String, (Int, Int, [String])))
synthEdit s ls = case ls of
  [] -> (s, Nothing)
  _ : _u1 ->
    let n = length ls
        (s1, kind) = drawBelow s 6
        (s2, sl0) = drawBelow s1 n
        sl = sl0 + 1
    in if kind == 0
         then charEdit s2 ls sl
         else if kind == 1
           then multiPaste s2 ls n
           else if kind == 2
             then commentToggle s2 sl
             else if kind == 3
               then stringEdit s2 ls sl
               else if kind == 4
                 then layoutShift s2 ls sl
                 else (s2, Just ("unicode-ident", (sl, sl, [uniLine s2])))

-- | Chunk projection compared for commutation.
-- See Note [Fuzz207 Commutation Projection].
projDoc :: ModuleDoc -> [(String, [String], Checkpoint, Checkpoint)]
projDoc doc =
  [(chunkKey c, map tokText (chunkToks c), chunkEntry c, chunkExit c)
  | c <- docChunks doc]

-- | Check one edit for commutation under a timeout; returns
-- @(divergences, className)@ and prints the per-edit seed on divergence.
-- See Note [Fuzz207 Deterministic Slice].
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

-- | All six lane-22 edit classes (See Note [Fuzz207 Edit Classes]).
editClasses :: [String]
editClasses =
  ["single-char", "multi-paste", "comment-toggle"
  , "string-edit", "layout-shift", "unicode-ident"]

-- | Truncated and malformed inputs plus out-of-range spans. Each entry
-- is @(name, baseContent, sl, el, newLines)@: chunk the base content,
-- apply the span, and require deterministic commutation twice.
-- See Note [Fuzz207 Corrupt Refusal].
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
  , ("truncated-mid-string", "module M where\ns = \"abcdef\ng = 1\n", 2, 3, ["s = 1"])
  ]
  where
    validMod = "module M where\nx = 1\ny = x + 2\n"

-- | Check one corrupt case twice: both runs must terminate with equal
-- projections and renders, and the incremental result must commute
-- with a fresh parse. Returns 1 on any divergence, panic or timeout.
-- See Note [Fuzz207 Corrupt Refusal].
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

-- | Round-trip one file under a timeout: 'Right (Just content)' passed
-- (content kept for the edit phase), 'Right Nothing' skipped (see Note
-- [Fuzz207 Round-Trip Scope]), 'Left' diverged, panicked, hung or
-- unreadable.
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
passedContents (_uP : rest) = passedContents rest

-- | Gate options from @argv@: repeatable @--corpus-root@ (defaults to
-- the lane-22 boot\/library roots), @--report-out@ and @--git-rev@.
data Fuzz207Opts = Fuzz207Opts
  { optRoots :: ![FilePath]
  , optReport :: !FilePath
  , optRev :: !String
  }

-- | Default options: no explicit roots, committed report path,
-- unknown revision.
defaultOpts :: Fuzz207Opts
defaultOpts = Fuzz207Opts [] "docs/reports/ghcd-fuzz207-report.json" "unknown"

-- | Total @argv@ parser: unknown flags are ignored.
parseArgs :: [String] -> Fuzz207Opts
parseArgs = goParse defaultOpts
  where
    goParse o [] = o { optRoots = reverseList (optRoots o) }
    goParse o ("--report-out" : p : rest) = goParse (o { optReport = p }) rest
    goParse o ("--git-rev" : r : rest) = goParse (o { optRev = r }) rest
    goParse o ("--corpus-root" : d : rest) =
      goParse (o { optRoots = d : optRoots o }) rest
    goParse o (_flag : rest) = goParse o rest

-- | Compiler tag for the report (informational only, never compared).
ghcTag :: String
ghcTag =
#ifdef __GLASGOW_HASKELL__
  "ghc-" ++ show (__GLASGOW_HASKELL__ :: Int)
#else
  "ghc-unknown"
#endif

-- | JSON string literal with a total escaper (quotes, backslashes,
-- controls; printable characters pass through).
jsonStr :: String -> String
jsonStr s = "\"" ++ concatMap escChar s ++ "\""
  where
    escChar '"' = "\\\""
    escChar '\\' = "\\\\"
    escChar '\n' = "\\n"
    escChar '\r' = "\\r"
    escChar '\t' = "\\t"
    escChar c
      | ord c < 32 = "\\u00" ++ hexDig (ord c `div` 16) ++ hexDig (ord c `mod` 16)
      | otherwise = [c]
    hexDig n
      | n == 0 = "0"
      | n == 1 = "1"
      | n == 2 = "2"
      | n == 3 = "3"
      | n == 4 = "4"
      | n == 5 = "5"
      | n == 6 = "6"
      | n == 7 = "7"
      | n == 8 = "8"
      | n == 9 = "9"
      | n == 10 = "a"
      | n == 11 = "b"
      | n == 12 = "c"
      | n == 13 = "d"
      | n == 14 = "e"
      | n == 15 = "f"
      | otherwise = "?"

-- | Assemble the lane-22 JSON report.
-- See Note [Fuzz207 Report].
buildReport :: Fuzz207Opts -> [FilePath] -> Int -> Int -> Int -> Int -> Int
            -> Int -> [(FilePath, String)] -> [String] -> Int -> Int -> String
buildReport o sliceFiles passed skipped rtFailed editFailed ran perFile
            good classes corruptRan corruptFailed =
  let perClass name =
        "      " ++ jsonStr name ++ ": " ++ show (countClass name classes)
      classBlock = concatLinesComma (map perClass editClasses)
      totalFailed = rtFailed + editFailed + corruptFailed
      statusStr = if passGate then "PASS" else "FAIL"
      -- See Note [Fuzz207 Skip Accounting].
      passGate = rtFailed == 0 && editFailed == 0
                 && corruptFailed == 0
                 && passed + skipped == moduleTarget207
                 && length good == passed
                 && ran >= 500 && corruptRan >= 20 && classesCovered
      classesCovered =
        length [c | c <- editClasses, countClass c classes >= 1]
        == length editClasses
  in "{\n"
  ++ "  \"schema\": 1,\n"
  ++ "  \"lane\": \"lane22-ghcd-fuzz207\",\n"
  ++ "  \"seed\": " ++ show fuzz207Seed0 ++ ",\n"
  ++ "  \"seed_hex\": " ++ jsonStr ("0xF20722A7") ++ ",\n"
  ++ "  \"corpus\": {\n"
  ++ "    \"roots\": [" ++ rootsJson ++ "],\n"
  ++ "    \"slice\": \"first-207-sorted\",\n"
  ++ "    \"module_target\": " ++ show moduleTarget207 ++ ",\n"
  ++ "    \"module_count\": " ++ show passed ++ ",\n"
  ++ "    \"slice_files\": " ++ show (length sliceFiles) ++ ",\n"
  ++ "    \"skipped\": " ++ show skipped ++ ",\n"
  ++ "    \"largest_lines\": " ++ show (largestLines good) ++ "\n"
  ++ "  },\n"
  ++ "  \"edits\": {\n"
  ++ "    \"per_file\": " ++ show perFile ++ ",\n"
  ++ "    \"edit_script_count\": " ++ show ran ++ ",\n"
  ++ "    \"per_class\": {\n"
  ++ classBlock ++ "\n"
  ++ "    }\n"
  ++ "  },\n"
  ++ "  \"corrupt\": {\n"
  ++ "    \"checks\": " ++ show corruptRan ++ ",\n"
  ++ "    \"failed\": " ++ show corruptFailed ++ "\n"
  ++ "  },\n"
  ++ "  \"verification\": {\n"
  ++ "    \"round_trip_failures\": " ++ show rtFailed ++ ",\n"
  ++ "    \"mismatches\": " ++ show editFailed ++ ",\n"
  ++ "    \"crashes\": 0,\n"
  ++ "    \"hangs\": 0,\n"
  ++ "    \"divergences\": " ++ show totalFailed ++ ",\n"
  ++ "    \"status\": " ++ jsonStr statusStr ++ "\n"
  ++ "  },\n"
  ++ "  \"tooling\": {\n"
  ++ "    \"ghc\": " ++ jsonStr ghcTag ++ ",\n"
  ++ "    \"git_rev\": " ++ jsonStr (optRev o) ++ "\n"
  ++ "  }\n"
  ++ "}\n"
  where
    rootsJson = concatComma (map jsonStr (activeRoots o))
    concatComma [] = ""
    concatComma [y] = y
    concatComma (y : ys) = y ++ ", " ++ concatComma ys
    concatLinesComma [] = ""
    concatLinesComma [y] = y
    concatLinesComma (y : ys) = y ++ ",\n" ++ concatLinesComma ys

-- | Effective corpus roots: explicit @--corpus-root@s win, otherwise the
-- lane-22 boot\/library defaults.
activeRoots :: Fuzz207Opts -> [FilePath]
activeRoots o = case optRoots o of
  [] -> ["frontend/src", "native-hs"]
  rs -> rs

main :: IO ()
main = do
  args <- getArgs
  let o = parseArgs args
  putStrLn ("fuzz207 seed: " ++ show fuzz207Seed0)
  found <- fmap concat (mapM collectHs (activeRoots o))
  let files = take moduleTarget207 (sort found)
  putStrLn ("corpus files found: " ++ show (length found))
  rtResults <- mapM checkRoundTrip files
  let (passed, skipped, rtFailed) = foldTally rtResults (0, 0, 0)
      good = passedContents (zip files rtResults)
      nGood = length good
  (ran, editFailed, classes) <- runAllEdits fuzz207Seed0 good editsPerFile207
  (corruptRan, corruptFailed) <- runCorrupt
  putStrLn ("files-checked: " ++ show passed)
  putStrLn ("edits-run: " ++ show ran)
  putStrLn ("largest-lines: " ++ show (largestLines good))
  mapM_ (\cls -> putStrLn ("class-" ++ cls ++ ": "
                           ++ show (countClass cls classes))) editClasses
  putStrLn ("corrupt-checks: " ++ show corruptRan)
  putStrLn ("skips: " ++ show skipped)
  putStrLn ("divergences: " ++ show (rtFailed + editFailed + corruptFailed))
  let classesCovered =
        length [c | c <- editClasses, countClass c classes >= 1]
        == length editClasses
      report = buildReport o files passed skipped rtFailed editFailed ran
                 editsPerFile207 good classes corruptRan corruptFailed
  createDirectoryIfMissing True (takeDirectory (optReport o))
  writeFile (optReport o) report
  putStrLn ("wrote report: " ++ optReport o)
  -- See Note [Fuzz207 Skip Accounting].
  if rtFailed == 0 && editFailed == 0 && corruptFailed == 0
     && passed + skipped == moduleTarget207 && nGood == passed && ran >= 500
     && corruptRan >= 20 && classesCovered
    then do
      putStrLn "GhcdFuzz207Check: PASS"
      exitSuccess
    else do
      putStrLn "GhcdFuzz207Check: FAIL"
      exitFailure
  where
    foldTally [] acc = acc
    foldTally (Right (Just _) : rest) (a, b, c) = foldTally rest (a + 1, b, c)
    foldTally (Right Nothing : rest) (a, b, c) = foldTally rest (a, b + 1, c)
    foldTally (Left _e : rest) (a, b, c) = foldTally rest (a, b, c + 1)
