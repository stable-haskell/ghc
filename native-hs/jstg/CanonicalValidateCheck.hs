-- SPDX-License-Identifier: Apache-2.0
-- | Native V1.1 String checker. Byte decoding failures are caller-owned and
-- explicitly skipped rather than counted as native acceptance evidence.
module Main (main) where

import CanonicalValidate (validateCanonical)
import Data.List (isPrefixOf)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (IOMode (ReadMode), hGetContents', hPutStrLn, hSetEncoding, stderr, stdout, utf8, withFile)
import Validate (Verdict (..))

readText :: FilePath -> IO String
readText path = withFile path ReadMode (\handle -> hSetEncoding handle utf8 >> hGetContents' handle)

classification :: Verdict -> String
classification Pass = "pass"
classification (Fail _) = "fail"
classification (Uncovered _) = "uncovered"

check :: String -> String -> String -> IO Bool
check name want source = do
  let verdict = validateCanonical source
      matches = classification verdict == want && case verdict of
        Fail message -> "V1.1:" `isPrefixOf` message
        _ -> True
  if matches
    then putStrLn ("PASS " ++ name ++ " -> " ++ show verdict) >> pure True
    else hPutStrLn stderr ("MISMATCH " ++ name ++ ": expected " ++ want ++ ", got " ++ show verdict) >> pure False

main :: IO ()
main = do
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  args <- getArgs
  case args of
    [actualPath, c4Path, touchPath, ioPath, corpus, root] -> do
      actual <- readText actualPath
      real <- mapM readText [c4Path, touchPath, ioPath]
      realResults <- sequence ([check "actual-unmodified-Main" "pass" actual] ++
        zipWith (\name source -> check name "pass" source) ["real-C4", "real-touch", "real-IO"] real)
      probes <- sequence
        [ check "actual-trailing-newline-mutant" "fail" (actual ++ "\n")
        , check "actual-leading-BOM-mutant" "fail" ('\xfeff' : actual)
        , check "actual-leading-space-mutant" "fail" (' ' : actual)
        , check "String-only-high-surrogate" "fail" ['"', '\xd800', '"']
        , check "String-only-low-surrogate" "fail" ['"', '\xdfff', '"']
        ]
      rows <- lines <$> readFile (corpus ++ "/oracle.tsv")
      originals <- lines <$> readFile (corpus ++ "/existing.tsv")
      vectors <- mapM (checkRow corpus) rows
      existing <- mapM (checkRow root) originals
      let nativeRows = filter (not . byteOnly) rows
          nativeOriginals = filter (not . byteOnly) originals
          skipped = length rows + length originals - length nativeRows - length nativeOriginals
      if not (null rows) && not (null originals) && and (realResults ++ probes ++ vectors ++ existing)
        then putStrLn ("PASS V1.1 String only: 4 real documents + 5 probes + " ++ show (length nativeRows) ++ " vectors + " ++ show (length nativeOriginals) ++ " existing fixtures; " ++ show skipped ++ " byte-only cases SKIPPED (strict UTF-8 decoding is caller prerequisite)")
        else exitFailure
    _ -> hPutStrLn stderr "usage: CanonicalValidateCheck ACTUAL C4 TOUCH IO CORPUS REPO_ROOT" >> exitFailure
  where
    byteOnly row = case words row of [_name, "byte-only", _oracle, _hash] -> True; _ -> False
    checkRow base row = case words row of
      [name, "byte-only", _oracle, _hash] -> putStrLn ("SKIP " ++ name ++ ": byte decoder outside String API") >> pure True
      [name, want, oracle, _hash] ->
        -- Explicit depth256 coverage changes; protected historical TSV stays
        -- byte-identical. Derive from its oracle only for these exact tuples.
        let current = case (name, want, oracle) of
              ("depth-129.json", "uncovered", "pass") -> Just oracle
              ("depth-malformed-129.json", "uncovered", "fail") -> Just oracle
              _ | name `elem` ["depth-129.json", "depth-malformed-129.json"] -> Nothing
                | otherwise -> Just want
        in case current of
          Just expected -> readText (base ++ "/" ++ name) >>= check name expected
          Nothing -> hPutStrLn stderr ("changed historical depth coverage tuple: " ++ row) >> pure False
      _ -> hPutStrLn stderr ("invalid oracle row: " ++ row) >> pure False
