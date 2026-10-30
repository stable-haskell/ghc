-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused checks for the explicit canonical depth-512 coverage cohort.
--
-- Usage: CanonicalDepthCheck SCHEMA RETAINED_ARITHINT8_DOCUMENT
-- The caller binds the exact pinned schema and original-source/O0/FE830
-- Schema SHA256 28acda00391db9e195c5201fa640b32a423f1b4690c31374768de2cac6cffb11; byte identity is caller-owned.
-- document abb487865619018382df0b11c324c04903e98e6cc600b65fd6c7d5d3522ebb75.
-- This program owns no hash implementation, UTF-8 byte decoder, validator,
-- parser fork, oracle, or fallback. Strict UTF-8 decoding and byte limits are
-- caller prerequisites; readText uses the existing UTF-8 file convention.
-- The retained file is a fresh original-source reproduction: the failed
-- installed-CLI attempt did not retain its raw document for byte comparison.
--
-- NEW coverage expectations deliberately differ from the historical protected
-- canonical TSV at depth129/malformed129. Those old files remain unchanged:
-- depth129 is canonical according to the independent V1.1 Python oracle;
-- the old native128 envelope returned Uncovered before parsing it. At the
-- revised bound, malformed129 must Fail, never become Pass. The depth-512
-- cohort covers the retained real depth263 document. All text/fuel/
-- width limits and beyond-depth Uncovered outcomes remain explicit below.
--
-- Source-only until a leased pinned GHC9.14 -Wall -Werror build and run.
-- Main is base-only plus the existing FullValidation import closure (19
-- production modules). Use the existing project import directories. Bound
-- the run with the unchanged wall/CPU/stack/heap/process/RSS/log policy;
-- notably +RTS -M384m -RTS. The old native validator is expected RED on
-- the revised depth129/263/512 positives and on the retained real document.
module Main (main) where

import CanonicalValidate (validateCanonical)
import Data.List (intercalate, isPrefixOf)
import FullValidation (validatePipeline, validatePipelineStages)
import Jstg.Json (parseJson)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), IOMode (ReadMode), hGetContents',
                  hPutStrLn, hSetBuffering, hSetEncoding, stderr, stdout, utf8, withFile)
import Validate (Verdict (..))

data Expected = Accept | Invalid | Limited String deriving (Eq, Show)

data Probe = Probe String Expected String

readText :: FilePath -> IO String
readText path = withFile path ReadMode $ \handle ->
  hSetEncoding handle utf8 >> hGetContents' handle

nested :: Int -> String -> String
nested depth leaf = replicate depth '[' ++ leaf ++ replicate depth ']'

array :: [String] -> String
array values = "[" ++ intercalate "," values ++ "]"

zeros :: Int -> String
zeros count = array (replicate count "0")

-- Lexically sorted, fixed ASCII string keys, not numeric JSON keys.
objectZeros :: Int -> String
objectZeros count = "{" ++ intercalate "," (map item [0 .. count - 1]) ++ "}"
  where
    item index = let digits = show index in
      "\"k" ++ replicate (4 - length digits) '0' ++ digits ++ "\":0"

-- Fuel counts opens+commas, not characters or primitive values. With 256
-- child arrays of255 zeros: opens257 + commas65279 =65536. Fuel0 at closing
-- delimiters/EOF is valid. The last leaf/last-child width below distinguish
-- one extra opening from one extra comma, without touching depth/width caps.
fuelTree :: Int -> String -> String
fuelTree lastWidth lastLeaf = array
  (replicate 255 (zeros 255) ++ [array (replicate (lastWidth - 1) "0" ++ [lastLeaf])])

-- The delimiters inside this canonical string must not affect container
-- depth, width or fuel. Only quote/backslash/control escapes are used.
quotedLeaf :: String
quotedLeaf = "\"" ++ "[{},]" ++ "\\\"" ++ "\\\\" ++ "\\u001f" ++ "]" ++ "\""

depthReason, widthReason, textReason :: String
depthReason = "canonical container depth/token bound exceeded"
widthReason = "canonical container width/token bound exceeded"
textReason = "canonical text length bound exceeded"

probes :: [Probe]
probes =
  [ Probe "depth1-old-positive" Accept (nested 1 "0")
  , Probe "depth128-old-positive" Accept (nested 128 "0")
  , Probe "depth129-new-coverage" Accept (nested 129 "0")
  , Probe "depth263-retained-real" Accept (nested 263 "0")
  , Probe "depth511-new-coverage" Accept (nested 511 "0")
  , Probe "depth512-exact-new-bound" Accept (nested 512 "0")
  , Probe "depth513-still-uncovered" (Limited depthReason) (nested 513 "0")
  , Probe "depth2000-still-uncovered" (Limited depthReason) (nested 2000 "0")
  , Probe "malformed129-unclosed-now-fails" Invalid
      (replicate 129 '[' ++ "0" ++ replicate 128 ']')
  , Probe "malformed129-leading-zero-fails" Invalid (nested 129 "00")
  , Probe "malformed129-duplicate-object-key-fails" Invalid
      (nested 128 "{\"a\":0,\"a\":0}")
  , Probe "malformed513-remains-preflight-uncovered" (Limited depthReason)
      (replicate 513 '[' ++ "0" ++ replicate 512 ']')
  , Probe "fuel65536-exact-closing-pass" Accept (fuelTree 255 "0")
  , Probe "fuel65537-extra-open-uncovered" (Limited depthReason) (fuelTree 255 "[]")
  , Probe "fuel65537-extra-comma-uncovered" (Limited widthReason) (fuelTree 256 "0")
  , Probe "array2049-items-2048-commas-pass" Accept (zeros 2049)
  , Probe "array2050-items-2049th-comma-uncovered" (Limited widthReason) (zeros 2050)
  , Probe "object2049-items-2048-commas-pass" Accept (objectZeros 2049)
  , Probe "object2050-items-2049th-comma-uncovered" (Limited widthReason) (objectZeros 2050)
  , Probe "depth512-width2049-combined-pass" Accept (nested 511 (zeros 2049))
  , Probe "depth512-width2050-still-uncovered" (Limited widthReason) (nested 511 (zeros 2050))
  , Probe "depth513-width2049-still-uncovered" (Limited depthReason) (nested 512 (zeros 2049))
  , Probe "quoted-delimiters-escapes-at512-pass" Accept (nested 512 quotedLeaf)
  , Probe "escaped-noncontrol-at129-fails" Invalid (nested 129 "\"\\u0020\"")
  , Probe "uppercase-control-escape-at129-fails" Invalid (nested 129 "\"\\u001F\"")
  , Probe "text1048576-exact-ASCII-pass" Accept ('"' : replicate 1048574 'a' ++ "\"")
  , Probe "text1048577-ASCII-still-uncovered" (Limited textReason)
      ('"' : replicate 1048575 'a' ++ "\"")
  , Probe "depth512-text1048576-exact-ASCII-pass" Accept
      (nested 512 ('"' : replicate (1048576 - 1024 - 2) 'a' ++ "\""))
  , Probe "utf8-byte1048576-within-String-cap-pass" Accept
      ('"' : replicate 524287 '\xe9' ++ "\"")
  , Probe "newline-after129-fails" Invalid (nested 129 "0" ++ "\n")
  , Probe "BOM-before129-fails" Invalid ('\xfeff' : nested 129 "0")
  ]

matches :: Expected -> Verdict -> Bool
matches Accept Pass = True
matches Invalid (Fail reason) = "V1.1:" `isPrefixOf` reason
matches (Limited want) (Uncovered reason) = reason == want
matches _ _ = False

verdictNote :: Verdict -> String
verdictNote Pass = "Pass"
verdictNote (Fail reason) = "Fail " ++ take 512 reason
verdictNote (Uncovered reason) = "Uncovered " ++ take 512 reason

assert :: String -> Bool -> IO Bool
assert name passed = do
  if passed then putStrLn ("PASS " ++ name)
    else hPutStrLn stderr ("FAIL " ++ name)
  pure passed

checkProbe :: Probe -> IO Bool
checkProbe (Probe name expected source) = do
  let actual = validateCanonical source
  passed <- assert name (matches expected actual)
  if passed then pure True else do
    hPutStrLn stderr ("  expected " ++ show expected ++ "; actual " ++ verdictNote actual)
    pure False

expectedStages :: [String]
expectedStages =
  ["canonical", "parse", "schema", "header", "features", "externals",
   "metadata", "literals", "tables", "composed"]

-- This poison is intentional: actual FullValidation must return at its
-- canonical barrier without reading the schema, not just report a label.
checkBarriers :: IO [Bool]
checkBarriers = do
  let poison = error "canonical barrier incorrectly evaluated schema"
      tooDeep = nested 513 "0"
      malformed = replicate 129 '[' ++ "0" ++ replicate 128 ']'
      limitedStages = validatePipelineStages poison tooDeep
      invalidStages = validatePipelineStages poison malformed
      onlyLimited = case limitedStages of
        [("canonical", verdict)] -> matches (Limited depthReason) verdict
        _ -> False
      onlyInvalid = case invalidStages of
        [("canonical", verdict)] -> matches Invalid verdict
        _ -> False
  sequence
    [ assert "depth513-bars-all-later-stages" onlyLimited
    , assert "malformed129-bars-all-later-stages" onlyInvalid
    , assert "pipeline-depth513-refuses-without-schema" (matches (Limited depthReason) (validatePipeline poison tooDeep))
    , assert "pipeline-malformed129-fails-without-schema" (matches Invalid (validatePipeline poison malformed))
    ]

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  args <- getArgs
  case args of
    [schemaPath, actualPath] -> do
      putStrLn "NEW depth512 cohort (retains depth263 real document); protected historical TSV expectations unchanged"
      results <- mapM checkProbe probes
      barriers <- checkBarriers
      schemaRaw <- readText schemaPath
      actual <- readText actualPath
      case parseJson schemaRaw of
        Left reason -> hPutStrLn stderr ("BAD bound schema: " ++ take 512 reason) >> exitFailure
        Right schema -> do
          canonical <- assert "retained-original-ArithInt8-canonical-pass" (validateCanonical actual == Pass)
          let stages = validatePipelineStages schema actual
          mapM_ (\(name, verdict) -> putStrLn ("ACTUAL " ++ name ++ " " ++ verdictNote verdict)) stages
          exact <- assert "retained-original-ArithInt8-ALL-ten-ordered-Pass-barriers"
            (map fst stages == expectedStages && all ((== Pass) . snd) stages)
          full <- assert "retained-original-ArithInt8-public-pipeline-pass" (validatePipeline schema actual == Pass)
          let count = length results + length barriers + 3
          if and (results ++ barriers ++ [canonical, exact, full])
            then putStrLn ("CanonicalDepthCheck: " ++ show count ++ " checks passed; real document all ten stages")
            else exitFailure
    _ -> hPutStrLn stderr "usage: CanonicalDepthCheck SCHEMA RETAINED_ARITHINT8_DOCUMENT" >> exitFailure
