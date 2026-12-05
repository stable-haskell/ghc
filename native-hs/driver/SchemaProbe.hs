-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Explicit diagnostic program; normal compiler consumers keep validateSchema.
--
-- SchemaProbe [--boot] [--stats|--timings] SCHEMA DOC
-- No flag: ordinary verdict only. --timings: same ordinary evaluator plus
-- phase times. --stats: optional counters on the SAME evaluator plus times.
-- Run plain/stats measurements in separate fresh processes; this program does
-- not compare a warmed evaluation against a cold one. A reported Fail or
-- Uncovered is a successful diagnostic report (exit 0), never an admission.
-- Read/parse/usage failures exit 1. Caller binds exact schema/document bytes,
-- toolchain and resource sandbox; owned regular inputs must remain unchanged.
-- --boot selects the existing bounded canonical boot decoder and 16 MiB
-- input cap; it does not change the schema evaluator or its protected bounds.
--
-- Existing boot dependencies: base-4.22, bytestring-0.12.2.0 (BSD-3-Clause),
-- text-2.1.3 (BSD-2-Clause). Reuses BoundedInput and Jstg.Json read-only.
-- Suggested strict build (owned -outputdir/-dumpdir required by caller):
-- ghc --make -Wall -Werror -threaded -rtsopts -hide-all-packages
--   -package base -package bytestring -package text -inative-hs/jstg
--   -inative-hs/jstg
--   -inative-hs/driver SchemaProbe.hs
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import BoundedInput (BoundedInput (..), readBoundedInput)
import Control.Exception (evaluate)
import GHC.Clock (getMonotonicTimeNSec)
import Jstg.Json (JVal (..), parseJson)
import SchemaValidate (validateSchema, validateSchemaWithStats)
import SchemaProbeInput
  ( DocumentMode (..), ProbeOptions (..), documentByteCap
  , parseProbeArgs, parseProbeDocument )
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import Validate (Verdict (..))

main :: IO ()
main = do
  args <- getArgs
  case parseProbeArgs args of
    Right opts -> probe (poDocumentMode opts) (poTimings opts) (poCounters opts)
      (poSchemaPath opts) (poDocumentPath opts)
    Left usage -> hPutStrLn stderr usage >> exitFailure

probe :: DocumentMode -> Bool -> Bool -> FilePath -> FilePath -> IO ()
probe mode timings counters schemaPath docPath = do
  -- Same current caller budgets as DriverBinding (schema) and Pipeline (JSTG),
  -- not a newly invented profile limit. No stat-then-lazy-read seam.
  schemaInput <- timed timings "schema_read_utf8_force_text" forceInput
    (readInput 1048576 schemaPath)
  docInput <- timed timings "document_read_utf8_force_text" forceInput
    (readInput (documentByteCap mode) docPath)
  schema <- timed timings "schema_parse_force_tree" forceValue
    (parseInput schemaPath schemaInput)
  doc <- timed timings (parseLabel mode) forceValue
    (case parseProbeDocument mode (decodedText docInput) of
      Left reason -> hPutStrLn stderr (docPath ++ ": parse: " ++ reason) >> exitFailure
      Right value -> pure value)
  case mode of
    OrdinaryDocument -> pure ()
    CanonicalBootDocument -> putStrLn "document_mode boot_canonical"
  if timings
    then do
      (schemaNodes, schemaDepth) <- timed True "schema_shape_walk" forceShape (pure (shape schema))
      (docNodes, docDepth) <- timed True "document_shape_walk" forceShape (pure (shape doc))
      putStrLn ("schema_nodes " ++ show schemaNodes ++ " max_value_depth " ++ show schemaDepth)
      putStrLn ("document_nodes " ++ show docNodes ++ " max_value_depth " ++ show docDepth)
    else pure ()
  putStrLn ("schema_bytes " ++ show (byteCount schemaInput))
  putStrLn ("document_bytes " ++ show (byteCount docInput))
  if counters
    then do
      (verdict, stats) <- timed timings "validate_schema_with_stats"
        (\(value, observed) -> forceVerdict value `seq` observed `seq` ())
        (pure (validateSchemaWithStats schema doc))
      putStrLn ("verdict " ++ show verdict)
      putStrLn ("stats " ++ show stats)
    else do
      verdict <- timed timings "validate_schema" forceVerdict
        (pure (validateSchema schema doc))
      putStrLn ("verdict " ++ show verdict)

parseLabel :: DocumentMode -> String
parseLabel OrdinaryDocument = "document_parse_force_tree"
parseLabel CanonicalBootDocument = "document_boot_canonical_decode_force_tree"

readInput :: Integer -> FilePath -> IO BoundedInput
readInput cap path = readBoundedInput cap path >>= require

parseInput :: FilePath -> BoundedInput -> IO JVal
parseInput path input = case parseJson (decodedText input) of
  Left reason -> hPutStrLn stderr (path ++ ": parse: " ++ reason) >> exitFailure
  Right value -> pure value

require :: Show error => Either error value -> IO value
require (Left reason) = hPutStrLn stderr (show reason) >> exitFailure
require (Right value) = pure value

timed :: Bool -> String -> (value -> ()) -> IO value -> IO value
timed False _ _ action = action
-- Force the measured result BEFORE stopping its clock: deferred text/tree or
-- verdict work must not silently move into the next phase. Parse timing
-- includes this explicit tree forcing, not just constructing Right's shell.
timed True label force action = do
  start <- getMonotonicTimeNSec
  value <- action
  _ <- evaluate (force value)
  end <- getMonotonicTimeNSec
  putStrLn ("phase_ns " ++ label ++ " " ++ show (end - start))
  pure value

forceInput :: BoundedInput -> ()
forceInput input = byteCount input `seq` forceString (decodedText input)

forceValue :: JVal -> ()
forceValue JNull = ()
forceValue (JBool value) = value `seq` ()
forceValue (JNum text) = forceString text
forceValue (JStr text) = forceString text
forceValue (JArr values) = foldr (\value rest -> forceValue value `seq` rest) () values
forceValue (JObj fields) = foldr (\(key, value) rest ->
  forceString key `seq` forceValue value `seq` rest) () fields

forceString :: String -> ()
forceString = foldr (\char rest -> char `seq` rest) ()

forceVerdict :: Verdict -> ()
forceVerdict Pass = ()
forceVerdict (Fail reason) = forceString reason
forceVerdict (Uncovered reason) = forceString reason

-- One optional linear input-shape walk, timed separately from validation. This
-- counts JSON VALUES like bounded's worklist (keys are not extra value nodes),
-- starting at depth zero. It neither validates nor changes any admission cap.
shape :: JVal -> (Int, Int)
shape root = walk 0 0 [(0, root)]
  where
    walk !nodes !deepest [] = (nodes, deepest)
    -- B3: children are pushed in one left pass instead of
    -- 'map' (retained list) plus (++) onto the worklist.
    -- See Note [B3 Native Driver Remaining Perf].
    walk !nodes !deepest ((depth, value) : rest) =
      let children = case value of
                JObj fields -> map snd fields
                JArr values -> values
                _ -> []
      in walk (nodes + 1) (max depth deepest)
           (foldr (\child acc -> (depth + 1, child) : acc) rest children)

forceShape :: (Int, Int) -> ()
forceShape (nodes, depth) = nodes `seq` depth `seq` ()
