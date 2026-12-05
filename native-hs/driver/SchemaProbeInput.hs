-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Input selection for the existing diagnostic probe. Neither mode admits a
-- document: both feed the unchanged SchemaValidate evaluator afterwards.
module SchemaProbeInput
  ( DocumentMode (..)
  , ProbeOptions (..)
  , parseProbeArgs
  , documentByteCap
  , parseProbeDocument
  ) where

import BootCanonicalJson (decodeBootCanonical)
import Jstg.Json (JVal, parseJson)

data DocumentMode = OrdinaryDocument | CanonicalBootDocument
  deriving (Eq, Show)

data ProbeOptions = ProbeOptions
  { poDocumentMode :: !DocumentMode
  , poTimings :: !Bool
  , poCounters :: !Bool
  , poSchemaPath :: !FilePath
  , poDocumentPath :: !FilePath
  } deriving (Eq, Show)

-- Existing argument forms retain their meanings, including file paths which
-- contain spaces. Boot selection is explicit and precedes the optional mode.
parseProbeArgs :: [String] -> Either String ProbeOptions
parseProbeArgs args = case args of
  ["--boot", "--timings", schema, doc] -> options CanonicalBootDocument True False schema doc
  ["--boot", "--stats", schema, doc] -> options CanonicalBootDocument True True schema doc
  -- B3: direct dispatch instead of a 'notElem' scan over the
  -- mode spellings. See Note [B3 Native Driver Remaining Perf].
  ["--boot", schema, doc]
    | schema /= "--boot" && schema /= "--timings" && schema /= "--stats" ->
      options CanonicalBootDocument False False schema doc
  "--boot" : _ -> usage
  ["--timings", schema, doc] -> options OrdinaryDocument True False schema doc
  ["--stats", schema, doc] -> options OrdinaryDocument True True schema doc
  "--timings" : _ -> usage
  "--stats" : _ -> usage
  [schema, doc] -> options OrdinaryDocument False False schema doc
  _ -> usage
  where
    usage = Left "usage: SchemaProbe [--boot] [--stats|--timings] SCHEMA DOC"
    options mode timings counters schema doc =
      Right (ProbeOptions mode timings counters schema doc)

-- Boot syntax has its existing fixed 16 MiB caller byte domain. Ordinary
-- diagnostics keep their existing 64 MiB read cap. Neither changes schema
-- node/depth/fuel bounds or grants an admission on canonical decode success.
documentByteCap :: DocumentMode -> Integer
documentByteCap OrdinaryDocument = 64 * 1024 * 1024
documentByteCap CanonicalBootDocument = 16 * 1024 * 1024

parseProbeDocument :: DocumentMode -> String -> Either String JVal
parseProbeDocument OrdinaryDocument = parseJson
parseProbeDocument CanonicalBootDocument = \raw ->
  case decodeBootCanonical raw of
    Left failure -> Left ("boot canonical: " ++ show failure)
    Right value -> Right value
