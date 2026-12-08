{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Differential acceptance verdicts for the Demo Highlights suite.
--
-- Every verdict compares live oracle output against live JVM output on
-- both runtimes: byte-identical stdout plus equal exit codes. No golden
-- files.
module DemoHighlightsAccept
  ( SliceVerdict (..)
  , verdictOf
  , verdictLabel
  , allMatch
  , renderResultsJson
  ) where

import DemoHighlightsBuilder (SliceOutcome (..), jsonString)
import DemoHighlightsCatalog (AppName, appLabel)

-- | One slice verdict with wall-clock timings on all three backends.
-- @svJvmMs@ is the Temurin total (emit+link+run); @svJvmRunMs@ the
-- Temurin cold run alone. @svJvm2*@ mirror GraalVM 25.
data SliceVerdict = SliceVerdict
  { svSlice :: String
  , svApp :: AppName
  , svUnit :: String
  , svNativeRc :: Int
  , svNativeMs :: Integer
  , svNativeRunMs :: Integer
  , svNativeWarmMs :: Integer
  , svJvmRc :: Int
  , svJvmMs :: Integer
  , svJvmRunMs :: Integer
  , svJvmWarmMs :: Integer
  , svJvm2Rc :: Int
  , svJvm2Ms :: Integer
  , svJvm2RunMs :: Integer
  , svJvm2WarmMs :: Integer
  , svDocsEmitted :: Int
  , svDocsLinked :: Int
  , svBytes :: Int
  , svBytes2 :: Int
  , svDetail :: String
  , svMatch :: Bool
  } deriving (Show)

-- | Verdict from a live slice outcome.
verdictOf :: SliceOutcome -> SliceVerdict
verdictOf so = SliceVerdict
  { svSlice = soSlice so
  , svApp = soApp so
  , svUnit = soUnitId so
  , svNativeRc = soNativeRc so
  , svNativeMs = soNativeMs so
  , svNativeRunMs = soNativeRunMs so
  , svNativeWarmMs = soNativeWarmMs so
  , svJvmRc = soJvmRc so
  , svJvmMs = soJvmMs so
  , svJvmRunMs = soJvmRunMs so
  , svJvmWarmMs = soJvmWarmMs so
  , svJvm2Rc = soJvm2Rc so
  , svJvm2Ms = soJvm2Ms so
  , svJvm2RunMs = soJvm2RunMs so
  , svJvm2WarmMs = soJvm2WarmMs so
  , svDocsEmitted = soDocsEmitted so
  , svDocsLinked = soDocsLinked so
  , svBytes = length (soNativeOut so)
  , svBytes2 = length (soJvm2Out so)
  , svDetail = soDetail so
  , svMatch = soMatch so
  }

-- | Human verdict label.
verdictLabel :: SliceVerdict -> String
verdictLabel sv
  | svMatch sv = "MATCH byte-identical"
  | otherwise = "DIFF rc=" ++ show (svNativeRc sv) ++ "/" ++ show (svJvmRc sv) ++ "/" ++ show (svJvm2Rc sv)

-- | True when every slice verdict matches.
allMatch :: [SliceVerdict] -> Bool
allMatch = all svMatch

-- | Machine-readable results document (hand-rolled, base only).
--
-- B3: single-pass 'ShowS' difference-list rendering with one fused
-- strict count pass (total/matched/all-match together) instead of
-- per-row (++) segments plus 'intercalate' plus three separate
-- traversals ('length', 'length . filter', 'all').
-- See Note [B3 Native Driver Remaining Perf].
renderResultsJson :: String -> String -> String -> String -> [SliceVerdict] -> String
renderResultsJson generated tool jvm jvm2 verdicts =
  header ++ renderRows verdicts ++ trailer
  where
    header =
      "{\n"
        ++ "  \"generated\": " ++ jsonString generated ++ ",\n"
        ++ "  \"tool\": " ++ jsonString tool ++ ",\n"
        ++ "  \"jvm\": " ++ jsonString jvm ++ ",\n"
        ++ "  \"jvms\": {\"temurin\": " ++ jsonString jvm ++ ", \"graalvm\": " ++ jsonString jvm2 ++ "},\n"
        ++ "  \"slices\": [\n"
    trailer =
      "\n  ],\n"
        ++ "  \"summary\": {\"slices\": " ++ show total
        ++ ", \"matched\": " ++ show matched
        ++ ", \"allMatch\": " ++ boolJson (matched == total) ++ "}\n"
        ++ "}\n"
    (total, matched) = countVerdicts verdicts
    -- Total strict single-pass count (INV-QUAL-004: structural recursion
    -- with bang patterns instead of 'Data.List.foldl''): one traversal,
    -- no partial calls, identical (total, matched) result.
    countVerdicts :: [SliceVerdict] -> (Int, Int)
    countVerdicts = go 0 0
      where
        go :: Int -> Int -> [SliceVerdict] -> (Int, Int)
        go !n !m [] = (n, m)
        go !n !m (sv : rest)
          | svMatch sv = go (n + 1) (m + 1) rest
          | otherwise = go (n + 1) m rest
    renderRows [] = ""
    renderRows (sv : rest) = renderOne sv (rows rest)
    rows [] = ""
    rows (sv : rest) = ",\n" ++ renderOne sv (rows rest)
    -- B3: row continuations instead of retaining a row list for
    -- 'intercalate' (one allocation per row, joined afterwards).
    -- See Note [B3 Native Driver Remaining Perf].
    renderOne sv rest =
      "    {\"slice\": " ++ jsonString (svSlice sv)
      ++ ", \"app\": " ++ jsonString (appLabel (svApp sv))
      ++ ", \"unit\": " ++ jsonString (svUnit sv)
      ++ ", \"nativeRc\": " ++ show (svNativeRc sv)
      ++ ", \"nativeMs\": " ++ show (svNativeMs sv)
      ++ ", \"nativeRunMs\": " ++ show (svNativeRunMs sv)
      ++ ", \"nativeWarmMs\": " ++ show (svNativeWarmMs sv)
      ++ ", \"jvmRc\": " ++ show (svJvmRc sv)
      ++ ", \"jvmMs\": " ++ show (svJvmMs sv)
      ++ ", \"jvmRunMs\": " ++ show (svJvmRunMs sv)
      ++ ", \"jvmWarmMs\": " ++ show (svJvmWarmMs sv)
      ++ ", \"jvm2Rc\": " ++ show (svJvm2Rc sv)
      ++ ", \"jvm2Ms\": " ++ show (svJvm2Ms sv)
      ++ ", \"jvm2RunMs\": " ++ show (svJvm2RunMs sv)
      ++ ", \"jvm2WarmMs\": " ++ show (svJvm2WarmMs sv)
      ++ ", \"docsEmitted\": " ++ show (svDocsEmitted sv)
      ++ ", \"docsLinked\": " ++ show (svDocsLinked sv)
      ++ ", \"bytes\": " ++ show (svBytes sv)
      ++ ", \"bytes2\": " ++ show (svBytes2 sv)
      ++ ", \"match\": " ++ boolJson (svMatch sv)
      ++ ", \"detail\": " ++ jsonString (take 2000 (svDetail sv)) ++ "}" ++ rest
    boolJson True = "true"
    boolJson False = "false"
