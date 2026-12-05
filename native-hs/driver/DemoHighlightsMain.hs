-- SPDX-License-Identifier: Apache-2.0
-- | @ghc-demo-highlights@: operator CLI for the Demo Highlights suite.
module Main (main) where

import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import DemoHighlightsBuilder (SliceSpec (..), allSlices, cbitsPlan, driverEntry)
import DemoHighlightsCatalog (AppManifest (..), appLabel, catalog, closureTarballs)
import DemoHighlightsPins (pinTable)

-- Note [B3 Prune Diag Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The summary rows chained one @(++)@ intermediate per field and the
-- @cbits@ leg materialized the whole plan with 'concatMap' before
-- printing a single line. The B3 shape renders each row through one
-- 'ShowS' difference-list composition and streams the cbits plans
-- manifest by manifest, so each row materializes once and no
-- combined plan list is ever built. Byte-identical output.
--
-- | Entry point.
main :: IO ()
main = do
  args <- getArgs
  case args of
    ["catalog"] -> mapM_ (putStrLn . describe) catalog
    ["pins"] -> mapM_ (\(f, h) -> putStrLn (showString f . showString " " . showString h $ "")) pinTable
    ["slices"] -> mapM_ (putStrLn . describeSlice) allSlices
    ["cbits"] -> mapM_ (\m -> mapM_ putStrLn (describeCbits m)) catalog
    ["tarballs"] -> mapM_ putStrLn closureTarballs
    _ -> do
      hPutStrLn stderr "usage: ghc-demo-highlights (catalog|pins|slices|cbits|tarballs)"
      exitFailure

-- | One-line manifest summary. See Note [B3 Prune Diag Perf].
describe :: AppManifest -> String
describe m =
  showString (appLabel (amApp m)) . showString " " . showString (amPackage m)
    . showString "-" . showString (amVersion m)
    . showString " [" . shows (amDriver m) . showString "]"
    $ ""

-- | One-line slice summary. See Note [B3 Prune Diag Perf].
describeSlice :: SliceSpec -> String
describeSlice s =
  showString (ssName s) . showString " app=" . shows (ssApp s)
    . showString " unit=" . showString (ssUnitId s)
    . showString " entry=" . showString driverEntry
    $ ""

-- | Companion-dylib plan lines for one manifest. See Note [B3 Prune Diag Perf].
describeCbits :: AppManifest -> [String]
describeCbits m = cbitsPlan (showString (amPackage m) . showString "-" . showString (amVersion m) $ "") (amCbits m)
