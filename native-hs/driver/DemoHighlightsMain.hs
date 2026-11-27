-- SPDX-License-Identifier: Apache-2.0
-- | @ghc-demo-highlights@: operator CLI for the Demo Highlights suite.
module Main (main) where

import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import DemoHighlightsBuilder (SliceSpec (..), allSlices, cbitsPlan, driverEntry)
import DemoHighlightsCatalog (AppManifest (..), appLabel, catalog, closureTarballs)
import DemoHighlightsPins (pinTable)

-- | Entry point.
main :: IO ()
main = do
  args <- getArgs
  case args of
    ["catalog"] -> mapM_ (putStrLn . describe) catalog
    ["pins"] -> mapM_ (\(f, h) -> putStrLn (f ++ " " ++ h)) pinTable
    ["slices"] -> mapM_ (putStrLn . describeSlice) allSlices
    ["cbits"] -> mapM_ putStrLn (concatMap describeCbits catalog)
    ["tarballs"] -> mapM_ putStrLn closureTarballs
    _ -> do
      hPutStrLn stderr "usage: ghc-demo-highlights (catalog|pins|slices|cbits|tarballs)"
      exitFailure

-- | One-line manifest summary.
describe :: AppManifest -> String
describe m = appLabel (amApp m) ++ " " ++ amPackage m ++ "-" ++ amVersion m ++ " [" ++ show (amDriver m) ++ "]"

-- | One-line slice summary.
describeSlice :: SliceSpec -> String
describeSlice s = ssName s ++ " app=" ++ show (ssApp s) ++ " unit=" ++ ssUnitId s ++ " entry=" ++ driverEntry

-- | Companion-dylib plan lines for one manifest.
describeCbits :: AppManifest -> [String]
describeCbits m = cbitsPlan (amPackage m ++ "-" ++ amVersion m) (amCbits m)
