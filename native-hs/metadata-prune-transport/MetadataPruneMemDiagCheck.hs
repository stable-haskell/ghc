-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused pure checks pinning the memory-diagnostic accounting
-- identities over small constructed inputs. No fixture, JVM, or
-- full-corpus execution.
module Main (main) where

import Control.Monad (unless)
import Data.List (isPrefixOf)
import MetadataPruneMemDiag

main :: IO ()
main = do
  ownedCopyIdentity
  skeletonBound
  transientIdentity
  retainedTotals
  outerRetentionDominance
  p20ShapedSplitClassifiesOuter
  innerHeavyClassifyInner
  flagParsing
  lineFormat
  verdictFormat
  putStrLn "MetadataPruneMemDiagCheck: focused checks passed"

assert :: String -> Bool -> IO ()
assert label condition = unless condition (ioError (userError label))

-- | 'Text.copy' severs sharing but preserves length.
ownedCopyIdentity :: IO ()
ownedCopyIdentity = do
  let account = accountLinkDoc 1030840 1030840 120000 1030840
  assert "owned copy equals decoded length" (docOwnedBytes account == docDecodedBytes account)

-- | Slimming only drops fields, never grows the skeleton.
skeletonBound :: IO ()
skeletonBound = do
  let account = accountLinkDoc 1000 900 120 900
  assert "skeleton within full value" (docSkeletonBytes account <= docFullBytes account)
  assert "empty opaque link slims to envelope only"
    (docSkeletonBytes (accountLinkDoc 500 480 40 480) < docFullBytes (accountLinkDoc 500 480 40 480))

-- | One decode transient is at least the fresh text plus the owned copy.
transientIdentity :: IO ()
transientIdentity = do
  let account = accountLinkDoc 1000 900 120 900
  assert "transient is decoded plus owned" (docTransientBytes account == 1800)

-- | Retained copies and skeletons sum per-link accounts exactly.
retainedTotals :: IO ()
retainedTotals = do
  let accounts =
        [ accountLinkDoc 1000 900 120 900
        , accountLinkDoc 2000 1900 300 1900
        , accountLinkDoc 500 480 40 480
        ]
      (copies, skeletons) = sumDocAccounts accounts
  assert "copies sum decoded lengths" (copies == 900 + 1900 + 480)
  assert "skeletons sum skeleton lengths" (skeletons == 120 + 300 + 40)
  assert "retained total within decoded cap" (copies + skeletons <= decodedTotalCap)

-- | A 64 MiB raw export pins ~192 MiB (raw plus UTF-16 text) before any
-- link work, already 3x the decoded total cap: the outer envelope alone
-- explains residency the inner pass cannot reach.
outerRetentionDominance :: IO ()
outerRetentionDominance = do
  let raw = 64 * 1024 * 1024
  assert "outer text is twice raw" (outerTextBytes raw == 2 * raw)
  assert "outer pin exceeds decoded cap" (outerRetainedBytes raw > decodedTotalCap)

-- | A P20-shaped split (349 MB resident with decoded total capped at
-- 64 MiB and a ~1 MB link transient) classifies as outer-envelope
-- driven. This pins the classifier, not the P20 cause: the actual
-- driver verdict needs the instrumented run.
p20ShapedSplitClassifiesOuter :: IO ()
p20ShapedSplitClassifiesOuter = do
  let split = ResidencySplit
        { splitOuter = 349 * 1024 * 1024 - 64 * 1024 * 1024
        , splitCopies = 60 * 1024 * 1024
        , splitSkeletons = 4 * 1024 * 1024
        , splitTransient = 2 * 1030840
        }
  assert "p20-shaped split classifies outer-envelope driven" (classifyDriver split == OuterEnvelopeDriver)

-- | A synthetic inner-heavy split (large retained ASTs, tiny outer pin)
-- classifies as inner driven, so the classifier discriminates.
innerHeavyClassifyInner :: IO ()
innerHeavyClassifyInner = do
  let split = ResidencySplit
        { splitOuter = 10
        , splitCopies = 50 * 1024 * 1024
        , splitSkeletons = 20 * 1024 * 1024
        , splitTransient = 1
        }
  assert "inner-heavy residency is inner driven" (classifyDriver split == InnerAstDriver)

flagParsing :: IO ()
flagParsing = do
  assert "flag 1 enables" (parseMemDiagFlag (Just "1"))
  assert "flag absent disables" (not (parseMemDiagFlag Nothing))
  assert "flag 0 disables" (not (parseMemDiagFlag (Just "0")))
  assert "env var name is exact" (memDiagEnvVar == "GHC_JVM_METADATA_PRUNE_MEMDIAG")

lineFormat :: IO ()
lineFormat = do
  let line = renderMemDiagLine "outer_retained" 67108864 201326592
  assert "line carries memdiag prefix" ("metadata-prune-memdiag:" `isPrefixOf` line)
  assert "line carries phase" ("phase=outer_retained" `isPrefixOf` drop (length ("metadata-prune-memdiag: ")) line)

verdictFormat :: IO ()
verdictFormat =
  assert "verdict line is exact"
    (renderMemDiagVerdict OuterEnvelopeDriver (ResidencySplit 285 60 4 2)
      == "metadata-prune-memdiag: verdict=OuterEnvelopeDriver outer=285 copies=60 skeletons=4 transient=2")
